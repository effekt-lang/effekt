package effekt
package generator
package llvm

import scala.collection.immutable.ListSet
import effekt.context.Context
import effekt.machine
import effekt.util.intercalate
import effekt.util.messages.ErrorReporter
import effekt.machine.analysis.*

import scala.annotation.tailrec
import scala.collection.mutable
import effekt.machine.ExternBody.StringExternBody
import effekt.machine.Variable

object Transformer {

  val llvmFeatureFlags: List[String] = List("llvm", "c")

  def transform(program: machine.Program)(using C: Context): List[Definition] = program match {
    case machine.Program(declarations, definitions, entry) =>

      given MC: ModuleContext = ModuleContext(debug = C.config.debug());
      MC.directCalls = DirectCalls(definitions)
        declarations.foreach(transform);
      definitions.foreach(transform);

      val globals = MC.definitions; MC.definitions = null;

      val entryInstructions = List(Call("_", Ccc(), VoidType(), runTopLevel, List(transform(entry))))
      val entryBlock = BasicBlock("entry", entryInstructions, RetVoid())
      val entryFunction = Function(External(), Ccc(), VoidType(), "effektMain", List(), List(entryBlock))
      
      globals :+ entryFunction
  }

  // context getters
  private def MC(using MC: ModuleContext): ModuleContext = MC
  private def FC(using FC: FunctionContext): FunctionContext = FC
  private def BC(using BC: BlockContext): BlockContext = BC

  def transform(declaration: machine.Declaration)(using ErrorReporter, ModuleContext): Unit =
    declaration match {
      case machine.Extern(functionName, parameters, returnType, async, body@StringExternBody(featureFlag, contents)) if featureFlag.matches("c") =>
        val transformedParameters = parameters.map { case machine.Variable(name, tpe) => Parameter(transform(tpe), name) }
        val transformedReturnType = transform(returnType)

        // Function name was already parsed in machine transformer
        val cFunctionName = contents.strings.head
        val declaredParameters = parameters.map {
          case machine.Variable(name, tpe @ machine.Type.CTpe(ctpe)) => Parameter(transform(tpe), name, extension(ctpe).toList)
          case machine.Variable(name, tpe) => sys.error(s"Only C types reach a C function, but got ${tpe}")
        }

        emit(Function(External(), Ccc(), transformedReturnType, cFunctionName, declaredParameters, Nil))
        defineCWrapperFunction(functionName, transformedParameters, transformedReturnType) {
          emit(Comment(s"C wrapper function for '${cFunctionName}'"))
          // TODO: Check calling convention here
          emit(Call("ccall", Ccc(), transformedReturnType, ConstantGlobal(cFunctionName), transformedParameters.map { case Parameter(typ, name, _) => LocalReference(typ, name) }))

          transformedReturnType match {
            case VoidType() => RetVoid()
            case _          => Ret(LocalReference(transformedReturnType, "ccall"))
          }
        }
      case machine.Extern(functionName, parameters, returnType, async, body) =>
        val transformedParameters = parameters.map { case machine.Variable(name, tpe) => Parameter(transform(tpe), name) }
        if (async) {
          // receives only the stack, its stack pointer saved in it (see `ForeignJump`)
          val readStack = s"%stack = call %Stack @${getStackIntrinsic.name}()\n    "
          emit(VerbatimFunction(Tailcc(), returnedType, functionName, transformedParameters, readStack + transform(body)))
        } else {
          emit(VerbatimFunction(Ccc(), transform(returnType), functionName, transformedParameters, transform(body)))
        }
      case machine.ExternType(name, tps, machine.ExternBody.StringExternBody(_, body)) =>
        val ttps = tps match {
          case Nil => ""
          case tps => tps.mkString("[", ", ", "]")
        }
        emit(Verbatim(s"; declaration extern type ${name}${ttps} = ${body.fill(identity)}"))
      case machine.ExternType(name, tps, machine.ExternBody.Unsupported(missing)) =>
        emit(Verbatim(s"; unsupported extern type ${name}: ${missing.explanation(llvmFeatureFlags)}"))
      case machine.ExternInterface(name, tps, machine.ExternBody.StringExternBody(_, body)) =>
        val ttps = tps match {
          case Nil => ""
          case tps => tps.mkString("[", ", ", "]")
        }
        emit(Verbatim(s"; declaration extern interface ${name}${ttps} = ${body.fill(identity)}"))
      case machine.ExternInterface(name, tps, machine.ExternBody.Unsupported(missing)) =>
        emit(Verbatim(s"; unsupported extern interface ${name}: ${missing.explanation(llvmFeatureFlags)}"))
      case machine.Include(ff, content) =>
        emit(Verbatim("; declaration include" ++ content))
    }

  // Who extends an integer narrower than a word depends on the target,
  // so we extend every integer we pass to C as per its sign.
  def extension(tpe: machine.CType): Option[ParameterAttribute] = tpe match {
    case machine.CType.Integer(_, signed) => Some(if (signed) SignExt() else ZeroExt())
    case machine.CType.Ptr | machine.CType.Obj | machine.CType.Double | machine.CType.Float | machine.CType.Void => None
  }

  def transform(body: machine.ExternBody[machine.Variable])(using ErrorReporter): String = body match {
    case machine.ExternBody.StringExternBody(_, contents) =>
      "; declaration extern\n    " ++ transform(contents)
    case machine.ExternBody.Unsupported(missing) =>
      missing.report(llvmFeatureFlags)
      """call void @hole()
        |unreachable
        |""".stripMargin
    }

  def transform(template: Template[machine.Variable]): String = "; variable\n    " ++ template.fill {
    case machine.Variable(name, tpe) => PrettyPrinter.localName(name)
  }

  def transform(definition: machine.Definition)(using ModuleContext): Unit = definition match {
   case machine.Definition(machine.Label(name, environment), body) =>
        MC.definition = name
        val (inRegisters, onStack) = splitArguments(1, environment)
        val parameters = inRegisters.map { case machine.Variable(name, tpe) => Parameter(transform(tpe), name) }
        defineLabel(name, parameters, takesReturnAddress = true) {
          emit(Comment(s"definition $name, environment length ${environment.length}"))
          popArguments(onStack)
          eraseValues(environment, freeVariables(body))
          transform(body)
        }
  }

  def transform(statement: machine.Statement)(using ModuleContext, FunctionContext, BlockContext): Terminator =
    statement match {

     case machine.Jump(label, arguments) =>
        emit(Comment(s"jump ${label.name}"))
        shareValues(arguments, Set())
        val returnAddress = returnAddressInRegister()
        val (inRegisters, onStack) = splitArguments(1, arguments)
        pushArguments(onStack)
        tailCall(transform(label), returnAddress :: inRegisters.map(transform))

      case machine.Construct(variable, tag, values, rest) =>
        emit(Comment(s"construct ${variable.name}, tag ${tag}, ${values.length} values"))
        val fields = produceObject("fields", values, freeVariables(rest))
        val temporaryName = freshName(variable.name + "_temporary")
        emit(InsertValue(temporaryName, ConstantAggregateZero(positiveType), ConstantInt(tag), 0))
        emit(InsertValue(variable.name, LocalReference(positiveType, temporaryName), fields, 1))

        eraseValues(List(variable), freeVariables(rest))
        transform(rest)

      // No clauses and no default: the scrutinee's type is uninhabited ~> unreachable
      case machine.Switch(value, Nil, None) =>
        Unreachable()

      case machine.Switch(value, clauses, default) =>
        emit(Comment(s"switch ${value.name}, ${clauses.length} clauses"))
        val freeInClauses = ListSet.from(clauses.flatMap(freeVariables)) ++ default.map(freeVariables).getOrElse(ListSet.empty)
        shareValues(List(value), freeInClauses)

        val tagName = freshName("tag")
        val objectName = freshName("fields")
        emit(ExtractValue(tagName, transform(value), 0))
        emit(ExtractValue(objectName, transform(value), 1))

        // Assumption: no default ~> the clauses cover every tag the scrutinee can have
        // In debug mode, the default checks this, so we cannot let LLVM assume it
        if (default.isEmpty && !MC.debug) {
          val cmpName = freshName("tagInRange")
          val numTags = clauses.iterator.map(_._1).max + 1 // TODO: carry this on the switch / data type?
          emit(Icmp(cmpName, "ult", IntegerType64(), LocalReference(IntegerType64(), tagName), ConstantInt(numTags)))
          emit(Call("_", Ccc(), VoidType(), assume, List(LocalReference(IntegerType1(), cmpName))))
        }

        val stack = getStack()
        val stackPointer = getStackPointer()
        val returnAddress = BC.returnAddress
        def labelClause(clause: machine.Clause, isDefault: Boolean): String = {
          implicit val BC = BlockContext()
          BC.stack = stack
          BC.stackPointer = stackPointer
          BC.returnAddress = returnAddress

          consumeObject(LocalReference(objectType, objectName), clause.parameters, freeVariables(clause.body));
          eraseValues(freeInClauses.toList, freeVariables(clause));
          if (isDefault) eraseValue(value)

          val terminator = transform(clause.body);

          val instructions = BC.instructions;
          BC.instructions = null;

          val label = freshName("label");
          emit(BasicBlock(label, instructions, terminator))
          label
        }

        val defaultLabel = default match {
          case Some(clause) => labelClause(clause, isDefault = true)
          // No default ~> clauses cover every tag the scrutinee can have ~> unreachable
          // In debug mode, we call [[unmatchedTag]] first, so that a compiler bug panics
          case None =>
            val label = freshName("label");
            val checks = if MC.debug then List(Call("_", Ccc(), VoidType(), unmatchedTag, List())) else Nil
            emit(BasicBlock(label, checks, Unreachable()))
            label
        }

        val labels = clauses.map {
          case (tag, clause) => (tag, labelClause(clause, isDefault = false))
        }

        Switch(LocalReference(IntegerType64(), tagName), defaultLabel, labels)

      case machine.New(variable, clauses, rest) =>
        val closureEnvironment = freeVariables(clauses).toList;
        emit(Comment(s"new ${variable.name}, ${clauses.length} clauses, ${closureEnvironment.size} free variables"))

        val clauseNames = clauses.map { clause =>
          val clauseName = freshName(variable.name + "_clause");
          val (inRegisters, onStack) = splitArguments(2, clause.parameters)
          val parameters = inRegisters.map { case machine.Variable(name, tpe) => Parameter(transform(tpe), name) }
          defineLabel(clauseName, Parameter(objectType, "closure") +: parameters, takesReturnAddress = true) {
            emit(Comment(s"new ${clauseName}, ${clause.parameters.length} parameters"))
            popArguments(onStack)
            consumeObject(LocalReference(objectType, "closure"), closureEnvironment, freeVariables(clause));
            eraseValues(clause.parameters, freeVariables(clause.body));
            transform(clause.body);
          }
          ConstantGlobal(clauseName)
        }

        val vtableName = freshName("vtable")
        emit(GlobalConstant(vtableName, ConstantArray(methodType, clauseNames)))

        val vtable = produceObject("closure", closureEnvironment, freeVariables(rest));
        val temporaryName = freshName("vtable_temporary");
        emit(InsertValue(temporaryName, ConstantAggregateZero(negativeType), ConstantGlobal(vtableName), 0));
        emit(InsertValue(variable.name, LocalReference(negativeType, temporaryName), vtable, 1));

        eraseValues(List(variable), freeVariables(rest));
        transform(rest)

      case machine.Invoke(value, tag, values) =>
        emit(Comment(s"invoke ${value.name}, tag ${tag}, ${values.length} values"))
        shareValues(value :: values, Set());

        val vtableName = freshName("vtable");
        val objectName = freshName("closure");
        val pointerName = freshName("functionPointer_pointer");
        val functionName = freshName("functionPointer");
        val returnAddress = returnAddressInRegister()
        val (inRegisters, onStack) = splitArguments(2, values)
        pushArguments(onStack)
        val arguments = inRegisters.map(transform)

        emit(ExtractValue(vtableName, transform(value), 0));
        emit(ExtractValue(objectName, transform(value), 1));
        emit(GetElementPtr(pointerName, methodType, LocalReference(PointerType(), vtableName), List(tag)))
        emit(Load(functionName, methodType, LocalReference(PointerType(), pointerName), 8, VTable))
        tailCall(LocalReference(methodType, functionName), returnAddress :: LocalReference(objectType, objectName) :: arguments)

      case machine.Var(ref @ machine.Variable(name, machine.Type.Reference(tpe)), init, returnTypes, rest) =>
        val environment = List(init)
        val returnAddressName = freshName("returnAddress")
        val returnValues = returnTypes.map { returnType => LocalReference(transform(returnType), freshName("returnValue")) }
        val parameters = returnValues.map { case LocalReference(typ, name) => Parameter(typ, name) }
        val sharer = getSharer(environment, StackFrameSharer)
        val eraser = getEraser(environment, StackFrameEraser)
        defineLabel(returnAddressName, parameters, Some(frameDescriptor(returnAddressName, sharer, eraser))) {
          emit(Comment(s"var $name / return address"))
          popEnvironmentFrom(environment)
          eraseValue(init)
          val nextReturn = LocalReference(returnAddressType, freshName("returnAddress"))
          popReturnAddressFrom(nextReturn.name)
          tailCall(nextReturn, returnValues)
        }

        spillReturnAddress()
        // the stack grows downward: the variable is the environment pushed below
        val variablePointer = LocalReference(stackPointerType, freshName("variable_pointer"))
        emit(GetElementPtr(variablePointer.name, IntegerType8(), getStackPointer(), List(-environmentSize(environment))))
        emit(Call(name, Ccc(), referenceType, newReference, List(getStack(), variablePointer)))

        shareValues(environment, freeVariables(rest));
        pushFrameOnto(environment, returnAddressName);

        transform(rest)

      case machine.Var(_, _, _, _) => ???

      case machine.LoadVar(name, ref, rest) =>
        emit(Comment(s"loadvar ${name.name}, reference ${ref.name}"))

        val ptr = freshName(name.name + "_pointer");
        val ptrRef = LocalReference(PointerType(), ptr)
        emit(Call(ptr, Ccc(), PointerType(), getVarPointer, stackArguments :+ transform(ref)))

        // TODO why do we need this?
        val oldVal = machine.Variable(freshName(ref.name + "_old"), name.tpe)
        emit(Load(oldVal.name, transform(oldVal.tpe), ptrRef, 1, StackPointer))
        shareValue(oldVal)

        emit(Load(name.name, transform(name.tpe), ptrRef, 1, StackPointer))
        eraseValues(List(name), freeVariables(rest))
        transform(rest)

      case machine.StoreVar(ref, value, rest) =>
        emit(Comment(s"storevar ${ref.name}, value ${value.name}"))

        val ptr = freshName(ref.name + "pointer");
        val ptrRef = LocalReference(PointerType(), ptr)
        emit(Call(ptr, Ccc(), PointerType(), getVarPointer, stackArguments :+ transform(ref)))

        val oldVal = machine.Variable(freshName(ref.name + "_old"), value.tpe)
        emit(Load(oldVal.name, transform(oldVal.tpe), ptrRef, 1, StackPointer))
        eraseValue(oldVal)

        emit(Store(ptrRef, transform(value), 1, StackPointer))
        shareValues(List(value), freeVariables(rest))
        transform(rest)

      case machine.Call(names, label, arguments, rest) if MC.directCalls.native(MC.definition, label.name) && returnedInRegisters(names) =>
        nativeCall(names, label, arguments, rest)

      case machine.Call(names, label, arguments, rest) =>
        transform(machine.PushFrame(machine.Clause(names, rest), machine.Jump(label, arguments)))

      case machine.PushFrame(frame, rest) =>
        val frameEnvironment = freeVariables(frame).toList;

        val returnAddressName = freshName("returnAddress");
        val (inRegisters, onStack) = splitArguments(0, frame.parameters)
        val parameters = inRegisters.map { case machine.Variable(name, tpe) => Parameter(transform(tpe), name) }
        val sharer = getSharer(frameEnvironment, StackFrameSharer)
        val eraser = getEraser(frameEnvironment, StackFrameEraser)
        defineLabel(returnAddressName, parameters, Some(frameDescriptor(returnAddressName, sharer, eraser))) {
          emit(Comment(s"pushFrame / return address, ${frameEnvironment.length} free variables"))
          popArguments(onStack)
          emit(Call("", Ccc(), VoidType(), ConstantGlobal("assumeFrameHeaderWasPopped"), stackArguments))
          popEnvironmentFrom(frameEnvironment);
          // eraseValues(frameEnvironment, frameEnvironment) (unnecessary)
          eraseValues(frame.parameters, freeVariables(frame.body))

          transform(frame.body);
        }

        shareValues(frameEnvironment, freeVariables(rest));
        pushFrameOnto(frameEnvironment, returnAddressName);

        transform(rest)

      case machine.Return(values) =>
        emit(Comment(s"return, ${values.length} values"))
        shareValues(values, Set())
        val returnAddress = returnAddressInRegister()
        val (inRegisters, onStack) = splitArguments(0, values)
        pushArguments(onStack)
        tailCall(returnAddress, inRegisters.map(transform))

      case machine.Reset(prompt, frame, rest) =>
        emit(Comment(s"Reset ${prompt.name}"))

        spillReturnAddress()
        updateStack(reset, stackArguments)

        emit(Call(prompt.name, Ccc(), promptType, currentPrompt, stackArguments))

        val frameEnvironment = freeVariables(frame).toList;

        val returnAddressName = freshName("returnAddress");
        val (inRegisters, onStack) = splitArguments(0, frame.parameters)
        val parameters = inRegisters.map { case machine.Variable(name, tpe) => Parameter(transform(tpe), name) }
        val sharer = getSharer(frameEnvironment, StackSharer)
        val eraser = getEraser(frameEnvironment, StackEraser)
        defineLabel(returnAddressName, parameters, Some(frameDescriptor(returnAddressName, sharer, eraser))) {
          emit(Comment(s"Reset / return address, ${frameEnvironment.length} free variables"))
          popArguments(onStack)
          popEnvironmentFrom(frameEnvironment);
          // eraseValues(frameEnvironment, frameEnvironment) (unnecessary)
          eraseValues(frame.parameters, freeVariables(frame.body));

          updateStack(underflowStack, stackArguments)

          transform(frame.body);
        }

        shareValues(frameEnvironment, freeVariables(rest));

        pushFrameOnto(frameEnvironment, returnAddressName);

        transform(rest)

      case machine.Resume(value, rest) =>
        emit(Comment(s"Resume ${value.name}"))
        shareValues(List(value), freeVariables(rest));
        spillReturnAddress()
        updateStack(resume, stackArguments :+ transform(value))
        transform(rest)

      case machine.Shift(variable, prompt, rest) =>
        emit(Comment(s"Shift ${variable.name}, prompt=${prompt.name}"))
        spillReturnAddress()
        val pair = LocalReference(StructureType(List(resumptionType, stackAndPointerType), packed = false), freshName("pair"));
        emit(Call(pair.name, Ccc(), pair.tpe, shift, stackArguments :+ transform(prompt)));

        emit(ExtractValue(variable.name, pair, 0))

        val stackAndPointer = LocalReference(stackAndPointerType, freshName("stackAndPointer"));
        emit(ExtractValue(stackAndPointer.name, pair, 1))
        setStackFrom(stackAndPointer);

        eraseValues(List(variable), freeVariables(rest));
        transform(rest)

      case machine.LiteralInt(machine.Variable(name, _), n, rest) =>
        emit(Comment(s"literalInt $name, n=$n"))
        emit(Add(name, ConstantInt(n), ConstantInt(0)));
        transform(rest)

      case machine.LiteralByte(machine.Variable(name, _), n, rest) =>
        emit(Comment(s"literalByte $name, n=$n"))
        emit(Add(name, ConstantByte(n), ConstantByte(0)));
        transform(rest)

      case machine.LiteralDouble(machine.Variable(name, _), x, rest) =>
        emit(Comment(s"literalDouble $name, x=$x"))
        emit(FAdd(name, ConstantDouble(x), ConstantDouble(0)));
        transform(rest)

      case machine.LiteralUTF8String(v@machine.Variable(bind, _), utf8, rest) =>
        emit(Comment(s"literalUTF8String $bind, ${utf8.length} bytes"))
        // Singleton object for the whole string literal, every instantiation shares it (never freed, never reused in place).
        val header = ConstantStruct(headerType, List(ConstantInt(0), ConstantGlobal("c_bytearray_erase_noop")))
        val bytes = ConstantArray(IntegerType8(), utf8.map { b => ConstantInteger8(b) }.toList)
        val literalType = StructureType(List(headerType, ArrayType(utf8.size, IntegerType8())), packed = true)
        val literalName = freshName(bind + "_lit")
        emit(GlobalVariable(literalName, ConstantStruct(literalType, List(header, bytes)), 8)) // needs alignment because it's packed

        val temporaryName = freshName(bind + "_tmp")
        emit(InsertValue(temporaryName, ConstantAggregateZero(positiveType), ConstantInt(utf8.size), 0))
        emit(InsertValue(bind, LocalReference(positiveType, temporaryName), ConstantGlobal(literalName), 1))
        shareValue(v)

        eraseValues(List(v), freeVariables(rest));
        transform(rest)

      case machine.ForeignJump(foreign, values) =>
        emit(Comment(s"foreignJump $foreign, ${values.length} values"))
        shareValues(values, Set())
        // the foreign code receives the stack, so its stack pointer is saved in it
        spillReturnAddress()
        val saved = LocalReference(stackType, freshName("saved"))
        emit(Call(saved.name, Ccc(), stackType, saveStackPointer, stackArguments))
        emit(Call("_", Ccc(), VoidType(), setStackIntrinsic, List(saved)))
        val returned = LocalReference(returnedType, freshName("returned"))
        emit(Call(returned.name, Tailcc(), returnedType, ConstantGlobal(foreign), values.map(transform), musttail = true))
        Ret(returned)

      case machine.ForeignCall(variable @ machine.Variable(resultName, resultType), foreign, values, rest) =>
        emit(Comment(s"foreignCall $resultName : $resultType, foreign $foreign, ${values.length} values"))
        shareValues(values, freeVariables(rest));
        emit(Call(resultName, Ccc(), transform(resultType), ConstantGlobal(foreign), values.map(transform)));
        eraseValues(List(variable), freeVariables(rest))
        transform(rest)

      case machine.Coerce(name, value, rest) =>
        emit(Comment(s"coerce from ${value.tpe} to ${name.tpe}"));
        // Only share and erase negative types
        (value.tpe, name.tpe) match {
          case (machine.Type.Positive(), machine.Type.Negative()) =>
            shareValues(List(value), freeVariables(rest))
            emit(Call(name.name, Ccc(), transform(name.tpe), ConstantGlobal("coercePosNeg"), List(transform(value))))
            eraseValues(List(name), freeVariables(rest))
          case (machine.Type.Negative(), machine.Type.Positive()) =>
            shareValues(List(value), freeVariables(rest))
            emit(Call(name.name, Ccc(), transform(name.tpe), ConstantGlobal("coerceNegPos"), List(transform(value))))
            eraseValues(List(name), freeVariables(rest))
          case (machine.Type.Positive(), machine.Type.CTpe(machine.CType.Obj)) =>
            shareValues(List(value), freeVariables(rest))
            emit(Call(name.name, Ccc(), transform(name.tpe), ConstantGlobal("coercePosObj"), List(transform(value))))
            eraseValues(List(name), freeVariables(rest))
          case (machine.Type.CTpe(machine.CType.Obj), machine.Type.Positive()) =>
            shareValues(List(value), freeVariables(rest))
            emit(Call(name.name, Ccc(), transform(name.tpe), ConstantGlobal("coerceObjPos"), List(transform(value))))
            eraseValues(List(name), freeVariables(rest))
          case (machine.Type.CTpe(machine.CType.Void), machine.Type.Positive()) =>
            ()
          case (machine.Type.Positive(), machine.Type.CTpe(machine.CType.Void)) =>
            ()
          case (from, into) =>
            val coerce = (from, into) match {
              case (machine.Type.Int(), machine.Type.Positive()) => "coerceIntPos"
              case (machine.Type.Positive(), machine.Type.Int()) => "coercePosInt"
              case (machine.Type.Byte(), machine.Type.Positive()) => "coerceBytePos"
              case (machine.Type.Positive(), machine.Type.Byte()) => "coercePosByte"
              case (machine.Type.Double(), machine.Type.Positive()) => "coerceDoublePos"
              case (machine.Type.Positive(), machine.Type.Double()) => "coercePosDouble"
              case (machine.Type.CTpe(tpe), machine.Type.Positive()) => coerceCTpePos(tpe)
              case (machine.Type.Positive(), machine.Type.CTpe(tpe)) => coercePosCTpe(tpe)
              case (tpe1, tpe2) => sys.error(s"Should not coerce $tpe1 to $tpe2")
            }
            emit(Call(name.name, Ccc(), transform(name.tpe), ConstantGlobal(coerce), List(transform(value))))
        }
        transform(rest)

     case machine.Statement.Hole(span) =>
       val posfmt = span.range.from.format
       emit(Comment(s"Hole @ $posfmt"))

       // Reused from LiteralUTF8String
       val utf8 = (posfmt + "\u0000").getBytes("UTF-8") // null-terminated
       val litName = freshName("hole_pos")
       emit(GlobalConstant(s"$litName.lit", ConstantArray(IntegerType8(), utf8.map { b => ConstantInteger8(b) }.toList)))

       emit(Call("_", Ccc(), VoidType(), hole, List(ConstantGlobal(s"$litName.lit"))))
       Unreachable() // hole never returns
    }

  /** A native call (see [[DirectCalls]]): the frame stays in registers, and the callee returns natively. */
  def nativeCall(names: machine.Environment, label: machine.Label, arguments: machine.Environment, rest: machine.Statement)(using ModuleContext, FunctionContext, BlockContext): Terminator = {
    val frameEnvironment = freeVariables(machine.Clause(names, rest)).toList;
    emit(Comment(s"native call ${label.name}, ${frameEnvironment.length} free variables stay in registers"))
    shareValues(frameEnvironment, ListSet.from(arguments));
    shareValues(arguments, Set())

    val returnAddress = getDirectReturn(names.map(_.tpe))
    val (inRegisters, onStack) = splitArguments(1, arguments)
    pushArguments(onStack)
    writeStackRegisters()
    val returned = LocalReference(returnedType, freshName("returned"))
    emit(Call(returned.name, Tailcc(), returnedType, transform(label), returnAddress :: inRegisters.map(transform)))
    // the callee pushed and popped frames, so the return address of our topmost frame is where it was
    rereadStackRegisters()
    unpackReturned(names, returned)

    eraseValues(names, freeVariables(rest))
    transform(rest)
  }

  def transform(label: machine.Label): ConstantGlobal =
    label match {
      case machine.Label(name, _) => ConstantGlobal(name)
    }

  def transform(value: machine.Variable)(using FunctionContext): Operand =
    value match {
      case machine.Variable(name, tpe) => LocalReference(transform(tpe), name)
    }

  def coerceCTpePos(tpe: machine.CType): String = tpe match {
    case machine.CType.Ptr => "coercePtrPos"
    case machine.CType.Obj => "coerceObjPos"
    case machine.CType.Integer(64, _) => "coerceIntPos"
    case machine.CType.Integer(bits, signed) => s"coerce${if (signed) "I" else "U"}${bits}Pos"
    case machine.CType.Double => "coerceDoublePos"
    case machine.CType.Float => "coerceFloatPos"
    case machine.CType.Void => sys.error("Should not coerce from Void to Pos")
  }

  def coercePosCTpe(tpe: machine.CType): String = tpe match {
    case machine.CType.Ptr => "coercePosPtr"
    case machine.CType.Obj => "coercePosObj"
    case machine.CType.Integer(64, _) => "coercePosInt"
    case machine.CType.Integer(bits, signed) => s"coercePos${if (signed) "I" else "U"}${bits}"
    case machine.CType.Double => "coercePosDouble"
    case machine.CType.Float => "coercePosFloat"
    case machine.CType.Void => sys.error("Should not coerce from Pos to Void")
  }

  val positiveType = NamedType("Pos");
  // TODO multiple methods (should be pointer to vtable)
  val negativeType = NamedType("Neg");
  val methodType = PointerType();
  val returnAddressType = NamedType("ReturnAddress");
  val sharerType = NamedType("Sharer");
  val eraserType = NamedType("Eraser");
  val frameHeaderType = NamedType("FrameHeader");
  // the size of `%FrameHeader` in rts.ll, being the return address only (sharer and eraser are computed through this)
  val frameHeaderSize = 8
  val environmentType = NamedType("Environment");
  val objectType = NamedType("Object");
  val headerType = NamedType("Header");
  val CObjectType = NamedType("CObject");
  val stackPointerType = NamedType("StackPointer");
  val stackType = NamedType("Stack");
  // what Effekt functions return (see `%Return` in rts.ll)
  val returnedType = NamedType("Return");
  val stackAndPointerType = StructureType(List(stackType, stackPointerType), packed = false);
  val resumptionType = NamedType("Resumption");
  val promptType = NamedType("Prompt");
  val referenceType = NamedType("Reference");

  def transform(tpe: machine.CType): Type = tpe match {
    case machine.CType.Ptr => PointerType()
    case machine.CType.Obj => CObjectType
    case machine.CType.Integer(8, _) => IntegerType8()
    case machine.CType.Integer(16, _) => IntegerType16()
    case machine.CType.Integer(32, _) => IntegerType32()
    case machine.CType.Integer(64, _) => IntegerType64()
    case machine.CType.Integer(bits, _) => sys.error(s"No C integer type has ${bits} bits")
    case machine.CType.Double => DoubleType()
    case machine.CType.Float => FloatType()
    case machine.CType.Void => VoidType()
  }

  def transform(tpe: machine.Type): Type = tpe match {
      case machine.Positive()          => positiveType
      case machine.Negative()          => negativeType
      case machine.Type.Prompt()       => promptType
      case machine.Type.Stack()        => resumptionType
      case machine.Type.Int()          => IntegerType64()
      case machine.Type.Byte()         => IntegerType8()
      case machine.Type.Double()       => DoubleType()
      case machine.Type.Reference(tpe) => referenceType
      case machine.Type.CTpe(ctpe)     => transform(ctpe)
    }

  def environmentSize(environment: machine.Environment): Int =
    environment.map { case machine.Variable(_, typ) => typeSize(typ) }.sum

  /**
   * Number of bytes reserved for a value of this type in objects and stack frames.
   */
  def typeSize(tpe: machine.Type): Int =
    tpe match {
      case machine.Positive() => 16
      case machine.Negative() => 16
      case machine.Type.Prompt() => 8
      case machine.Type.Stack() => 8
      case machine.Type.Int() => 8
      case machine.Type.Byte() => 8 // rounded up to full word
      case machine.Type.Double() => 8
      case machine.Type.Reference(_) => 16
      case CT@machine.Type.CTpe(_) => typeSize(CT)
    }

  def typeSize(tpe: machine.Type.CTpe): Int = tpe match {
    case machine.Type.CTpe(tpe) => tpe match {
      case machine.CType.Ptr => 8
      case machine.CType.Obj => 8
      case machine.CType.Integer(_, _) => 8 // rounded up to a full word
      case machine.CType.Double => 8
      case machine.CType.Float => 8 // rounded up to full word
      case machine.CType.Void => 0
    }
  }

  def defineFunction(name: String, parameters: List[Parameter])(prog: (FunctionContext, BlockContext) ?=> Terminator): ModuleContext ?=> Unit = {
    implicit val FC = FunctionContext();
    implicit val BC = BlockContext();

    val terminator = prog;

    val basicBlocks = FC.basicBlocks; FC.basicBlocks = null;
    val instructions = BC.instructions; BC.instructions = null;

    val entryBlock = BasicBlock("entry", instructions, terminator);
    val function = Function(Private(), Ccc(), VoidType(), name, parameters, entryBlock :: basicBlocks);

    emit(function)
  }

  def defineCWrapperFunction(name: String, parameters: List[Parameter], returnType: Type)(prog: (FunctionContext, BlockContext) ?=> Terminator): ModuleContext ?=> Unit = {
    implicit val FC = FunctionContext();
    implicit val BC = BlockContext();

    val terminator = prog;

    val basicBlocks = FC.basicBlocks; FC.basicBlocks = null;
    val instructions = BC.instructions; BC.instructions = null;

    val entryBlock = BasicBlock("entry", instructions, terminator);
    val function = Function(Private(), Ccc(), returnType, name, parameters, entryBlock :: basicBlocks);

    emit(function)
  }

  /**
   * Defines an Effekt function. If it `takesReturnAddress` (definitions and operations), the
   * return address of the topmost frame arrives in a register, as its third parameter. Otherwise
   * (the return addresses of frames) it is in memory, as the header of the topmost frame.
   */
  def defineLabel(name: String, parameters: List[Parameter], prefix: Option[Operand] = None, takesReturnAddress: Boolean = false)(prog: (FunctionContext, BlockContext) ?=> Terminator): ModuleContext ?=> Unit = {
    implicit val FC = FunctionContext();
    implicit val BC = BlockContext();
    val returnAddressParameter = Parameter(returnAddressType, "returnAddress")
    BC.returnAddress = if (takesReturnAddress) Some(LocalReference(returnAddressType, returnAddressParameter.name)) else None
    readStackRegisters()

    val terminator = prog;

    val basicBlocks = FC.basicBlocks; FC.basicBlocks = null;
    val instructions = BC.instructions; BC.instructions = null;

    val entryBlock = BasicBlock("entry", instructions, terminator);
    val function = Function(Private(), Tailcc(), returnedType, name, (if (takesReturnAddress) List(returnAddressParameter) else Nil) ++ parameters, entryBlock :: basicBlocks, prefix);

    emit(function)
  }

  // A sharer/eraser of a frame are stored before the return address's code as offsets from it (see `shareFrames` and `eraseFrames` in rts.ll)
  def frameDescriptor(returnAddressName: String, sharer: ConstantGlobal, eraser: ConstantGlobal): Operand =
    ConstantArray(IntegerType64(), List(ConstantOffset(sharer.name, returnAddressName), ConstantOffset(eraser.name, returnAddressName)))

  /**
   * The return address of a native call: it returns natively what it receives, in the two words of
   * `%Return`. It is a frame without environment, but never part of a captured stack (see `DirectCalls`).
   */
  def getDirectReturn(types: List[machine.Type])(using C: ModuleContext): ConstantGlobal =
    C.directReturns.getOrElseUpdate(types, {
      val name = freshName("directReturn")
      val values = types.map { tpe => machine.Variable(freshName("value"), tpe) }
      val parameters = values.map { case machine.Variable(n, tpe) => Parameter(transform(tpe), n) }
      val sharer = getSharer(Nil, StackFrameSharer)
      val eraser = getEraser(Nil, StackFrameEraser)
      defineLabel(name, parameters, Some(frameDescriptor(name, sharer, eraser))) {
        emit(Comment(s"direct return, ${values.length} values"))
        val words = returnedWords(values.flatMap(packValue), types.flatMap { tpe => parts(tpe).get })
        val fields = words
        val result = fields.zipWithIndex.foldLeft[Operand](ConstantAggregateZero(returnedType)) { case (aggregate, (part, i)) =>
          val next = LocalReference(returnedType, freshName("returned"))
          emit(InsertValue(next.name, aggregate, part, i))
          next
        }
        Ret(result)
      }
      ConstantGlobal(name)
    })

  // The results of a native call are returned in the two words of `%Return`, an `i64` and a `ptr`.
  // Each value consists of parts that are an `i64` or a `ptr`; with two parts of the same kind, one is converted.

  def parts(tpe: machine.Type): Option[List[Type]] = tpe match {
    case machine.Positive() => Some(List(IntegerType64(), PointerType()))
    case machine.Negative() => Some(List(PointerType(), PointerType()))
    case machine.Type.Reference(_) => Some(List(PointerType(), IntegerType64()))
    case machine.Type.Int() | machine.Type.Byte() | machine.Type.Double() => Some(List(IntegerType64()))
    case machine.Type.Prompt() | machine.Type.Stack() => Some(List(PointerType()))
    case machine.Type.CTpe(machine.CType.Ptr | machine.CType.Obj) => Some(List(PointerType()))
    case machine.Type.CTpe(machine.CType.Integer(_, _) | machine.CType.Double | machine.CType.Float) => Some(List(IntegerType64()))
    case machine.Type.CTpe(machine.CType.Void) => None
  }

  def returnedInRegisters(values: machine.Environment): Boolean =
    values.map { v => parts(v.tpe) }.foldLeft[Option[Int]](Some(0)) { (n, p) => for { n <- n; p <- p } yield n + p.size }.exists(_ <= 2)

  /** Where each part goes: the indices into `%Return` (0 is the `i64`, 1 the `ptr`). */
  def slots(kinds: List[Type]): List[Int] = kinds match {
    case List(PointerType()) => List(1)
    case List(_) => List(0)
    case List(PointerType(), IntegerType64()) => List(1, 0)
    case List(_, _) => List(0, 1)
    case _ => Nil
  }

  def packValue(value: machine.Variable)(using ModuleContext, FunctionContext, BlockContext): List[Operand] = {
    def cast(operation: String, operand: Operand, tpe: Type): Operand = {
      val result = LocalReference(tpe, freshName("part")); emit(Cast(result.name, operation, operand, tpe)); result
    }
    def bitcast(operand: Operand, tpe: Type): Operand = {
      val result = LocalReference(tpe, freshName("part")); emit(BitCast(result.name, operand, tpe)); result
    }
    def field(i: Int, tpe: Type): Operand = {
      val result = LocalReference(tpe, freshName("part")); emit(ExtractValue(result.name, transform(value), i)); result
    }
    value.tpe match {
      case machine.Positive() => List(field(0, IntegerType64()), field(1, PointerType()))
      case machine.Negative() => List(field(0, PointerType()), field(1, PointerType()))
      case machine.Type.Reference(_) => List(field(0, PointerType()), field(1, IntegerType64()))
      case machine.Type.Byte() => List(cast("zext", transform(value), IntegerType64()))
      case machine.Type.Double() | machine.Type.CTpe(machine.CType.Double) => List(bitcast(transform(value), IntegerType64()))
      case machine.Type.CTpe(machine.CType.Float) => List(cast("zext", bitcast(transform(value), IntegerType32()), IntegerType64()))
      case machine.Type.CTpe(machine.CType.Integer(bits, _)) if bits < 64 => List(cast("zext", transform(value), IntegerType64()))
      case _ => List(transform(value))
    }
  }

  /** The two words of `%Return` holding these parts. */
  def returnedWords(parts: List[Operand], kinds: List[Type])(using ModuleContext, FunctionContext, BlockContext): List[Operand] = {
    val words: Array[Operand] = Array(ConstantInt(0), ConstantNull(PointerType()))
    parts.zip(kinds).zip(slots(kinds)).foreach { case ((part, kind), slot) =>
      words(slot) = (kind, slot) match {
        case (PointerType(), 0) => val r = LocalReference(IntegerType64(), freshName("word")); emit(Cast(r.name, "ptrtoint", part, IntegerType64())); r
        case (IntegerType64(), 1) => val r = LocalReference(PointerType(), freshName("word")); emit(Cast(r.name, "inttoptr", part, PointerType())); r
        case _ => part
      }
    }
    words.toList
  }

  /** Binds the parameters of a frame to what a native call returned. */
  def unpackReturned(parameters: machine.Environment, returned: Operand)(using ModuleContext, FunctionContext, BlockContext): Unit = {
    val kinds = parameters.flatMap { p => parts(p.tpe).get }
    val words = slots(kinds).zip(kinds).map { (slot, kind) =>
      val word = LocalReference(if (slot == 0) IntegerType64() else PointerType(), freshName("word"))
      emit(ExtractValue(word.name, returned, slot))
      (slot, kind) match {
        case (0, PointerType()) => val r = LocalReference(PointerType(), freshName("part")); emit(Cast(r.name, "inttoptr", word, PointerType())); r
        case (1, IntegerType64()) => val r = LocalReference(IntegerType64(), freshName("part")); emit(Cast(r.name, "ptrtoint", word, IntegerType64())); r
        case _ => word
      }
    }
    var remaining = words
    parameters.foreach { case machine.Variable(name, tpe) =>
      val n = parts(tpe).get.size
      val mine = remaining.take(n); remaining = remaining.drop(n)
      def aggregate(fields: List[Operand]): Unit = {
        val partial = LocalReference(transform(tpe), freshName("partial"))
        emit(InsertValue(partial.name, ConstantAggregateZero(transform(tpe)), fields(0), 0))
        emit(InsertValue(name, partial, fields(1), 1))
      }
      tpe match {
        case machine.Positive() | machine.Negative() | machine.Type.Reference(_) => aggregate(mine)
        case machine.Type.Byte() => emit(Cast(name, "trunc", mine.head, IntegerType8()))
        case machine.Type.Double() | machine.Type.CTpe(machine.CType.Double) => emit(BitCast(name, mine.head, DoubleType()))
        case machine.Type.CTpe(machine.CType.Float) =>
          val bits = LocalReference(IntegerType32(), freshName("part")); emit(Cast(bits.name, "trunc", mine.head, IntegerType32())); emit(BitCast(name, bits, FloatType()))
        case machine.Type.CTpe(machine.CType.Integer(bits, _)) if bits < 64 => emit(Cast(name, "trunc", mine.head, transform(tpe)))
        case machine.Type.Int() | machine.Type.CTpe(machine.CType.Integer(_, _)) => emit(Add(name, mine.head, ConstantInt(0)))
        case _ => emit(BitCast(name, mine.head, transform(tpe)))
      }
    }
  }

  /** Calls an Effekt function as a guaranteed tail call, passing on what it returns. */
  def tailCall(name: Operand, arguments: List[Operand])(using ModuleContext, BlockContext): Terminator = {
    writeStackRegisters()
    val returned = LocalReference(returnedType, freshName("returned"))
    emit(Call(returned.name, Tailcc(), returnedType, name, arguments, musttail = true))
    Ret(returned)
  }

  // The current stack and its stack pointer are in x20 and x21 at every call and return of an Effekt
  // function; inside a function, they are values like any other.
  val getStackIntrinsic = ConstantGlobal("llvm.aarch64.effekt.get.stack")
  val setStackIntrinsic = ConstantGlobal("llvm.aarch64.effekt.set.stack")
  val getStackPointerIntrinsic = ConstantGlobal("llvm.aarch64.effekt.get.sp")
  val setStackPointerIntrinsic = ConstantGlobal("llvm.aarch64.effekt.set.sp")

  /** Binds `%stack` and `%stackPointer` to x20 and x21, on entry to an Effekt function. */
  def readStackRegisters()(using BlockContext): Unit = {
    emit(Call("stack", Ccc(), stackType, getStackIntrinsic, Nil))
    emit(Call("stackPointer", Ccc(), stackPointerType, getStackPointerIntrinsic, Nil))
    setStack(LocalReference(stackType, "stack"), LocalReference(stackPointerType, "stackPointer"))
  }

  /** Puts the current stack and its stack pointer into x20 and x21, before a call of an Effekt function. */
  def writeStackRegisters()(using BlockContext): Unit = {
    emit(Call("_", Ccc(), VoidType(), setStackIntrinsic, List(getStack())))
    emit(Call("_", Ccc(), VoidType(), setStackPointerIntrinsic, List(getStackPointer())))
  }

  /** Binds the stack and its stack pointer to x20 and x21, after a native call. */
  def rereadStackRegisters()(using ModuleContext, BlockContext): Unit = {
    val stack = LocalReference(stackType, freshName("stack"))
    val stackPointer = LocalReference(stackPointerType, freshName("stackPointer"))
    emit(Call(stack.name, Ccc(), stackType, getStackIntrinsic, Nil))
    emit(Call(stackPointer.name, Ccc(), stackPointerType, getStackPointerIntrinsic, Nil))
    setStack(stack, stackPointer)
  }


  def initialEnvironmentPointer = LocalReference(environmentType, "environment")

  def loadEnvironment(environmentPointer: Operand, environment: machine.Environment, alias: AliasInfo)(using ModuleContext, FunctionContext, BlockContext): Unit = {
    if (environment.isEmpty) {
      ()
    } else {
      loadEnvironmentAt(environmentPointer, environment, alias);
    }
  }

  def storeEnvironment(environmentPointer: Operand, environment: machine.Environment, alias: AliasInfo)(using ModuleContext, FunctionContext, BlockContext): Unit = {
    if (environment.isEmpty) {
      ()
    } else {
      storeEnvironmentAt(environmentPointer, environment, alias);
    }
  }

  def getConsumer(environment: machine.Environment, freeInBody: Set[machine.Variable])(using C: ModuleContext): ConstantGlobal = {
    val types = environment.map { _.tpe }
    val kept = environment.map(freeInBody.contains)

    C.consumers.getOrElseUpdate((types, kept), {
      val consumer = ConstantGlobal(freshName("consumer"))
      defineFunction(consumer.name, List(Parameter(objectType, "object"))) {
        emit(Comment(s"consumer, ${environment.length} free variables, ${kept.count(identity)} kept"))
        val `object` = LocalReference(objectType, "object")
        val referenceCountPointer = LocalReference(PointerType(), freshName("referenceCount_pointer"))
        val referenceCount = LocalReference(IntegerType64(), freshName("referenceCount"))
        emit(GetElementPtr(referenceCountPointer.name, headerType, `object`, List(0, 0)))
        emit(Load(referenceCount.name, IntegerType64(), referenceCountPointer, 8, Object))

        val freshEnvironment = environment.map {
          case machine.Variable(name, tpe) => machine.Variable(freshName(name), tpe)
        }
        val keptValues = freshEnvironment.zip(kept).collect { case (value, true) => value }
        val droppedValues = freshEnvironment.zip(kept).collect { case (value, false) => value }
        val environmentReference = LocalReference(environmentType, freshName("environment"))
        emit(Call(environmentReference.name, Ccc(), environmentType, objectEnvironment, List(`object`)))
        loadEnvironmentAt(environmentReference, freshEnvironment, Object)

        val uniqueLabel = freshName("unique")
        {
          implicit val BC = BlockContext()
          emit(Call("_", Ccc(), VoidType(), free, List(`object`)))
          droppedValues.foreach(eraseValue)
          emit(BasicBlock(uniqueLabel, BC.instructions, RetVoid()))
        }

        val sharedLabel = freshName("shared")
        {
          implicit val BC = BlockContext()
          val decremented = LocalReference(IntegerType64(), freshName("referenceCount"))
          emit(Add(decremented.name, referenceCount, ConstantInt(-1)))
          emit(Store(referenceCountPointer, decremented, 8, Object))
          keptValues.foreach(shareValue)
          emit(BasicBlock(sharedLabel, BC.instructions, RetVoid()))
        }

        val unique = LocalReference(IntegerType1(), freshName("unique"))
        emit(Icmp(unique.name, "eq", IntegerType64(), referenceCount, ConstantInt(0)))
        CondBr(unique, uniqueLabel, sharedLabel)
      }
      consumer
    })
  }

  def getEraser(environment: machine.Environment, kind: EraserKind)(using C: ModuleContext): ConstantGlobal = {
    val types = environment.map{ _.tpe };
    val freshEnvironment = environment.map{
      case machine.Variable(name, tpe) => machine.Variable(freshName(name), tpe)
    };

    C.erasers.getOrElseUpdate((types, kind), {
      kind match {
        case ObjectEraser =>
          val eraser = ConstantGlobal(freshName("eraser"));
          defineFunction(eraser.name, List(Parameter(positiveType, "value"))) {
            emit(Comment(s"${kind} eraser, ${freshEnvironment.length} free variables"))

            emit(ExtractValue("object", LocalReference(positiveType, "value"), 1))
            val environment = LocalReference(environmentType, freshName("environment"))
            emit(Call(environment.name, Ccc(), environmentType, objectEnvironment, List(LocalReference(objectType, "object"))));
            // TODO avoid unnecessary loads
            loadEnvironmentAt(environment, freshEnvironment, Object);
            emit(Call("_", Ccc(), VoidType(), free, List(LocalReference(objectType, "object"))));
            // the last field that holds an object is erased by a guaranteed tail call (see erasePositive in rts.ll)
            val last = freshEnvironment.findLast { value => value.tpe == machine.Positive() || value.tpe == machine.Negative() }
            eraseValues(freshEnvironment, last.toSet)
            last.foreach { value =>
              value.tpe match {
                case machine.Negative() =>
                  val boxed = LocalReference(positiveType, freshName("boxed"))
                  emit(Call(boxed.name, Ccc(), positiveType, ConstantGlobal("coerceNegPos"), List(transform(value))))
                  emit(Call("_", Ccc(), VoidType(), erasePositive, List(boxed), musttail = true))
                case _ =>
                  emit(Call("_", Ccc(), VoidType(), erasePositive, List(transform(value)), musttail = true))
              }
            }
            RetVoid()
          };
          eraser
        case StackEraser | StackFrameEraser =>
          val eraser = ConstantGlobal(freshName("eraser"));
          defineFunction(eraser.name, List(Parameter(stackPointerType, "stackPointer"))) {
            emit(Comment(s"${kind} eraser, ${freshEnvironment.length} free variables"))

            val nextStackPointer = LocalReference(stackPointerType, freshName("stackPointer"));
            emit(GetElementPtr(nextStackPointer.name, IntegerType8(), LocalReference(stackPointerType, "stackPointer"), List(environmentSize(freshEnvironment))));
            loadEnvironmentAt(LocalReference(stackPointerType, "stackPointer"), freshEnvironment, StackPointer);

            eraseValues(freshEnvironment, Set());
            val next = if (kind == StackEraser) freeStack else eraseFrames // TODO: improve this (in RTS?)
            emit(Call("_", Ccc(), VoidType(), next, List(nextStackPointer)));
            RetVoid()
          };
          eraser
      }
    })
  }

  def getSharer(environment: machine.Environment, kind: SharerKind)(using C: ModuleContext): ConstantGlobal = {
    val types = environment.map{ _.tpe };
    val freshEnvironment = environment.map{
      case machine.Variable(name, tpe) => machine.Variable(freshName(name), tpe)
    };

    C.sharers.getOrElseUpdate((types, kind), {
      val sharer = ConstantGlobal(freshName("sharer"));
      defineFunction(sharer.name, List(Parameter(stackPointerType, "stackPointer"))) {
        emit(Comment(s"${kind} sharer, ${freshEnvironment.length} free variables"))

        val nextStackPointer = LocalReference(stackPointerType, freshName("stackPointer"));
        emit(GetElementPtr(nextStackPointer.name, IntegerType8(), LocalReference(stackPointerType, "stackPointer"), List(environmentSize(freshEnvironment))));
        loadEnvironmentAt(LocalReference(stackPointerType, "stackPointer"), freshEnvironment, StackPointer);

        shareValues(freshEnvironment, Set.from(freshEnvironment));

        if (kind == StackFrameSharer) // TODO: improve this (in RTS?)
          emit(Call("_", Ccc(), VoidType(), shareFrames, List(nextStackPointer)));
        RetVoid()
      }
      sharer
    })
  }

  def produceObject(role: String, environment: machine.Environment, freeInBody: Set[machine.Variable])(using ModuleContext, FunctionContext, BlockContext): Operand = {
    if (environment.isEmpty) {
      ConstantNull(objectType)
    } else {
      val objectReference = LocalReference(objectType, freshName(role));
      val environmentReference = LocalReference(environmentType, freshName("environment"));
      val size = ConstantInt(environmentSize(environment));
      val eraser = getEraser(environment, ObjectEraser)

      emit(Call(objectReference.name, Ccc(), objectType, newObject, List(eraser, size)));
      emit(Call(environmentReference.name, Ccc(), environmentType, objectEnvironment, List(objectReference)));
      shareValues(environment, freeInBody);
      storeEnvironment(environmentReference, environment, Object);
      objectReference
    }
  }

  def consumeObject(`object`: Operand, environment: machine.Environment, freeInBody: Set[machine.Variable])(using ModuleContext, FunctionContext, BlockContext): Unit = {
    if (environment.isEmpty) {
      ()
    } else {
      val environmentReference = LocalReference(environmentType, freshName("environment"));
      emit(Call(environmentReference.name, Ccc(), environmentType, objectEnvironment, List(`object`)));
      loadEnvironment(environmentReference, environment, Object);
      emit(Call("_", Ccc(), VoidType(), getConsumer(environment, freeInBody), List(`object`)));
    }
  }

  /**
   * Pushes the environment of a frame. Its return address goes into the register; the one that was
   * there before goes into memory, above the environment, as the header of the frame beneath.
   */
  def pushFrameOnto(environment: machine.Environment, returnAddressName: String)(using ModuleContext, FunctionContext, BlockContext) = {
    val size = environmentSize(environment);
    val header = BC.returnAddress

    // room for a header below the environment too: the return address assumes it (see `assumeFrameHeaderWasPopped`)
    updateStack(checkLimit, stackArguments :+ ConstantInt(size + frameHeaderSize + (if (header.isDefined) frameHeaderSize else 0)))

    header.foreach(pushReturnAddress)

    if (size > 0) pushEnvironment(environment)

    BC.returnAddress = Some(ConstantGlobal(returnAddressName))
  }

  /** Stores a return address as the header of the topmost frame; the caller checked the limit. */
  def pushReturnAddress(returnAddress: Operand)(using ModuleContext, FunctionContext, BlockContext): Unit = {
    val headerPointer = LocalReference(stackPointerType, freshName("stackPointer"));
    emit(Call(headerPointer.name, Ccc(), stackPointerType, stackAllocate, List(getStackPointer(), ConstantInt(frameHeaderSize))));
    setStackPointer(headerPointer);
    val returnAddressPointer = LocalReference(PointerType(), freshName("returnAddress_pointer"));
    emit(GetElementPtr(returnAddressPointer.name, frameHeaderType, headerPointer, List(0, 0)));
    emit(Store(returnAddressPointer, returnAddress, 8, StackPointer));
  }

  /** Pushes an environment; the caller checked the limit. The stack grows downward: it is stored at the new stack pointer. */
  def pushEnvironment(environment: machine.Environment)(using ModuleContext, FunctionContext, BlockContext): Unit = {
    val stackPointer = LocalReference(stackPointerType, freshName("stackPointer"));
    emit(Call(stackPointer.name, Ccc(), stackPointerType, stackAllocate, List(getStackPointer(), ConstantInt(environmentSize(environment)))));
    setStackPointer(stackPointer);
    storeEnvironmentAt(stackPointer, environment, StackPointer);
  }

  /** Moves the return address from the register into memory, so that the stack is complete in memory. */
  def spillReturnAddress()(using ModuleContext, FunctionContext, BlockContext): Unit =
    BC.returnAddress.foreach { returnAddress =>
      updateStack(checkLimit, stackArguments :+ ConstantInt(frameHeaderSize))
      pushReturnAddress(returnAddress)
      BC.returnAddress = None
    }

  /** The return address of the topmost frame, popped from memory if it is not in the register. */
  def returnAddressInRegister()(using ModuleContext, FunctionContext, BlockContext): Operand =
    BC.returnAddress.getOrElse {
      val returnAddress = LocalReference(returnAddressType, freshName("returnAddress"));
      popReturnAddressFrom(returnAddress.name);
      BC.returnAddress = Some(returnAddress)
      returnAddress
    }

  /**
   * `effektcc` passes 22 integer words and 8 floating-point values in registers and nothing on the native
   * stack. Arguments are passed in registers, in order, while they fit after the `taken` integer registers
   * (return address, closure); the others are passed on Effekt's stack, pushed by the caller right before
   * the call and popped by the callee on entry.
   */
  def splitArguments(taken: Int, arguments: machine.Environment): (machine.Environment, machine.Environment) = {
    def words(tpe: machine.Type): (Int, Int) = tpe match {
      case machine.Type.Double() | machine.Type.CTpe(machine.CType.Double | machine.CType.Float) => (0, 1)
      case _ => (parts(tpe).map(_.size).getOrElse(0), 0)
    }
    var integers = taken
    var floats = 0
    arguments.partition { argument =>
      val (i, f) = words(argument.tpe)
      val fits = integers + i <= 22 && floats + f <= 8
      if (fits) { integers += i; floats += f }
      fits
    }
  }

  /** Pushes the arguments that do not fit in registers (see [[splitArguments]]). */
  def pushArguments(arguments: machine.Environment)(using ModuleContext, FunctionContext, BlockContext): Unit =
    if (arguments.nonEmpty) {
      val size = environmentSize(arguments)
      emit(Comment(s"${arguments.length} arguments on the stack"))
      updateStack(checkLimit, stackArguments :+ ConstantInt(size))
      pushEnvironment(arguments)
    }

  /** Pops the parameters that do not fit in registers (see [[splitArguments]]). */
  def popArguments(parameters: machine.Environment)(using ModuleContext, FunctionContext, BlockContext): Unit =
    popEnvironmentFrom(parameters)

  def popEnvironmentFrom(environment: machine.Environment)(using ModuleContext, FunctionContext, BlockContext): Unit = {
    if (environment.isEmpty) {
      ()
    } else {
      loadEnvironmentAt(getStackPointer(), environment, StackPointer)
      val stackPointer = LocalReference(stackPointerType, freshName("stackPointer"));
      val size = ConstantInt(environmentSize(environment));
      emit(Call(stackPointer.name, Ccc(), stackPointer.tpe, stackDeallocate, stackArguments :+ size));
      setStackPointer(stackPointer);
    }
  }

  def environmentType(environment: machine.Environment): Type =
    StructureType(environment.map {
      case machine.Variable(_, tpe) => transform(tpe)
    }, packed = true)

  def storeEnvironmentAt(pointer: Operand, environment: machine.Environment, alias: AliasInfo)(using ModuleContext, FunctionContext, BlockContext): Unit = {
    val `type` = environmentType(environment)
    environment.zipWithIndex.foreach {
      case (machine.Variable(name, tpe), i) =>
        val field = LocalReference(PointerType(), freshName(name + "_pointer"));
        emit(GetElementPtr(field.name, `type`, pointer, List(0, i)));
        emit(Store(field, transform(machine.Variable(name, tpe)), 1, alias))
    }
  }

  def loadEnvironmentAt(pointer: Operand, environment: machine.Environment, alias: AliasInfo)(using ModuleContext, FunctionContext, BlockContext): Unit = {
    val `type` = environmentType(environment)
    environment.zipWithIndex.foreach {
      case (machine.Variable(name, tpe), i) =>
        val field = LocalReference(PointerType(), freshName(name + "_pointer"));
        emit(GetElementPtr(field.name, `type`, pointer, List(0, i)));
        emit(Load(name, transform(tpe), field, 1, alias))
    }
  }

  def shareValues(values: machine.Environment, freeInBody: Set[machine.Variable])(using FunctionContext, BlockContext): Unit = {
    @tailrec
    def loop(values: machine.Environment): Unit = {
      values match {
        case Nil => ()
        case value :: values =>
        if values.contains(value) then {
          shareValue(value);
          loop(values)
        } else if freeInBody.contains(value) then {
          shareValue(value);
          loop(values)
        } else {
          loop(values)
        }
      }
    };
    loop(values)
  }

  def eraseValues(environment: machine.Environment, freeInBody: Set[machine.Variable])(using ModuleContext, FunctionContext, BlockContext): Unit =
    environment.foreach { value =>
      if !freeInBody.contains(value) then eraseValue(value)
    }

  def shareValue(value: machine.Variable)(using FunctionContext, BlockContext): Unit = {
    Option(value.tpe).collect {
      case machine.Positive()    => Call("_", Ccc(), VoidType(), sharePositive, List(transform(value)))
      case machine.Negative()    => Call("_", Ccc(), VoidType(), shareNegative, List(transform(value)))
      case machine.Type.Stack()  => Call("_", Ccc(), VoidType(), shareResumption, List(transform(value)))
      case machine.Type.CTpe(machine.CType.Obj) => Call("_", Ccc(), VoidType(), shareCObject, List(transform(value)))
    }.map(emit)
  }

  def eraseValue(value: machine.Variable)(using FunctionContext, BlockContext): Unit = {
    Option(value.tpe).collect {
      case machine.Positive()    => Call("_", Ccc(), VoidType(), erasePositive, List(transform(value)))
      case machine.Negative()    => Call("_", Ccc(), VoidType(), eraseNegative, List(transform(value)))
      case machine.Type.Stack()  => Call("_", Ccc(), VoidType(), eraseResumption, List(transform(value)))
      case machine.Type.CTpe(machine.CType.Obj) => Call("_", Ccc(), VoidType(), eraseCObject, List(transform(value)))
    }.map(emit)
  }

  def popReturnAddressFrom(returnAddressName: String)(using ModuleContext, FunctionContext, BlockContext): Unit = {

    val returnAddressPointer = LocalReference(PointerType(), freshName("returnAddress_pointer"));
    emit(GetElementPtr(returnAddressPointer.name, frameHeaderType, getStackPointer(), List(0, 0)));
    emit(Load(returnAddressName, returnAddressType, returnAddressPointer, 8, StackPointer));

    val stackPointer = LocalReference(stackPointerType, freshName("stackPointer"));
    emit(Call(stackPointer.name, Ccc(), stackPointer.tpe, stackDeallocate, stackArguments :+ ConstantInt(frameHeaderSize)));
    setStackPointer(stackPointer);
  }

  val newObject = ConstantGlobal("newObject");
  val objectEnvironment = ConstantGlobal("objectEnvironment");

  val sharePositive = ConstantGlobal("sharePositive");
  val shareNegative = ConstantGlobal("shareNegative");
  val shareCObject = ConstantGlobal("effekt_share");
  val shareResumption = ConstantGlobal("shareResumption");
  val shareFrames = ConstantGlobal("shareFrames");

  val eraseCObject = ConstantGlobal("effekt_erase");
  val erasePositive = ConstantGlobal("erasePositive");
  val eraseNegative = ConstantGlobal("eraseNegative");
  val eraseResumption = ConstantGlobal("eraseResumption");
  val eraseFrames = ConstantGlobal("eraseFrames");

  val freeStack = ConstantGlobal("freeStack")
  val free = ConstantGlobal("free")

  val hole = ConstantGlobal("hole");
  val unmatchedTag = ConstantGlobal("unmatched_tag");
  val assume = ConstantGlobal("llvm.assume");

  val newReference = ConstantGlobal("newReference")
  val getVarPointer = ConstantGlobal("getVarPointer")

  val reset = ConstantGlobal("reset");
  val resume = ConstantGlobal("resume");
  val shift = ConstantGlobal("shift");
  val currentPrompt = ConstantGlobal("currentPrompt");
  val underflowStack = ConstantGlobal("underflowStack");
  val runTopLevel = ConstantGlobal("runTopLevel");
  val checkLimit = ConstantGlobal("checkLimit")
  val stackAllocate = ConstantGlobal("stackAllocate");
  val stackDeallocate = ConstantGlobal("stackDeallocate");
  val saveStackPointer = ConstantGlobal("saveStackPointer");

  /**
   * Extra info in context
   */
  class ModuleContext(val debug: Boolean) {
    var counter = 0;
    var definitions: List[Definition] = List();
    val consumers = mutable.HashMap[(List[machine.Type], List[Boolean]), ConstantGlobal]();
    val erasers = mutable.HashMap[(List[machine.Type], EraserKind), ConstantGlobal]();
    val sharers = mutable.HashMap[(List[machine.Type], SharerKind), ConstantGlobal]();
    // which calls are native (see `DirectCalls`), the definition being translated, and the return addresses of native calls
    var directCalls: DirectCalls = DirectCalls(Nil);
    var definition: String = "";
    val directReturns = mutable.HashMap[List[machine.Type], ConstantGlobal]();
  }

  def emit(definition: Definition)(using C: ModuleContext) =
    C.definitions = C.definitions :+ definition

  def freshName(name: String)(using C: ModuleContext): String = {
    C.counter = C.counter + 1;
    name + "_" + C.counter
  }

  class FunctionContext() {
    var basicBlocks: List[BasicBlock] = List();
  }

  def emit(basicBlock: BasicBlock)(using C: FunctionContext) =
    C.basicBlocks = C.basicBlocks :+ basicBlock

  class BlockContext() {
    var stack: Operand = LocalReference(stackType, "stack");
    var stackPointer: Operand = LocalReference(stackPointerType, "stackPointer");
    // the return address of the topmost frame, if it is in a register; otherwise it is in memory
    var returnAddress: Option[Operand] = None;
    var instructions: List[Instruction] = List();
  }

  def emit(instruction: Instruction)(using C: BlockContext) =
    C.instructions = C.instructions :+ instruction

  def getStack()(using C: BlockContext) =
    C.stack

  def getStackPointer()(using C: BlockContext) =
    C.stackPointer

  def setStack(stack: Operand, stackPointer: Operand)(using C: BlockContext) = {
    C.stack = stack;
    C.stackPointer = stackPointer;
  }

  def setStackPointer(stackPointer: Operand)(using C: BlockContext) =
    C.stackPointer = stackPointer;


  def stackArguments(using BlockContext): List[Operand] = List(getStack(), getStackPointer())

  /** Calls a runtime operation that returns the new current stack and its stack pointer. */
  def updateStack(operation: Operand, arguments: List[Operand])(using ModuleContext, BlockContext): Unit = {
    val stackAndPointer = LocalReference(stackAndPointerType, freshName("stackAndPointer"))
    emit(Call(stackAndPointer.name, Ccc(), stackAndPointerType, operation, arguments))
    setStackFrom(stackAndPointer)
  }

  def setStackFrom(stackAndPointer: Operand)(using ModuleContext, BlockContext): Unit = {
    val stack = LocalReference(stackType, freshName("stack"))
    val stackPointer = LocalReference(stackPointerType, freshName("stackPointer"))
    emit(ExtractValue(stack.name, stackAndPointer, 0))
    emit(ExtractValue(stackPointer.name, stackAndPointer, 1))
    setStack(stack, stackPointer)
  }

  val escapeSeqs: Map[Char, String] = Map('\'' -> raw"'", '\"' -> raw"\"", '\\' -> raw"\\", '\n' -> raw"\n", '\t' -> raw"\t", '\r' -> raw"\r")

  def escape(scalaString: String): String =
    scalaString.foldLeft(StringBuilder()) { (acc, c) =>
      escapeSeqs.get(c) match {
        case Some(s) => acc ++= s
        case None => acc += c
      }
    }.toString()
}
