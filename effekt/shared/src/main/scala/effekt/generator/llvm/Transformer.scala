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

  val llvmFeatureFlags: List[String] = List("llvm", "c") ++ Architecture.values.map(_.featureFlag)

  def transform(program: machine.Program)(using C: Context): List[Definition] = program match {
    case machine.Program(declarations, definitions, entry) =>

      given MC: ModuleContext = ModuleContext(debug = C.config.debug(), C.config.llvmArchitecture());
      // before the runtime, which uses it (see rts.ll)
      emit(Verbatim(s"%Return = type { ${List.tabulate(returnedWordCount) { i => if (i % 2 == 0) "i64" else "ptr" }.mkString(", ")} }"))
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
      case machine.Extern(functionName, parameters, _, returnType, async, body@StringExternBody(featureFlag, contents)) if featureFlag.matches("c") =>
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
      case machine.Extern(functionName, parameters, _, returnType, async, body) =>
        val transformedParameters = parameters.map { case machine.Variable(name, tpe) => Parameter(transform(tpe), name) }
        if (async) {
          // The body runs in C, on the native stack, and receives the current stack, its stack pointer
          // saved in it. It returns whether it gives a value to the stack now: if not, it has handed the
          // stack on, to be resumed later (with `resume_Int` and the like), and Effekt code leaves to
          // the C code that entered it (see `effekt_exit` in rts.ll).
          val result = transform(returnType)
          val bodyName = s"${functionName}_body"
          val bodyType = StructureType(List(IntegerType1(), result), packed = false)
          emit(VerbatimFunction(Ccc(), bodyType, bodyName, Parameter(stackType, "stack") :: transformedParameters, transform(body)))
          // not inlined, so that it has a return address of its own to resume at, and without the target's
          // attributes (see `show(definitions)` in PrettyPrinter)
          defineLabel(functionName, registerParameters(0, parameters), noinline = true, targetAttributes = false) {
            // the stack resumes at the wrapper's return address, so that it returns to the wrapper's caller
            val returnAddress = LocalReference(PointerType(), freshName("returnAddress"))
            emit(Call(returnAddress.name, Ccc(), PointerType(), addressOfReturnAddress, Nil))
            val stack = LocalReference(stackType, freshName("stack"))
            emit(Call(stack.name, Ccc(), stackType, handOverStack, List(returnAddress)))
            val result = LocalReference(bodyType, freshName("result"))
            emit(Call(result.name, Ccc(), bodyType, ConstantGlobal(bodyName), stack :: parameters.map(transform)))
            val now = LocalReference(IntegerType1(), freshName("now"))
            emit(ExtractValue(now.name, result, 0))
            val returnLabel = block {
              val value = machine.Variable(freshName("value"), returnType)
              emit(ExtractValue(value.name, result, 1))
              Ret(returnValues(List(value)))
            }
            val leaveLabel = block { tailCall(effektExit, Nil) }
            CondBr(now, returnLabel, leaveLabel)
          }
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
        val isForOther = Architecture.values.exists { other => other != architecture && ff.matches(other.featureFlag) }
        // the runtime uses the names of the intrinsics for AArch64
        if (!isForOther) {
          emit(Verbatim("; declaration include" ++ content.replace(Architecture.AArch64.intrinsics, architecture.intrinsics)))
        }
    }

  // Who extends an integer narrower than a word depends on the target,
  // so we extend every integer we pass to C as per its sign.
  def extension(tpe: machine.CType): Option[ParameterAttribute] = tpe match {
    case machine.CType.Integer(_, signed) => Some(if (signed) SignExt() else ZeroExt())
    case machine.CType.Ptr | machine.CType.Obj | machine.CType.Double | machine.CType.Float | machine.CType.Void => None
  }

  def transform(body: machine.ExternBody[machine.ExternSplice])(using ErrorReporter): String = body match {
    case machine.ExternBody.StringExternBody(_, contents) =>
      "; declaration extern\n    " ++ transform(contents)
    case machine.ExternBody.Unsupported(missing) =>
      missing.report(llvmFeatureFlags)
      """call void @hole()
        |unreachable
        |""".stripMargin
    }

  def transform(template: Template[machine.ExternSplice]): String = "; variable\n    " ++ template.fill {
    case machine.ExternSplice.Value(machine.Variable(name, tpe)) => PrettyPrinter.localName(name)
    case machine.ExternSplice.TypeArg(tpe) => PrettyPrinter.show(transform(tpe))
  }

  def transform(definition: machine.Definition)(using ModuleContext): Unit = definition match {
   case machine.Definition(machine.Label(name, environment), body) =>
        defineLabel(name, registerParameters(0, environment)) {
          emit(Comment(s"definition $name, environment length ${environment.length}"))
          transform(body)
        }
  }

  def transform(statement: machine.Statement)(using ModuleContext, FunctionContext, BlockContext): Terminator =
    statement match {

     case machine.Jump(label, arguments) =>
        emit(Comment(s"jump ${label.name}"))
        tailCall(transform(label), registerArguments(0, arguments))

      case machine.Construct(variable, tag, values, rest) =>
        emit(Comment(s"construct ${variable.name}, tag ${tag}, ${values.length} values"))
        val fields = produceObject("fields", values)
        val temporaryName = freshName(variable.name + "_temporary")
        emit(InsertValue(temporaryName, ConstantAggregateZero(positiveType), ConstantInt(tag), 0))
        emit(InsertValue(variable.name, LocalReference(positiveType, temporaryName), fields, 1))

        transform(rest)

      // No clauses and no default: the scrutinee's type is uninhabited ~> unreachable
      case machine.Switch(value, Nil, None) =>
        Unreachable()

      case machine.Switch(value, clauses, default) =>
        emit(Comment(s"switch ${value.name}, ${clauses.length} clauses"))

        // a `Bool` is its own tag (in range by its type) and has no fields
        val (tag, fields) = value.tpe match {
          case machine.Type.Bool() => (transform(value), None)
          case _ =>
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
            (LocalReference(IntegerType64(), tagName), Some(LocalReference(objectType, objectName)))
        }

        def labelClause(clause: machine.Clause, isDefault: Boolean): String = {
          implicit val BC = BlockContext()

          // the fields stay owned by the scrutinee (see `machine.Consume`)
          fields match {
            case Some(fields) =>
              loadObject(fields, clause.parameters)
              FC.objects = FC.objects.updated(value.name, fields)
            case None => assert(clause.parameters.isEmpty, "A `Bool` has no fields")
          }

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

        // a `Bool` branches with `br`, as LLVM does on an `i1`
        value.tpe match {
          case machine.Type.Bool() =>
            def destination(b: Int) = labels.collectFirst { case (`b`, label) => label }.getOrElse(defaultLabel)
            CondBr(tag, destination(machine.builtins.True), destination(machine.builtins.False))
          case _ => Switch(tag, defaultLabel, labels)
        }

      case machine.New(variable, clauses, rest) =>
        val closureEnvironment = freeVariables(clauses).toList;
        emit(Comment(s"new ${variable.name}, ${clauses.length} clauses, ${closureEnvironment.size} free variables"))

        val clauseNames = clauses.map { clause =>
          val clauseName = freshName(variable.name + "_clause");
          defineLabel(clauseName, Parameter(objectType, "closure") +: registerParameters(1, clause.parameters)) {
            emit(Comment(s"new ${clauseName}, ${clause.parameters.length} parameters"))
            consumeObject(LocalReference(objectType, "closure"), closureEnvironment, freeVariables(clause));
            transform(clause.body);
          }
          ConstantGlobal(clauseName)
        }

        val vtableName = freshName("vtable")
        emit(GlobalConstant(vtableName, ConstantArray(methodType, clauseNames)))

        val vtable = produceObject("closure", closureEnvironment);
        val temporaryName = freshName("vtable_temporary");
        emit(InsertValue(temporaryName, ConstantAggregateZero(negativeType), ConstantGlobal(vtableName), 0));
        emit(InsertValue(variable.name, LocalReference(negativeType, temporaryName), vtable, 1));

        transform(rest)

      case machine.Invoke(value, tag, values) =>
        emit(Comment(s"invoke ${value.name}, tag ${tag}, ${values.length} values"))
        val (function, closure) = method(value, tag)
        tailCall(function, closure :: registerArguments(1, values))

      case machine.Var(ref @ machine.Variable(name, machine.Type.Reference(tpe)), init, returnTypes, rest) =>
        emit(Comment(s"var $name"))
        // the variable lives in a slot of this function's frame, on Effekt's stack, while `rest` runs
        val slot = LocalReference(PointerType(), freshName(name + "_slot"))
        FC.allocas = FC.allocas :+ Alloca(slot.name, transform(init.tpe))
        emit(Store(slot, transform(init), 1, StackPointer))
        emit(Call(name, Ccc(), referenceType, newReference, List(slot)))

        val returned = callNatively(rest, Nil, List((slot, init.tpe)))

        // Knowing what `rest` returns, the frame keeps only those words live while it erases the variable.
        // A variable in a region does not know it, so it keeps every word of `%Return` and `@effekt_arguments`;
        // so do values that do not fit into `%Return`.
        val passed = returnTypes.map { types => types.map { t => machine.Variable(freshName("passed"), t) } }
          .filter(returnedInRegisters)
        passed.foreach { values => unpackReturned(values, returned) }

        val pointer = LocalReference(PointerType(), freshName(name + "_pointer"))
        emit(Call(pointer.name, Ccc(), PointerType(), getVarPointer, List(transform(ref))))
        val last = machine.Variable(freshName(init.name), init.tpe)
        emit(Load(last.name, transform(last.tpe), pointer, 1, StackPointer))
        eraseValue(last)
        Ret(passed.fold(returned)(returnValues))

      case machine.Var(_, _, _, _) => ???

      case machine.LoadVar(name, ref, rest) =>
        emit(Comment(s"loadvar ${name.name}, reference ${ref.name}"))

        val ptr = freshName(name.name + "_pointer");
        val ptrRef = LocalReference(PointerType(), ptr)
        emit(Call(ptr, Ccc(), PointerType(), getVarPointer, List(transform(ref))))

        // TODO why do we need this?
        val oldVal = machine.Variable(freshName(ref.name + "_old"), name.tpe)
        emit(Load(oldVal.name, transform(oldVal.tpe), ptrRef, 1, StackPointer))
        shareValue(oldVal)

        emit(Load(name.name, transform(name.tpe), ptrRef, 1, StackPointer))
        transform(rest)

      case machine.StoreVar(ref, value, rest) =>
        emit(Comment(s"storevar ${ref.name}, value ${value.name}"))

        val ptr = freshName(ref.name + "pointer");
        val ptrRef = LocalReference(PointerType(), ptr)
        emit(Call(ptr, Ccc(), PointerType(), getVarPointer, List(transform(ref))))

        val oldVal = machine.Variable(freshName(ref.name + "_old"), value.tpe)
        emit(Load(oldVal.name, transform(oldVal.tpe), ptrRef, 1, StackPointer))
        eraseValue(oldVal)

        emit(Store(ptrRef, transform(value), 1, StackPointer))
        transform(rest)

      case machine.PushFrame(frame, rest) =>
        val frameEnvironment = freeVariables(frame).toList
        emit(Comment(s"call, ${frameEnvironment.length} free variables live across it"))
        val returned = callNatively(rest, frameEnvironment, Nil)
        unpackReturned(frame.parameters, returned)
        transform(frame.body)

      case machine.Return(values) =>
        emit(Comment(s"return, ${values.length} values"))
        Ret(returnValues(values))

      // A stack switch is prepared in the runtime, then this function tail calls `effekt_switch`, which goes
      // on with the given function on the given stack; its own frame is then gone. The function receives the
      // previous stack and itself, then the other arguments, in their registers.

      // An abortive reset runs its body on the current stack: effekt_try pushes a frame of its own and jumps
      // to the body, which takes its delimiter from where that frame is. An abort erases the frames above it
      // and returns through it to after the call of effekt_try (see `effekt_try` and `abort` in rts.ll).
      case machine.Reset(prompt, frame, true, rest) =>
        emit(Comment(s"reset abortive ${prompt.name}"))
        val frameEnvironment = freeVariables(frame).toList
        val environment = (freeVariables(rest) - prompt).toList
        val bodyName = freshName("abortiveBody")
        defineLabel(bodyName, unused(1) ++: registerParameters(1, environment)) {
          emit(Comment(s"reset abortive ${prompt.name} / body"))
          val returnAddress = LocalReference(PointerType(), freshName("returnAddress"))
          emit(Call(returnAddress.name, Ccc(), PointerType(), addressOfReturnAddress, Nil))
          emit(Call(prompt.name, Ccc(), promptType, mark, List(returnAddress)))
          transform(rest)
        }
        val descriptor = frameDescriptor(frameEnvironment, Nil)
        val returned = call(effektTry, ConstantGlobal(bodyName) :: registerArguments(1, environment), descriptor)
        unpackReturned(frame.parameters, returned)
        transform(frame.body)

      case machine.Reset(prompt, frame, false, rest) =>
        emit(Comment(s"reset ${prompt.name}"))
        val frameEnvironment = freeVariables(frame).toList
        val passed = (frameEnvironment ++ freeVariables(rest).toList).distinct.filterNot(_ == prompt)

        // the return clause, on the stack below, which frees the stack of the reset
        val clauseName = freshName("resetClause")
        val previous = freshName("previous")
        defineLabel(clauseName, (Parameter(stackType, previous) :: unused(1)) ++: registerParameters(2, frame.parameters ++ frameEnvironment)) {
          emit(Comment(s"reset ${prompt.name} / return clause"))
          emit(Call(freshName("rest"), Ccc(), stackType, finishStack, List(LocalReference(stackType, previous))))
          transform(frame.body)
        }

        // the bottom frame of the stack of the reset: runs `rest`, then switches to the stack below
        val bottomName = freshName("resetBottom")
        defineLabel(bottomName, unused(2) ++: (Parameter(promptType, prompt.name) +: registerParameters(4, passed))) {
          emit(Comment(s"reset ${prompt.name} / bottom frame"))
          val returned = callNatively(rest, frameEnvironment, Nil)
          unpackReturned(frame.parameters, returned)
          val below = LocalReference(stackType, freshName("below"))
          emit(Call(below.name, Ccc(), stackType, stackRest, Nil))
          tailCall(effektSwitch, below :: ConstantGlobal(clauseName) :: registerArguments(2, frame.parameters ++ frameEnvironment))
        }

        val prepared = LocalReference(StructureType(List(stackType, promptType), packed = false), freshName("reset"))
        emit(Call(prepared.name, Ccc(), prepared.tpe, resetPrepare, Nil))
        val fresh = LocalReference(stackType, freshName("fresh"))
        emit(ExtractValue(fresh.name, prepared, 0))
        val freshPrompt = LocalReference(promptType, freshName("prompt"))
        emit(ExtractValue(freshPrompt.name, prepared, 1))
        tailCall(effektSwitch, fresh :: ConstantGlobal(bottomName) :: freshPrompt :: registerArguments(4, passed))

      case machine.Resume(value, rest) =>
        emit(Comment(s"resume ${value.name}"))
        val environment = freeVariables(rest).toList
        val bodyName = freshName("resumed")
        defineLabel(bodyName, unused(2) ++: registerParameters(2, environment)) {
          transform(rest)
        }
        val start = LocalReference(stackType, freshName("start"))
        emit(Call(start.name, Ccc(), stackType, resumePrepare, List(transform(value))))
        tailCall(effektSwitch, start :: ConstantGlobal(bodyName) :: registerArguments(2, environment))

      // A shift that erases its continuation right away aborts if the delimiter is one of an abortive reset
      case machine.Shift(variable, prompt, erased @ machine.Erase(value, rest)) if value == variable && !freeVariables(rest).contains(variable) =>
        emit(Comment(s"shift ${variable.name}, prompt ${prompt.name}, continuation erased"))
        val offset = LocalReference(IntegerType64(), freshName("offset"))
        emit(ExtractValue(offset.name, transform(prompt), 1))
        val isAbortive = LocalReference(IntegerType1(), freshName("abortive"))
        emit(Icmp(isAbortive.name, "ne", IntegerType64(), offset, ConstantInt(0)))
        val abortLabel = block { abortTo(prompt, rest) }
        val shiftLabel = block { shift(variable, prompt, erased) }
        CondBr(isAbortive, abortLabel, shiftLabel)

      case machine.Shift(variable, prompt, rest) =>
        shift(variable, prompt, rest)

      case machine.LiteralInt(machine.Variable(name, _), n, rest) =>
        emit(Comment(s"literalInt $name, n=$n"))
        emit(Add(name, ConstantInt(n), ConstantInt(0)));
        transform(rest)

      case machine.LiteralByte(machine.Variable(name, _), n, rest) =>
        emit(Comment(s"literalByte $name, n=$n"))
        emit(Add(name, ConstantByte(n), ConstantByte(0)));
        transform(rest)

      case machine.LiteralBool(machine.Variable(name, _), b, rest) =>
        emit(Comment(s"literalBool $name, b=$b"))
        emit(Add(name, ConstantBool(b), ConstantBool(false)));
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

        transform(rest)

      case machine.ForeignJump(foreign, values) =>
        emit(Comment(s"foreignJump $foreign, ${values.length} values"))
        tailCall(ConstantGlobal(foreign), registerArguments(0, values))

      case machine.ForeignCall(variable @ machine.Variable(resultName, resultType), foreign, values, rest) =>
        emit(Comment(s"foreignCall $resultName : $resultType, foreign $foreign, ${values.length} values"))
        emit(Call(resultName, Ccc(), transform(resultType), ConstantGlobal(foreign), values.map(transform)));
        transform(rest)

      case machine.Coerce(name, value, rest) =>
        emit(Comment(s"coerce from ${value.tpe} to ${name.tpe}"));
        (value.tpe, name.tpe) match {
          case (machine.Type.Positive(), machine.Type.Negative()) =>
            emit(Call(name.name, Ccc(), transform(name.tpe), ConstantGlobal("coercePosNeg"), List(transform(value))))
          case (machine.Type.Negative(), machine.Type.Positive()) =>
            emit(Call(name.name, Ccc(), transform(name.tpe), ConstantGlobal("coerceNegPos"), List(transform(value))))
          case (machine.Type.Positive(), machine.Type.CTpe(machine.CType.Obj)) =>
            emit(Call(name.name, Ccc(), transform(name.tpe), ConstantGlobal("coercePosObj"), List(transform(value))))
          case (machine.Type.CTpe(machine.CType.Obj), machine.Type.Positive()) =>
            emit(Call(name.name, Ccc(), transform(name.tpe), ConstantGlobal("coerceObjPos"), List(transform(value))))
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
              case (machine.Type.Bool(), machine.Type.Positive()) => "coerceBoolPos"
              case (machine.Type.Positive(), machine.Type.Bool()) => "coercePosBool"
              case (machine.Type.Double(), machine.Type.Positive()) => "coerceDoublePos"
              case (machine.Type.Positive(), machine.Type.Double()) => "coercePosDouble"
              case (machine.Type.CTpe(tpe), machine.Type.Positive()) => coerceCTpePos(tpe)
              case (machine.Type.Positive(), machine.Type.CTpe(tpe)) => coercePosCTpe(tpe)
              case (tpe1, tpe2) => sys.error(s"Should not coerce $tpe1 to $tpe2")
            }
            emit(Call(name.name, Ccc(), transform(name.tpe), ConstantGlobal(coerce), List(transform(value))))
        }
        transform(rest)

      case machine.Share(value, rest) =>
        shareValue(value)
        transform(rest)

      case machine.Erase(value, rest) =>
        eraseValue(value)
        transform(rest)

      case machine.Consume(value, fields, rest) =>
        if (fields.nonEmpty) {
          val `object` = FC.objects.getOrElse(value.name, {
            val extracted = LocalReference(objectType, freshName("fields"))
            emit(ExtractValue(extracted.name, transform(value), 1))
            extracted
          })
          emit(Call("_", Ccc(), VoidType(), getConsumer(fields, freeVariables(rest)), List(`object`)))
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

  /** A shift: switches to the stack below the delimiter's and goes on with `rest`, given the resumption. */
  def shift(variable: machine.Variable, prompt: machine.Variable, rest: machine.Statement)(using ModuleContext, FunctionContext, BlockContext): Terminator = {
    emit(Comment(s"shift ${variable.name}, prompt ${prompt.name}"))
    val environment = (freeVariables(rest) - variable).toList
        val bodyName = freshName("shifted")
        defineLabel(bodyName, unused(2) ++: (Parameter(resumptionType, variable.name) +: registerParameters(3, environment))) {
          transform(rest)
        }
        val prepared = LocalReference(StructureType(List(resumptionType, stackType), packed = false), freshName("shift"))
        emit(Call(prepared.name, Ccc(), prepared.tpe, shiftPrepare, List(transform(prompt))))
        val resumption = LocalReference(resumptionType, freshName("resumption"))
        emit(ExtractValue(resumption.name, prepared, 0))
        val next = LocalReference(stackType, freshName("next"))
        emit(ExtractValue(next.name, prepared, 1))
        tailCall(effektSwitch, next :: ConstantGlobal(bodyName) :: resumption :: registerArguments(3, environment))
  }

  /**
   * An abort to the abortive reset of the delimiter `prompt`, which goes on with `rest` where the body of the
   * reset returns. It tail calls a function that erases the frames above that from where its own return
   * address is, so that the frames of its callers are erased even if this function is inlined, then
   * switches to the stack of the reset (see `abort` in rts.ll).
   */
  def abortTo(prompt: machine.Variable, rest: machine.Statement)(using ModuleContext, FunctionContext, BlockContext): Terminator = {
    emit(Comment(s"abort to ${prompt.name}"))
    val environment = freeVariables(rest).toList
    val passed = prompt :: environment.filterNot(_ == prompt)

    val bodyName = freshName("aborted")
    val left = freshName("left")
    defineLabel(bodyName, (unused(2) ++ List(Parameter(stackType, left)) ++ unused(1)) ++: registerParameters(4, environment)) {
      emit(Call("_", Ccc(), VoidType(), freeLeft, List(LocalReference(stackType, left))))
      transform(rest)
    }

    val abortName = freshName("abort")
    defineLabel(abortName, registerParameters(0, passed), noinline = true) {
      val returnAddress = LocalReference(PointerType(), freshName("returnAddress"))
      emit(Call(returnAddress.name, Ccc(), PointerType(), addressOfReturnAddress, Nil))
      val abortedType = StructureType(List(stackType, PointerType(), stackType), packed = false)
      val aborted = LocalReference(abortedType, freshName("aborted"))
      emit(Call(aborted.name, Ccc(), abortedType, abort, List(returnAddress, transform(prompt))))
      val target = LocalReference(stackType, freshName("target"))
      emit(ExtractValue(target.name, aborted, 0))
      val markPointer = LocalReference(PointerType(), freshName("mark"))
      emit(ExtractValue(markPointer.name, aborted, 1))
      val leftStack = LocalReference(stackType, freshName("left"))
      emit(ExtractValue(leftStack.name, aborted, 2))
      tailCall(effektAbortSwitch, target :: markPointer :: leftStack :: ConstantGlobal(bodyName) :: registerArguments(4, environment))
    }
    tailCall(ConstantGlobal(abortName), registerArguments(0, passed))
  }

  def notYet(what: String): Nothing =
    sys.error(s"LLVM with frames on Effekt's stack: ${what} is not supported yet")

  /**
   * Runs `rest` as a native call and returns what it returns. A jump or an invocation is called
   * directly; any other statement becomes a function of its free variables.
   */
  def callNatively(rest: machine.Statement, frame: machine.Environment, slots: List[(Operand, machine.Type)])(using ModuleContext, FunctionContext, BlockContext): Operand = {
    val descriptor = frameDescriptor(frame, slots)
    rest match {
      case machine.Jump(label, arguments) =>
        call(transform(label), registerArguments(0, arguments), descriptor)
      case machine.Invoke(value, tag, values) =>
        val (function, closure) = method(value, tag)
        call(function, closure :: registerArguments(1, values), descriptor)
      case _ =>
        val environment = freeVariables(rest).toList
        val name = freshName("body")
        defineLabel(name, registerParameters(0, environment)) {
          emit(Comment(s"body of a call, ${environment.length} free variables"))
          transform(rest)
        }
        call(ConstantGlobal(name), registerArguments(0, environment), descriptor)
    }
  }

  /**
   * What the runtime needs to share or erase the values of a frame (when it copies or erases a stack): the
   * operands of a "deopt" bundle, in pairs of a constant and a value or slot. The constant is the kind
   * (1 object, 2 resumption, 3 C object) plus the offset of the value in the slot, shifted left by 2.
   */
  def frameDescriptor(frame: machine.Environment, slots: List[(Operand, machine.Type)])(using ModuleContext, FunctionContext, BlockContext): List[Operand] = {
    def kind(tpe: machine.Type): Option[(Int, Int)] = tpe match {
      case machine.Positive() | machine.Negative() => Some((1, 8))
      case machine.Type.Stack() => Some((2, 0))
      case machine.Type.CTpe(machine.CType.Obj) => Some((3, 0))
      case _ => None
    }
    val values = frame.flatMap { value =>
      kind(value.tpe).toList.flatMap {
        case (1, _) =>
          val obj = LocalReference(PointerType(), freshName(value.name + "_object"))
          emit(ExtractValue(obj.name, transform(value), 1))
          List(ConstantInt(1), obj)
        case (k, _) => List(ConstantInt(k), transform(value))
      }
    }
    val inSlots = slots.flatMap { case (slot, tpe) =>
      kind(tpe).toList.flatMap { case (k, offset) => List(ConstantInt(k + (offset << 2)), slot) }
    }
    values ++ inSlots
  }

  def unused(n: Int)(using ModuleContext): List[Parameter] =
    List.fill(n)(Parameter(PointerType(), freshName("unused")))

  val effektSwitch = ConstantGlobal("effekt_switch")
  val effektExit = ConstantGlobal("effekt_exit")
  val handOverStack = ConstantGlobal("handOverStack")
  val effektAbortSwitch = ConstantGlobal("effekt_abort_switch")
  val effektTry = ConstantGlobal("effekt_try")
  val addressOfReturnAddress = ConstantGlobal("llvm.addressofreturnaddress.p0")
  val mark = ConstantGlobal("mark")
  val abort = ConstantGlobal("abort")
  val freeLeft = ConstantGlobal("freeLeft")
  val resetPrepare = ConstantGlobal("resetPrepare")
  val shiftPrepare = ConstantGlobal("shiftPrepare")
  val resumePrepare = ConstantGlobal("resumePrepare")
  val stackRest = ConstantGlobal("stackRest")
  val finishStack = ConstantGlobal("finishStack")

  /** The function at `tag` in the vtable of `value`, and its closure. */
  def method(value: machine.Variable, tag: Int)(using ModuleContext, FunctionContext, BlockContext): (Operand, Operand) = {
    val vtableName = freshName("vtable");
    val objectName = freshName("closure");
    val pointerName = freshName("functionPointer_pointer");
    val functionName = freshName("functionPointer");
    emit(ExtractValue(vtableName, transform(value), 0));
    emit(ExtractValue(objectName, transform(value), 1));
    emit(GetElementPtr(pointerName, methodType, LocalReference(PointerType(), vtableName), List(tag)))
    emit(Load(functionName, methodType, LocalReference(PointerType(), pointerName), 8, VTable))
    (LocalReference(methodType, functionName), LocalReference(objectType, objectName))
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
    case machine.CType.Integer(1, _) => "coerceBoolPos"
    case machine.CType.Integer(bits, signed) => s"coerce${if (signed) "I" else "U"}${bits}Pos"
    case machine.CType.Double => "coerceDoublePos"
    case machine.CType.Float => "coerceFloatPos"
    case machine.CType.Void => sys.error("Should not coerce from Void to Pos")
  }

  def coercePosCTpe(tpe: machine.CType): String = tpe match {
    case machine.CType.Ptr => "coercePosPtr"
    case machine.CType.Obj => "coercePosObj"
    case machine.CType.Integer(64, _) => "coercePosInt"
    case machine.CType.Integer(1, _) => "coercePosBool"
    case machine.CType.Integer(bits, signed) => s"coercePos${if (signed) "I" else "U"}${bits}"
    case machine.CType.Double => "coercePosDouble"
    case machine.CType.Float => "coercePosFloat"
    case machine.CType.Void => sys.error("Should not coerce from Pos to Void")
  }

  val positiveType = NamedType("Pos");
  // TODO multiple methods (should be pointer to vtable)
  val negativeType = NamedType("Neg");
  val methodType = PointerType();
  val environmentType = NamedType("Environment");
  val objectType = NamedType("Object");
  val headerType = NamedType("Header");
  val CObjectType = NamedType("CObject");
  val stackType = NamedType("Stack");
  // what Effekt functions return (see `%Return` in rts.ll)
  val returnedType = NamedType("Return");
  val resumptionType = NamedType("Resumption");
  val promptType = NamedType("Delimiter");
  val referenceType = NamedType("Reference");

  def transform(tpe: machine.CType): Type = tpe match {
    case machine.CType.Ptr => PointerType()
    case machine.CType.Obj => CObjectType
    case machine.CType.Integer(1, _) => IntegerType1()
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
      case machine.Type.Bool()         => IntegerType1()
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
      case machine.Type.Prompt() => 16
      case machine.Type.Stack() => 8
      case machine.Type.Int() => 8
      case machine.Type.Byte() => 8 // rounded up to full word
      case machine.Type.Bool() => 8 // rounded up to full word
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
   * Defines an Effekt function. Its frame, if it needs one, is on Effekt's stack. It reads the current
   * stack at entry: a side effect, so that LLVM never takes it for a function without side effects
   * (its prologue may grow and move the stack).
   */
  def defineLabel(name: String, parameters: Parameters, noinline: Boolean = false, targetAttributes: Boolean = true)(prog: (FunctionContext, BlockContext) ?=> Terminator): ModuleContext ?=> Unit = {
    implicit val FC = FunctionContext();
    implicit val BC = BlockContext();
    if (parameters.beyond.nonEmpty) {
      emit(Comment(s"${parameters.beyond.length} parameters beyond the registers"))
      loadEnvironmentAt(argumentsArea, parameters.beyond, Arguments)
    }
    parameters.fromWords.foreach { case (machine.Variable(name, tpe), words) =>
      val partial = LocalReference(transform(tpe), freshName("partial"))
      emit(InsertValue(partial.name, ConstantPoison(transform(tpe)), words(0), 0))
      emit(InsertValue(name, partial, words(1), 1))
    }

    val terminator = prog;

    val basicBlocks = FC.basicBlocks; FC.basicBlocks = null;
    val instructions = BC.instructions; BC.instructions = null;

    val entryBlock = BasicBlock("entry", FC.allocas ++ instructions, terminator);
    val function = Function(Private(), Effektcc(), returnedType, name, parameters.inRegisters, entryBlock :: basicBlocks, noinline, targetAttributes);

    emit(function)
  }

  /**
   * What returning these values returns: the words of `%Return` they need, the others poison. Values that
   * do not fit are stored in `@effekt_arguments`, where `unpackReturned` loads them right after the call.
   */
  def returnValues(values: machine.Environment)(using ModuleContext, FunctionContext, BlockContext): Operand = {
    val (inRegisters, beyond) = splitReturned(values)
    if (environmentSize(beyond) > argumentsAreaSize) notYet(s"returns beyond the registers taking more than $argumentsAreaSize bytes")
    if (beyond.nonEmpty) {
      emit(Comment(s"${beyond.length} values returned beyond the registers"))
      storeEnvironmentAt(argumentsArea, beyond, Arguments)
    }
    val words = returnedWords(inRegisters.flatMap(packValue), inRegisters.flatMap { v => parts(v.tpe).get })
    words.foldLeft[Operand](ConstantPoison(returnedType)) { case (aggregate, (slot, word)) =>
      val next = LocalReference(returnedType, freshName("returned"))
      emit(InsertValue(next.name, aggregate, word, slot))
      next
    }
  }

  // The results of a native call are returned in the words of `%Return`, pairs of an `i64` and a `ptr`
  // (in registers, see RetCC_AArch64_Effekt and RetCC_X86_64_Effekt in LLVM). Each value consists of parts that are an `i64` or a
  // `ptr`; when the words of one kind run out, a part takes one of the other kind and is converted.

  /** The number of words in `%Return` (emitted before the runtime). */
  def returnedWordCount(using ModuleContext): Int = architecture.returnedWords

  def parts(tpe: machine.Type): Option[List[Type]] = tpe match {
    case machine.Positive() => Some(List(IntegerType64(), PointerType()))
    case machine.Negative() => Some(List(PointerType(), PointerType()))
    case machine.Type.Reference(_) => Some(List(PointerType(), IntegerType64()))
    case machine.Type.Int() | machine.Type.Byte() | machine.Type.Bool() | machine.Type.Double() => Some(List(IntegerType64()))
    case machine.Type.Prompt() => Some(List(PointerType(), IntegerType64()))
    case machine.Type.Stack() => Some(List(PointerType()))
    case machine.Type.CTpe(machine.CType.Ptr | machine.CType.Obj) => Some(List(PointerType()))
    case machine.Type.CTpe(machine.CType.Integer(_, _) | machine.CType.Double | machine.CType.Float) => Some(List(IntegerType64()))
    case machine.Type.CTpe(machine.CType.Void) => None
  }

  /** The values returned in the words of `%Return`, in order while they fit, and the others. */
  def splitReturned(values: machine.Environment)(using ModuleContext): (machine.Environment, machine.Environment) = {
    var words = 0
    values.partition { value =>
      val fits = words + parts(value.tpe).get.size <= returnedWordCount
      if (fits) words += parts(value.tpe).get.size
      fits
    }
  }

  def returnedInRegisters(values: machine.Environment)(using ModuleContext): Boolean =
    values.map { v => parts(v.tpe) }.foldLeft[Option[Int]](Some(0)) { (n, p) => for { n <- n; p <- p } yield n + p.size }.exists(_ <= returnedWordCount)

  /** The type of a word of `%Return`: `i64` at even indices, `ptr` at odd ones. */
  def wordType(slot: Int): Type = if (slot % 2 == 0) IntegerType64() else PointerType()

  /** Where each part goes: an index into `%Return`, the next free word of its kind, or else of the other kind. */
  def slots(kinds: List[Type])(using ModuleContext): List[Int] = {
    var integers = (0 until returnedWordCount by 2).toList
    var pointers = (1 until returnedWordCount by 2).toList
    kinds.map { kind =>
      val (mine, other) = if (kind == PointerType()) (pointers, integers) else (integers, pointers)
      val slot = mine.headOption.getOrElse(other.head)
      integers = integers.filterNot(_ == slot); pointers = pointers.filterNot(_ == slot)
      slot
    }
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
      case machine.Type.Byte() | machine.Type.Bool() => List(cast("zext", transform(value), IntegerType64()))
      case machine.Type.Double() | machine.Type.CTpe(machine.CType.Double) => List(bitcast(transform(value), IntegerType64()))
      case machine.Type.CTpe(machine.CType.Float) => List(cast("zext", bitcast(transform(value), IntegerType32()), IntegerType64()))
      case machine.Type.CTpe(machine.CType.Integer(bits, _)) if bits < 64 => List(cast("zext", transform(value), IntegerType64()))
      case _ => List(transform(value))
    }
  }

  /** The words of `%Return` holding these parts, with their indices. */
  def returnedWords(parts: List[Operand], kinds: List[Type])(using ModuleContext, FunctionContext, BlockContext): List[(Int, Operand)] =
    parts.zip(kinds).zip(slots(kinds)).map { case ((part, kind), slot) =>
      (kind, wordType(slot)) match {
        case (PointerType(), IntegerType64()) => val r = LocalReference(IntegerType64(), freshName("word")); emit(Cast(r.name, "ptrtoint", part, IntegerType64())); (slot, r)
        case (IntegerType64(), PointerType()) => val r = LocalReference(PointerType(), freshName("word")); emit(Cast(r.name, "inttoptr", part, PointerType())); (slot, r)
        case _ => (slot, part)
      }
    }

  /** Binds the parameters to what a native call returned. */
  def unpackReturned(values: machine.Environment, returned: Operand)(using ModuleContext, FunctionContext, BlockContext): Unit = {
    val (parameters, beyond) = splitReturned(values)
    if (beyond.nonEmpty) {
      emit(Comment(s"${beyond.length} values returned beyond the registers"))
      loadEnvironmentAt(argumentsArea, beyond, Arguments)
    }
    val kinds = parameters.flatMap { p => parts(p.tpe).get }
    val words = slots(kinds).zip(kinds).map { (slot, kind) =>
      val word = LocalReference(wordType(slot), freshName("word"))
      emit(ExtractValue(word.name, returned, slot))
      (wordType(slot), kind) match {
        case (IntegerType64(), PointerType()) => val r = LocalReference(PointerType(), freshName("part")); emit(Cast(r.name, "inttoptr", word, PointerType())); r
        case (PointerType(), IntegerType64()) => val r = LocalReference(IntegerType64(), freshName("part")); emit(Cast(r.name, "ptrtoint", word, IntegerType64())); r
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
        case machine.Type.Bool() => emit(Cast(name, "trunc", mine.head, IntegerType1()))
        case machine.Type.Double() | machine.Type.CTpe(machine.CType.Double) => emit(BitCast(name, mine.head, DoubleType()))
        case machine.Type.CTpe(machine.CType.Float) =>
          val bits = LocalReference(IntegerType32(), freshName("part")); emit(Cast(bits.name, "trunc", mine.head, IntegerType32())); emit(BitCast(name, bits, FloatType()))
        case machine.Type.CTpe(machine.CType.Integer(bits, _)) if bits < 64 => emit(Cast(name, "trunc", mine.head, transform(tpe)))
        case machine.Type.Int() | machine.Type.CTpe(machine.CType.Integer(_, _)) => emit(Add(name, mine.head, ConstantInt(0)))
        case _ => emit(BitCast(name, mine.head, transform(tpe)))
      }
    }
  }

  /** A basic block of the current function, ending in what `prog` returns; returns its label. */
  def block(prog: BlockContext ?=> Terminator)(using ModuleContext, FunctionContext): String = {
    implicit val BC = BlockContext()
    val terminator = prog
    val instructions = BC.instructions
    BC.instructions = null
    val label = freshName("label")
    emit(BasicBlock(label, instructions, terminator))
    label
  }

  /** Calls an Effekt function as a guaranteed tail call, passing on what it returns. */
  def tailCall(name: Operand, arguments: List[Operand])(using ModuleContext, BlockContext): Terminator = {
    val returned = LocalReference(returnedType, freshName("returned"))
    emit(Call(returned.name, Effektcc(), returnedType, name, arguments, musttail = true))
    Ret(returned)
  }

  /** Calls an Effekt function natively; it returns to the next instruction. */
  def call(name: Operand, arguments: List[Operand], frameDescriptor: List[Operand])(using ModuleContext, BlockContext): Operand = {
    val returned = LocalReference(returnedType, freshName("returned"))
    emit(Call(returned.name, Effektcc(), returnedType, name, arguments, deopt = frameDescriptor))
    returned
  }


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
          releaseObject(`object`, environment)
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

  def getEraser(environment: machine.Environment)(using C: ModuleContext): ConstantGlobal = {
    val types = environment.map{ _.tpe };
    val freshEnvironment = environment.map{
      case machine.Variable(name, tpe) => machine.Variable(freshName(name), tpe)
    };

    C.erasers.getOrElseUpdate(types, {
      val eraser = ConstantGlobal(freshName("eraser"));
      defineFunction(eraser.name, List(Parameter(positiveType, "value"))) {
        emit(Comment(s"eraser, ${freshEnvironment.length} free variables"))

        emit(ExtractValue("object", LocalReference(positiveType, "value"), 1))
        val environment = LocalReference(environmentType, freshName("environment"))
        emit(Call(environment.name, Ccc(), environmentType, objectEnvironment, List(LocalReference(objectType, "object"))));
        // TODO avoid unnecessary loads
        loadEnvironmentAt(environment, freshEnvironment, Object);
        releaseObject(LocalReference(objectType, "object"), freshEnvironment)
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
    })
  }

  def produceObject(role: String, environment: machine.Environment)(using ModuleContext, FunctionContext, BlockContext): Operand = {
    if (environment.isEmpty) {
      ConstantNull(objectType)
    } else {
      val objectReference = LocalReference(objectType, freshName(role));
      val environmentReference = LocalReference(environmentType, freshName("environment"));
      val eraser = getEraser(environment)

      emit(Call(objectReference.name, Ccc(), objectType, newSlotObject, List(eraser, ConstantInt(slotClass(environment)))))
      emit(Call(environmentReference.name, Ccc(), environmentType, objectEnvironment, List(objectReference)));
      storeEnvironment(environmentReference, environment, Object);
      objectReference
    }
  }

  def loadObject(`object`: Operand, environment: machine.Environment)(using ModuleContext, FunctionContext, BlockContext): Unit =
    if (environment.nonEmpty) {
      val environmentReference = LocalReference(environmentType, freshName("environment"));
      emit(Call(environmentReference.name, Ccc(), environmentType, objectEnvironment, List(`object`)));
      loadEnvironment(environmentReference, environment, Object);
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
   * `effektcc` passes integer words and floating-point values in registers (how many depends on the
   * architecture, see [[Architecture]]) and nothing on the native
   * stack. Arguments are passed in registers, in order, while they fit after the `taken` integer registers
   * (the closure); the others are passed in `@effekt_arguments`, stored by the caller right before the call
   * and loaded by the callee on entry.
   *
   * For an architecture where LLVM does this itself, all are passed directly. This is better: LLVM then
   * propagates constants into the callee, and removes arguments that it does not need.
   */
  def splitArguments(taken: Int, arguments: machine.Environment)(using ModuleContext): (machine.Environment, machine.Environment) =
    architecture.registerArguments match {
      case Some((integers, floats)) => splitArguments(taken, arguments, integers, floats)
      case None => (arguments, Nil)
    }

  private def splitArguments(taken: Int, arguments: machine.Environment, maxIntegers: Int, maxFloats: Int): (machine.Environment, machine.Environment) = {
    def words(tpe: machine.Type): (Int, Int) = tpe match {
      case machine.Type.Double() | machine.Type.CTpe(machine.CType.Double | machine.CType.Float) => (0, 1)
      case _ => (parts(tpe).map(_.size).getOrElse(0), 0)
    }
    var integers = taken
    var floats = 0
    arguments.partition { argument =>
      val (i, f) = words(argument.tpe)
      val fits = integers + i <= maxIntegers && floats + f <= maxFloats
      if (fits) { integers += i; floats += f }
      fits
    }
  }

  val argumentsArea = ConstantGlobal("effekt_arguments")
  val argumentsAreaSize = 64 * 8

  /** The arguments in registers; stores the others in `@effekt_arguments`. */
  def registerArguments(taken: Int, arguments: machine.Environment)(using ModuleContext, FunctionContext, BlockContext): List[Operand] = {
    val (inRegisters, beyond) = splitArguments(taken, arguments)
    if (environmentSize(beyond) > argumentsAreaSize) notYet(s"arguments beyond the registers taking more than $argumentsAreaSize bytes")
    if (beyond.nonEmpty) {
      emit(Comment(s"${beyond.length} arguments beyond the registers"))
      storeEnvironmentAt(argumentsArea, beyond, Arguments)
    }
    inRegisters.flatMap { value => if (passesWords(value)) packValue(value) else List(transform(value)) }
  }

  /**
   * A label's parameters: those in registers, those that `defineLabel` puts together from two of them, and those
   * it loads from `@effekt_arguments`.
   */
  case class Parameters(inRegisters: List[Parameter], fromWords: List[(machine.Variable, List[Operand])], beyond: machine.Environment) {
    def +:(parameter: Parameter): Parameters = copy(inRegisters = parameter :: inRegisters)
    def ++:(parameters: List[Parameter]): Parameters = copy(inRegisters = parameters ++ inRegisters)
  }

  /**
   * Whether the two words of a value are arguments of their own, if LLVM passes all arguments: then it can also
   * propagate and remove only one of them, such as the size of an array or a vtable. The registers are the same.
   */
  def passesWords(value: machine.Variable)(using ModuleContext): Boolean =
    architecture.registerArguments.isEmpty && (value.tpe match {
      case machine.Positive() | machine.Negative() => true
      case _ => false
    })

  def registerParameters(taken: Int, parameters: machine.Environment)(using ModuleContext): Parameters = {
    val (inRegisters, beyond) = splitArguments(taken, parameters)
    val words = inRegisters.filter(passesWords).map { value =>
      value -> parts(value.tpe).get.zipWithIndex.map { (tpe, i) => LocalReference(tpe, s"${value.name}_word${i}") }
    }
    val wordsOf = words.toMap
    Parameters(inRegisters.flatMap {
      case value @ machine.Variable(name, tpe) => wordsOf.get(value) match {
        case Some(words) => words.map { case LocalReference(tpe, name) => Parameter(tpe, name) }
        case None => List(Parameter(transform(tpe), name))
      }
    }, words, beyond)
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


  val newSlotObject = ConstantGlobal("newSlotObject");
  val objectEnvironment = ConstantGlobal("objectEnvironment");

  val sharePositive = ConstantGlobal("sharePositive");
  val shareNegative = ConstantGlobal("shareNegative");
  val shareCObject = ConstantGlobal("effekt_share");
  val shareResumption = ConstantGlobal("shareResumption");

  val eraseCObject = ConstantGlobal("effekt_erase");
  val erasePositive = ConstantGlobal("erasePositive");
  val eraseNegative = ConstantGlobal("eraseNegative");
  val eraseResumption = ConstantGlobal("eraseResumption");

  val releaseSlot = ConstantGlobal("releaseSlot")

  /**
   * The class of the slot that an object with these fields lives in (see acquireSlotIn in rts.ll): the smallest
   * of 48, 64, 128, 512, 2K, ... bytes that holds the 16-byte header and the fields. The class is log_2 of the
   * slot's size, but 3 for 48 bytes.
   */
  def slotClass(environment: machine.Environment): Int = {
    val size = 16 + environmentSize(environment)
    if (size <= 48) 3 else if (size <= 64) 6 else if (size <= 128) 7 else (64 - java.lang.Long.numberOfLeadingZeros(size - 1) | 1) max 9
  }

  /** Gives back the slot of an object with these fields, whose fields were erased or moved out */
  def releaseObject(`object`: Operand, environment: machine.Environment)(using BlockContext): Unit =
    emit(Call("_", Ccc(), VoidType(), releaseSlot, List(`object`, ConstantInt(slotClass(environment)))))

  val hole = ConstantGlobal("hole");
  val unmatchedTag = ConstantGlobal("unmatched_tag");
  val assume = ConstantGlobal("llvm.assume");

  val newReference = ConstantGlobal("newReference")
  val getVarPointer = ConstantGlobal("getVarPointer")

  val runTopLevel = ConstantGlobal("runTopLevel");
  /**
   * Extra info in context
   */
  class ModuleContext(val debug: Boolean, val architecture: Architecture) {
    var counter = 0;
    var definitions: List[Definition] = List();
    val consumers = mutable.HashMap[(List[machine.Type], List[Boolean]), ConstantGlobal]();
    val erasers = mutable.HashMap[List[machine.Type], ConstantGlobal]();
  }

  def architecture(using C: ModuleContext): Architecture = C.architecture

  def emit(definition: Definition)(using C: ModuleContext) =
    C.definitions = C.definitions :+ definition

  def freshName(name: String)(using C: ModuleContext): String = {
    C.counter = C.counter + 1;
    name + "_" + C.counter
  }

  class FunctionContext() {
    var basicBlocks: List[BasicBlock] = List();
    // slots in the frame, allocated in the entry block
    var allocas: List[Instruction] = List();
    // the objects of the scrutinees of the switches around the current statement
    var objects: Map[String, Operand] = Map.empty;
  }

  def emit(basicBlock: BasicBlock)(using C: FunctionContext) =
    C.basicBlocks = C.basicBlocks :+ basicBlock

  class BlockContext() {
    var instructions: List[Instruction] = List();
  }

  def emit(instruction: Instruction)(using C: BlockContext) =
    C.instructions = C.instructions :+ instruction
}
