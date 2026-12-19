package effekt
package generator
package llvm

import effekt.context.Context

object PrettyPrinter {

  type LLVMString = String

  /**
   * A module. The functions it defines have the target attributes of the configuration, in the
   * attribute group `#0`, so that C functions compiled for the same target can be inlined into them.
   *
   * Async externs (verbatim `tailcc` functions) have none and are not inlined, so no C function is
   * inlined into them, nor into a function that inlines them: they end in a call to C, and on AArch64,
   * LLVM turns the calls of C code inlined there into tail calls, which `tailcc` functions must not
   * make to C (see `notail` in their bodies, #1445).
   */
  def show(definitions: List[Definition])(using C: Context): LLVMString = {
    val target = C.config.llvmTargetAttributes()
    val group = if (target.isEmpty) Nil
      else List(s"attributes #0 = { ${ target.map((k, v) => s"\"$k\"=\"$v\"").mkString(" ") } }")
    (definitions.map(show) ++ group).mkString("\n\n")
  }

  /** The attributes of a verbatim function: an async extern (`tailcc`) is not inlined and has no target. */
  def verbatimAttributes(callingConvention: CallingConvention)(using Context): LLVMString = callingConvention match {
    case Tailcc() => attributes(callingConvention) + " noinline"
    case Ccc() => definitionAttributes(callingConvention)
  }

  /** The attributes of a function that the module defines, after its parameters. */
  def definitionAttributes(callingConvention: CallingConvention)(using C: Context): LLVMString =
    attributes(callingConvention) + (if (C.config.llvmTargetAttributes().isEmpty) "" else " #0")

  def show(definition: Definition)(using C: Context): LLVMString = definition match {
    case Function(linkage, callingConvention, returnType, name, parameters, Nil, None) =>
      s"declare ${show(linkage)} ${show(callingConvention)} ${show(returnType)} ${globalName(name)}(${commaSeparated(parameters.map(show))})${attributes(callingConvention)}"
    case Function(linkage, callingConvention, returnType, name, parameters, basicBlocks, prefix) =>
      s"""
define ${show(linkage)} ${show(callingConvention)} ${show(returnType)} ${globalName(name)}(${commaSeparated(parameters.map(show))})${definitionAttributes(callingConvention)}${prefix.map(p => s" prefix ${show(p)}").getOrElse("")} {
    ${indentedLines(basicBlocks.map(show).mkString)}
}
"""
    case VerbatimFunction(callingConvention, returnType, name, parameters, body) =>
      s"""
define ${show(callingConvention)} ${show(returnType)} ${globalName(name)}(${commaSeparated(parameters.map(show))})${verbatimAttributes(callingConvention)} {
    $body
}
"""
    case Verbatim(content) => content

    case GlobalConstant(name, initializer) =>
      s"@$name = private constant ${show(initializer)}"

    case GlobalVariable(name, initializer, alignment) =>
      s"@$name = private global ${show(initializer)}, align $alignment"
  }

  def show(linkage: Linkage): LLVMString = linkage match {
    case External() => "external"
    case Private() => "private"
  }

  def attributes(callingConvention: CallingConvention): LLVMString = callingConvention match {
    case Ccc() => ""
    case Tailcc() => ""
  }

  def show(callingConvention: CallingConvention): LLVMString = callingConvention match {
    case Ccc() => "ccc"
    case Tailcc() => "effektcc"
  }

  def show(basicBlock: BasicBlock)(using Context): LLVMString = basicBlock match {
    case BasicBlock(name, instructions, terminator) =>
      s"""
${name}:
${indentedLines(instructions.map(show).mkString("\n"))}
    ${show(terminator)}
"""
  }

  def show(instruction: Instruction)(using C: Context): LLVMString = instruction match {

    case Call(result, callingConvention, resultType, function, arguments, musttail, deopt) =>
      val (_, callee) = showOperand(function)
      val bundles = deopt.map { operands => s" [ \"deopt\"(${commaSeparated(operands.map(show))}) ]" }.getOrElse("")
      val call = s"${if musttail then "musttail " else ""}call ${show(callingConvention)} ${show(resultType)} $callee(${commaSeparated(arguments.map(show))})${attributes(callingConvention)}$bundles"
      resultType match {
        case VoidType() => call
        case _ => s"${localName(result)} = $call"
      }

    case Alloca(result, tpe) =>
      s"${localName(result)} = alloca ${show(tpe)}, align 8"

    case Load(result, tpe, LocalReference(PointerType(), name), alignment, alias) =>
      s"${localName(result)} = load ${show(tpe)}, ${show(LocalReference(PointerType(), name))}, align $alignment, !noalias ${alias.noalias}, !alias.scope ${alias.scope}"
    case Load(_, _, operand, _, _) => C.abort(s"WIP: loading anything but local references not yet implemented: $operand")

    // TODO [jfrech, 2022-07-26] Why does `Load` explicitly check for a local reference and `Store` does not?
    case Store(address, value, alignment, alias) =>
      s"store ${show(value)}, ${show(address)}, align $alignment, !noalias ${alias.noalias}, !alias.scope ${alias.scope}"

    case GetElementPtr(result, tpe, ptr @ LocalReference(_, name), i :: is) =>
      s"${localName(result)} = getelementptr ${show(tpe)}, ${show(ptr)}, i64 $i" + is.map(", i32 " + _).mkString
    case GetElementPtr(_, _, operand, _) => C.abort(s"can only form a pointer to a local reference, not: $operand")

    case BitCast(result, operand, tpe) =>
      s"${localName(result)} = bitcast ${show(operand)} to ${show(tpe)}"

    case Cast(result, operation, operand, tpe) =>
      s"${localName(result)} = $operation ${show(operand)} to ${show(tpe)}"

    case Add(result, operand0, ConstantInt(n)) =>
      s"${localName(result)} = add ${show(operand0)}, $n"
    case Add(result, operand0, ConstantByte(n)) =>
      s"${localName(result)} = add ${show(operand0)}, $n"
    case Add(result, LocalReference(t1, n1), LocalReference(t2, n2)) =>
      assert(t1 == t2)
      s"${localName(result)} = add ${show(t1)} ${localName(n1)}, ${localName(n2)}"
    case Add(_, _, operand1) =>
      C.abort(s"WIP: currently only right-constant additions are supported, not: $operand1")

    case FAdd(result, operand0, ConstantDouble(x)) =>
      s"${localName(result)} = fadd ${show(operand0)}, $x"
    case FAdd(_, _, operand1) =>
      C.abort(s"WIP: currently only right-constant floating-point additions are supported, not: $operand1")

    case InsertValue(result, aggregate, element, index) =>
      s"${localName(result)} = insertvalue ${show(aggregate)}, ${show(element)}, $index"

    case ExtractValue(result, aggregate, index) =>
      s"${localName(result)} = extractvalue ${show(aggregate)}, $index"

    case Icmp(result, predicate, tpe, operand0, operand1) =>
      s"${localName(result)} = icmp ${predicate} ${show(tpe)} ${showOperand(operand0)._2}, ${showOperand(operand1)._2}"

    case Comment(msg) if C.config.debug() =>
      val sanitized = msg.map((c: Char) => if (' ' <= c && c != '\\' && c <= '~') c else '?').mkString
      s"\n; $sanitized"

    case Comment(msg) => ""
  }

  def show(terminator: Terminator): LLVMString = terminator match {
    case RetVoid() =>
      s"ret void"
    case Ret(operand) =>
      s"ret ${show(operand)}"
    case Switch(operand, defaultDest, dests) =>
      def destAsFragment(dest: (Int, String)) = s"i64 ${dest._1}, label ${localName(dest._2)}";
      s"switch ${show(operand)}, label ${localName(defaultDest)} [${spaceSeparated(dests.map(destAsFragment))}]"
    case CondBr(condition, trueDest, falseDest) =>
      s"br ${show(condition)}, label ${localName(trueDest)}, label ${localName(falseDest)}"
    case Unreachable() =>
      s"unreachable"
  }

  private def showOperand(operand: Operand): (Type, LLVMString) = operand match {
    case LocalReference(tpe, name)          => (tpe, localName(name))
    case ConstantGlobal(name)               => (PointerType(), globalName(name))
    case ConstantInt(n)                     => (IntegerType64(), s"$n")
    case ConstantByte(n)                    => (IntegerType8(), s"$n")
    case ConstantDouble(n)                  => (DoubleType(), s"$n")
    case ConstantAggregateZero(tpe)         => (tpe, "zeroinitializer")
    case ConstantPoison(tpe)                => (tpe, "poison")
    case ConstantNull(tpe)                  => (tpe, "null")
    case ConstantArray(IntegerType8(), members) =>
      val bytes = members.map { ini => ini match {
        case ConstantInteger8(b) => b
        case _ => ???
      }}
      val escaped = bytes.map(b => "\\" + f"$b%02x").mkString;
      (ArrayType(bytes.length, IntegerType8()), s"c\"$escaped\"")
    case ConstantArray(memberType, members) => (ArrayType(members.length, memberType), s"[${commaSeparated(members.map(show))}]")
    case ConstantStruct(tpe: StructureType, members) => (tpe, s"<{${commaSeparated(members.map(show))}}>")
    case ConstantStruct(tpe, members)       => (tpe, s"{${commaSeparated(members.map(show))}}")
    case ConstantInteger8(b)                => (IntegerType8(), s"$b")
    case ConstantOffset(target, origin)     => (IntegerType64(), s"sub (i64 ptrtoint (ptr ${globalName(target)} to i64), i64 ptrtoint (ptr ${globalName(origin)} to i64))")
  }

  def show(operand: Operand): LLVMString = {
    val (typ, name) = showOperand(operand)
    s"${show(typ)} $name"
  }

  def show(tpe: Type): LLVMString = tpe match {
    case VoidType() => "void"
    case IntegerType1() => "i1"
    case IntegerType8() => "i8"
    case IntegerType16() => "i16"
    case IntegerType32() => "i32"
    case IntegerType64() => "i64"
    case FloatType() => "float"
    case DoubleType() => "double"
    case PointerType() => "ptr"
    case ArrayType(size, of) => s"[$size x ${show(of)}]"
    case StructureType(elementTypes, true) => s"<{${commaSeparated(elementTypes.map(show))}}>"
    case StructureType(elementTypes, false) => s"{${commaSeparated(elementTypes.map(show))}}"
    case FunctionType(returnType, argumentTypes) => s"${show(returnType)} (${commaSeparated(argumentTypes.map(show))})"
    case NamedType(name) => localName(name)
  }

  def show(attribute: ParameterAttribute): LLVMString = attribute match {
    case ZeroExt() => "zeroext"
    case SignExt() => "signext"
  }

  def show(parameter: Parameter): LLVMString = parameter match {
    case Parameter(tpe, name, attributes) => ((show(tpe) :: attributes.map(show)) :+ localName(name)).mkString(" ")
  }

  def sanitize(name: String): String = name.replace("?", "Q").replace("!", "B")

  def localName(name: String): LLVMString = "%" + sanitize(name)
  def globalName(name: String): LLVMString = "@" + sanitize(name)

  // indent all lines with four spaces
  def indentedLines(text: String): String = text.split("\n").map("    " + _).mkString("\n")

  def commaSeparated(args: List[String]): String = args.mkString(", ")

  def spaceSeparated(args: List[String]): String = args.mkString(" ")
}
