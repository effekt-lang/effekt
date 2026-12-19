package effekt
package generator
package llvm


/**
 *  see: https://hackage.haskell.org/package/llvm-hs-pure-9.0.0/docs/LLVM-AST.html#t:Definition
 */
enum Definition {
  case Function(linkage: Linkage, callingConvention: CallingConvention, returnType: Type, name: String, parameters: List[Parameter], basicBlocks: List[BasicBlock], prefix: Option[Operand] = None)
  case VerbatimFunction(callingConvention: CallingConvention, returnType: Type, name: String, parameters: List[Parameter], body: String)
  case Verbatim(content: String)
  case GlobalConstant(name: String, initializer: Operand) // initializer should be constant
  case GlobalVariable(name: String, initializer: Operand, alignment: Int) // initializer should be constant
}
export Definition.*

enum Linkage {
  case External()
  case Private()
}
export Linkage.*

enum CallingConvention {
  /** Extern / native FFI functions. **/
  case Ccc()
  /** Effekt functions: entered only by tailcalls, no native caller regains control inbetween, so no callee-saved registers */
  case Tailcc()
}
export CallingConvention.*

case class BasicBlock(name: String, instructions: List[Instruction], terminator: Terminator)

enum AliasInfo {
  case StackBase;
  case StackPointer;
  case Object;
  case Prompt;
  case VTable;
  case Arguments;

  def scope = {
    this match {
      case StackBase => "!11"
      case StackPointer => "!12"
      case Prompt => "!13"
      case Object => "!14"
      case VTable => "!15"
      case Arguments => "!16"
    }
  }
  def noalias = {
    this match {
      case StackBase => "!21"
      case StackPointer => "!22"
      case Prompt => "!23"
      case Object => "!24"
      case VTable => "!25"
      case Arguments => "!26"
    }
  }
}
export AliasInfo.*



/**
 *  see: https://hackage.haskell.org/package/llvm-hs-pure-9.0.0/docs/LLVM-AST-Instruction.html#t:Instruction
 */
enum Instruction {
  // `deopt`: the operands of a "deopt" bundle, which LLVM records in the frame descriptor of the call
  case Call(result: String, callingConvention: CallingConvention, resultType: Type, function: Operand, arguments: List[Operand], musttail: Boolean = false, deopt: Option[List[Operand]] = None)
  case Alloca(result: String, tpe: Type)
  case Load(result: String, tpe: Type, address: Operand, alignment: Int, alias: AliasInfo)
  case Store(address: Operand, value: Operand, alignment: Int, alias: AliasInfo)
  case GetElementPtr(result: String, tpe: Type, address: Operand, indices: List[Int])
  case BitCast(result: String, operand: Operand, typ: Type)
  // a conversion such as `zext`, `trunc`, `ptrtoint` or `inttoptr`
  case Cast(result: String, operation: String, operand: Operand, typ: Type)
  case Add(result: String, operand0: Operand, operand1: Operand)
  case FAdd(result: String, operand0: Operand, operand1: Operand)
  case InsertValue(result: String, aggregate: Operand, element: Operand, index: Int)
  case ExtractValue(result: String, aggregate: Operand, index: Int)
  // predicate is one of LLVM's icmp predicates, for example: "ult", "eq", "ule"
  case Icmp(result: String, predicate: String, tpe: Type, operand0: Operand, operand1: Operand)
  case Comment(msg: String)
}
export Instruction.*

enum Terminator {
  case RetVoid()
  case Ret(operand: Operand)
  case Switch(operand: Operand, defaultDest: String, dests: List[(Int, String)])
  case CondBr(condition: Operand, trueDest: String, falseDest: String)
  case Unreachable()
}
export Terminator.*

case class Parameter(typ: Type, name: String, attributes: List[ParameterAttribute] = Nil)

enum ParameterAttribute {
  case ZeroExt()
  case SignExt()
}
export ParameterAttribute.*

// Operands cannot be an enum since we use the more specific types massively.
// Scala 3 will perform widening way too often.
sealed trait Operand
object Operand {
  case class LocalReference(tpe: Type, name: String) extends Operand
  case class ConstantInt(n: Long) extends Operand
  case class ConstantByte(n: Int) extends Operand
  case class ConstantDouble(x: Double) extends Operand
  case class ConstantAggregateZero(typ: Type) extends Operand
  case class ConstantPoison(typ: Type) extends Operand
  case class ConstantGlobal(name: String) extends Operand
  case class ConstantNull(tpe: Type) extends Operand
  case class ConstantArray(memberType: Type, members: List[Operand]) extends Operand // members should be homogeneous
  case class ConstantStruct(tpe: Type, members: List[Operand]) extends Operand
  case class ConstantInteger8(b: Byte) extends Operand
  case class ConstantOffset(target: String, origin: String) extends Operand // distance from global `origin` to global `target` as an `i64`
}
export Operand.*

enum EraserKind {
  case ObjectEraser
  case StackEraser
  case StackFrameEraser
}
export EraserKind.*

enum SharerKind {
  case StackSharer
  case StackFrameSharer
}
export SharerKind.*

/**
 *  see: https://hackage.haskell.org/package/llvm-hs-pure-9.0.0/docs/LLVM-AST.html#t:Type
 */
enum Type {
  case VoidType()
  case IntegerType1()
  case IntegerType8()
  case IntegerType16()
  case IntegerType32()
  case IntegerType64()
  case FloatType()
  case DoubleType()
  case PointerType()
  case ArrayType(size: Int, of: Type)
  case StructureType(elementTypes: List[Type], packed: Boolean)
  case FunctionType(resultType: Type, argumentTypes: List[Type])
  case NamedType(name: String)
}
export Type.*
