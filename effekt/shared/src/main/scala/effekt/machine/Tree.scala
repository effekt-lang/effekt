package effekt
package machine

import effekt.source.FeatureFlag

/**
 * Variables stand for values
 */
case class Variable(name: String, tpe: Type)

/**
 * An environment is an ordered list of type-annotated variable names.
 *
 * Used to represent contexts, free variables, parameters, ...
 */
type Environment = List[Variable]

/**
 * Labels
 *
 *   def l = { s1 }; s2
 *
 * Here l is the label and [[environment]] is the list of free variables of s1.
 * It thus can be understood as the type of the label.
 */
case class Label(name: String, environment: Environment) // TODO delete environment


type Tag = Int


/**
 * A module declaration
 */
case class Program(declarations: List[Declaration], program: List[Definition], entry: Label)

/**
 * Toplevel declarations for FFI
 */
enum Declaration {
  /** `borrowed`: for each parameter, whether the caller keeps its argument alive during the call (see [[ReferenceCounting]]) */
  case Extern(name: String, parameters: Environment, borrowed: List[Boolean], returnType: Type, async: Boolean, body: ExternBody[ExternSplice])
  case ExternType(name: String, tparams: List[String], body: ExternBody[Nothing])
  case ExternInterface(name: String, tparams: List[String], body: ExternBody[Nothing])
  case Include(featureFlag: FeatureFlag, contents: String)
}
export Declaration.*

enum ExternSplice {
  case Value(variable: Variable)
  case TypeArg(tpe: Type)
}

sealed trait ExternBody[+S]
object ExternBody {
  case class StringExternBody[+S](featureFlag: FeatureFlag, contents: Template[S]) extends ExternBody[S]
  case class Unsupported(missing: source.MissingExternBody) extends ExternBody[Nothing]
}

/**
 * Clauses are parametrized statements
 *
 * e.g. { (x1...) => s }
 *
 * The parameters (x1, etc.) are binding occurrences.
 *
 *    Gamma ++ Delta |- s
 *    Gamma ++ Delta |- s
 *    -----------------------
 *    Gamma |- { Delta => s }
 *
 * In the typing rule Delta corresponds to [[parameters]].
 */
case class Clause(parameters: Environment, body: Statement)

/**
  * All definitions are on the toplevel
  * e.g. def l = s, ...
  */
case class Definition(label: Label, body: Statement)


/**
 * Statements
 *
 * ----------[[ effekt.machine.Statement ]]----------
 *
 *   ─ [[ Statement ]]
 *     │─ [[ Jump ]]
 *     │─ [[ Substitute ]]
 *     │─ [[ Construct ]]
 *     │─ [[ Switch ]]
 *     │─ [[ New ]]
 *     │─ [[ Invoke ]]
 *     │─ [[ Var ]]
 *     │─ [[ LoadVar ]]
 *     │─ [[ StoreVar ]]
 *     │─ [[ PushFrame ]]
 *     │─ [[ Return ]]
 *     │─ [[ Reset ]]
 *     │─ [[ Resume ]]
 *     │─ [[ Shift ]]
 *     │─ [[ ForeignCall ]]
 *     │─ [[ ForeignJump ]]
 *     │─ [[ LiteralInt ]]
 *     │─ [[ LiteralDouble ]]
 *     │─ [[ LiteralUTF8String ]]
 *     │─ [[ Hole ]]
 *     │─ [[ Share ]]
 *     │─ [[ Erase ]]
 *     │─ [[ Consume ]]
 *
 * --------------------------------------------------
 */
enum Statement {

  /**
   * e.g. jump l (v1, ...)
   */
  case Jump(label: Label, arguments: Environment)

  /**
   * e.g. let x = make C(v1, ...); s
   */
  case Construct(name: Variable, tag: Int, arguments: Environment, rest: Statement)

  /**
   * e.g. switch v { (x1, ...) => s1; ... }
   *
   * The switch inspects `v` without consuming it: the clauses bind its fields, which stay owned by `v`
   * (see [[Consume]]).
   */
  case Switch(scrutinee: Variable, clauses: List[(Int, Clause)], default: Option[Clause])

  /**
   * e.g. let x = new { (x1, ...) => s1; ... }; s
   */
  case New(name: Variable, operations: List[Clause], rest: Statement)

  /**
   * e.g. v.m(v1, ...)
   */
  case Invoke(receiver: Variable, tag: Tag, arguments: Environment)

  /**
   * e.g. var x = 42; s
   *
   * The variable lives in a frame, which passes on what `rest` returns: values of `returnTypes`, if known.
   * A variable in a region does not know them: its frame passes on whatever reaches it.
   */
  case Var(name: Variable, init: Variable, returnTypes: Option[List[Type]], rest: Statement)

  /**
   * e.g. let y = loadVar(x); s
   */
  case LoadVar(name: Variable, ref: Variable, rest: Statement)

  /**
   * e.g. storeVar(x, 42); s
   */
  case StoreVar(ref: Variable, value: Variable, rest: Statement)

  /**
   * e.g. push { (x, ...) => s }; s
   */
  case PushFrame(frame: Clause, rest: Statement)

  /**
   * e.g. return (v1: t1, ...)
   */
  case Return(arguments: Environment)

  /**
   * e.g. let prompt = reset { (x, ...) => s }; s
   *
   * An abortive reset delimits on the current stack: no shift to its prompt uses its continuation.
   */
  case Reset(name: Variable, frame: Clause, abortive: Boolean, rest: Statement)

  /**
   * e.g. resume k; s
   */
  case Resume(stack: Variable, rest: Statement)

  /**
   * e.g. let k = shift prompt; s
   */
  case Shift(name: Variable, prompt: Variable, rest: Statement)

  /**
   * let! x = infix_add(v1, ...); s
   */
  case ForeignCall(name: Variable, builtin: String, arguments: Environment, rest: Statement)

  /**
   * Async foreign call: the foreign code recieves the stack and returns to it later through the top-most frame.
   * 
   * jump! readln(v1, ...)
   */
  case ForeignJump(builtin: String, arguments: Environment)

  /**
   * let x = 42; s
   */
  case LiteralInt(name: Variable, value: Long, rest: Statement)

  /**
   * let x = 0xFA; s
   */
  case LiteralByte(name: Variable, value: Int, rest: Statement)

  /**
   * let x = 42.2; s
   */
  case LiteralDouble(name: Variable, value: Double, rest: Statement)

  /**
   * let x = true; s
   */
  case LiteralBool(name: Variable, value: Boolean, rest: Statement)

  /**
   * let x = "hello"; s
   */
  case LiteralUTF8String(name: Variable, utf8: Array[Byte], rest: Statement)

  /**
    * let x2 : t2 = coerce x1 : t1; s
    */
  case Coerce(name: Variable, value: Variable, rest: Statement)

  /**
   * Statement that is executed when a Hole is encountered.
   */
  case Hole(span: effekt.source.Span)

  /**
   * e.g. share v; s
   *
   * Reference counting is explicit: every owned value of a counted type (see [[ReferenceCounting]]) is
   * consumed exactly once, by a statement that takes it over (such as `jump`, `make` or `return`) or by
   * `erase`. `share` gives one more owned value.
   */
  case Share(value: Variable, rest: Statement)

  /**
   * e.g. erase v; s
   */
  case Erase(value: Variable, rest: Statement)

  /**
   * e.g. consume v (x1, ...); s
   *
   * In a clause of a switch on `v` that binds the fields `x1, ...`: consumes `v`, after which the
   * fields that `s` uses are values of their own (the others are erased). Means the same as sharing
   * the fields that `s` uses and erasing `v`.
   */
  case Consume(value: Variable, fields: Environment, rest: Statement)
}
export Statement.*


enum CType {
  case Ptr
  case Obj
  case Integer(bits: Int, signed: Boolean)
  case Double
  case Float
  case Void
}
export CType.*

/**
 * Types
 */
enum Type {
  case Positive()
  case Negative()
  case Prompt()
  case Stack()
  case Int()
  case Byte()
  case Bool()
  case Double()
  case Reference(tpe: Type)
  case CTpe(tpe: CType)
}
export Type.{ Positive, Negative }

object builtins {

  /**
   * Blocks types are interfaces with a single operation.
   */
  val Apply: Tag = 0

  val Unit: Tag = 0

  val True: Tag = 1
  val False: Tag = 0

  val SingletonRecord: Tag = 0
}
