package effekt
package core

import effekt.source.FeatureFlag
import effekt.util.{ DB, Structural, Trampoline, toDB }
import effekt.util.messages.INTERNAL_ERROR
import effekt.util.messages.ErrorReporter
import effekt.util.debug

import scala.annotation.tailrec
import effekt.symbols.QualifiedName

/**
 * Tree structure of programs in our internal core representation.
 *
 * Core uses [[effekt.symbols.Symbol]] as names. The structure of symbols and the contents
 * in the DB should not be used after translation to core.
 *
 * ----------[[ effekt.core.Tree ]]----------
 *
 *   ─ [[ Tree ]]
 *     │─ [[ ModuleDecl ]]
 *     │─ [[ Declaration ]]
 *     │  │─ [[ Data ]]
 *     │  │─ [[ Interface ]]
 *     │
 *     │─ [[ Constructor ]]
 *     │─ [[ Field ]]
 *     │─ [[ Property ]]
 *     │─ [[ Extern ]]
 *     │  │─ [[ Def ]]
 *     │  │─ [[ Include ]]
 *     │
 *     │─ [[ ExternBody ]]
 *     │  │─ [[ StringExternBody ]]
 *     │  │─ [[ Unsupported ]]
 *     │
 *     │─ [[ Block ]]
 *     │  │─ [[ BlockVar ]]
 *     │  │─ [[ BlockLit ]]
 *     │  │─ [[ Unbox ]]
 *     │  │─ [[ New ]]
 *     │
 *     │─ [[ Stmt ]]
 *     │  │─ [[ Def ]]
 *     │  │─ [[ Let ]]
 *     │  │─ [[ Return ]]
 *     │  │─ [[ Val ]]
 *     │  │─ [[ App ]]
 *     │  │─ [[ Invoke ]]
 *     │  │─ [[ If ]]
 *     │  │─ [[ Match ]]
 *     │  │─ [[ Region ]]
 *     │  │─ [[ Alloc ]]
 *     │  │─ [[ Var ]]
 *     │  │─ [[ Get ]]
 *     │  │─ [[ Put ]]
 *     │  │─ [[ Reset ]]
 *     │  │─ [[ Shift ]]
 *     │  │─ [[ Resume ]]
 *     │  │─ [[ Hole ]]
 *     │
 *     │─ [[ Implementation ]]
 *
 * -------------------------------------------
 */
sealed trait Tree

/**
 * In core, all symbols are supposed to be "just" names.
 */
type Id = symbols.Symbol
object Id {
  def apply(n: symbols.Name): Id = new symbols.Symbol {
    val name = n
  }
  def apply(n: String): Id = apply(symbols.Name.local(n))
  def apply(n: Id): Id = apply(n.name)
}

/**
 * A module declaration, the path should be an Effekt include path, not a system dependent file path
 */
case class ModuleDecl(
  path: String,
  includes: List[String],
  declarations: List[Declaration],
  externs: List[Extern],
  definitions: List[Toplevel],
  exports: List[Id]
) extends Tree {
  def show: String = util.show(this)

  /**
   * Since core programs have free variables before aggregation, this check is not performed automatically
   */
  def typecheck(captures: Boolean = false)(using ErrorReporter): Unit =
    Type.typecheck(this, captures)
    checkNames(captures)(this)

  lazy val size: Int = sizes.size(this)
}

/**
 * Toplevel data and interface declarations
 */
enum Declaration extends Tree {
  def id: Id

  case Data(id: Id, tparams: List[Id], constructors: List[Constructor])
  case Interface(id: Id, tparams: List[Id], properties: List[Property])
}
export Declaration.*

case class Constructor(id: Id, tparams: List[Id], fields: List[Field]) extends Tree
case class Field(id: Id, tpe: ValueType) extends Tree
case class Property(id: Id, tpe: BlockType) extends Tree

/**
 * FFI external definitions
 */
enum Extern extends Tree {
  case Data(id: Id, tparams: List[Id], body: ExternBody[Nothing])
  case Interface(id: Id, tparams: List[Id], body: ExternBody[Nothing])
  case Def(id: Id, qualifiedSignature: QualifiedSignature, tparams: List[Id], cparams: List[Id], vparams: List[ValueParam], bparams: List[BlockParam], ret: ValueType, annotatedCapture: Captures, body: ExternBody[ExternSplice])
  case Include(featureFlag: FeatureFlag, contents: String)
}

case class QualifiedSignature(
  name: String,
)

object QualifiedSignature {
  def apply(moduleName: QualifiedName, f: symbols.ExternFunction): QualifiedSignature = {
    import effekt.symbols.ErrorMessageInterpolator
    val tps = if (f.tparams.isEmpty) "" else s"[${f.tparams.map(tp => pp"${tp}").mkString(", ")}]"
    val valueParams = f.vparams.map { p => pp"${p.tpe.get}" }.mkString(", ")
    val vps = if valueParams.isEmpty then "" else s"($valueParams)"
    val bps = f.bparams.map { b => pp"{${b.tpe.get}}" }.mkString("")
    val ps = if (vps.isEmpty && bps.isEmpty) "()" else s"$vps$bps"
    QualifiedSignature(s"${moduleName}::${f.name.name}$tps$ps")
  }
}

enum ExternSplice {
  case Value(expr: Expr)
  case TypeArg(tpe: ValueType)
}

sealed trait ExternBody[+T] extends Tree
object ExternBody {
  case class StringExternBody[+T](featureFlag: FeatureFlag, contents: Template[T]) extends ExternBody[T]
  case class Unsupported(missing: source.MissingExternBody) extends ExternBody[Nothing]
}

enum Toplevel {
  def id: Id

  case Def(id: Id, block: Block)
  case Val(id: Id, binding: core.Stmt)

  lazy val size: Int = sizes.size(this)
}


/**
 * Pure Expressions (no IO effects, or control effects)
 *
 * ----------[[ effekt.core.Expr ]]----------
 *
 *   ─ [[ Expr ]]
 *     │─ [[ ValueVar ]]
 *     │─ [[ Literal ]]
 *     │─ [[ PureApp ]]
 *     │─ [[ Make ]]
 *     │─ [[ Box ]]
 *
 * -------------------------------------------
 */
enum Expr extends Tree {

  case ValueVar(id: Id, annotatedType: ValueType)

  case Literal(value: Any, annotatedType: ValueType)

  /**
   * Pure FFI calls. Invariant, block b is pure.
   */
  case PureApp(b: Block.BlockVar, targs: List[ValueType], vargs: List[Expr])

  /**
   * Constructor calls
   *
   * Note: the structure mirrors interface implementation
   */
  case Make(data: ValueType.Data, tag: Id, targs: List[ValueType], vargs: List[Expr])

  case Box(b: Block, annotatedCapture: Captures)

  // only for debugging
  lazy val typing: Typing[ValueType] = Type.typecheck(this)
  lazy val tpe: ValueType = Type.inferType(this)
  lazy val free: Free = freeVariables.free(this)

  // This is to register custom type renderers in IntelliJ -- yes, it has to be a method!
  def show: String = util.show(this)

  lazy val size: Int = sizes.size(this)
}
export Expr.*

/**
 * Blocks
 *
 * ----------[[ effekt.core.Block ]]----------
 *
 *   ─ [[ Block ]]
 *     │─ [[ BlockVar ]]
 *     │─ [[ BlockLit ]]
 *     │─ [[ Unbox ]]
 *     │─ [[ New ]]
 *
 * -------------------------------------------
 */
enum Block extends Tree {
  case BlockVar(id: Id, annotatedTpe: BlockType, annotatedCapt: Captures)
  case BlockLit(tparams: List[Id], cparams: List[Id], vparams: List[ValueParam], bparams: List[BlockParam], body: Stmt)
  case Unbox(pure: Expr)
  case New(impl: Implementation)

  // only for debugging
  lazy val typing: Typing[BlockType] = Type.typecheck(this)
  lazy val tpe: BlockType = Type.inferType(this)
  lazy val capt: Captures = Type.inferCapt(this)
  lazy val free: Free = freeVariables.free(this)
  lazy val size: Int = sizes.size(this)

  def show: String = util.show(this)
}
export Block.*

case class ValueParam(id: Id, tpe: ValueType)
case class BlockParam(id: Id, tpe: BlockType, capt: Captures)


/**
 * Statements
 *
 * ----------[[ effekt.core.Stmt ]]----------
 *
 *   ─ [[ Stmt ]]
 *     │─ [[ Def ]]
 *     │─ [[ Let ]]
 *     │─ [[ Return ]]
 *     │─ [[ Val ]]
 *     │─ [[ App ]]
 *     │─ [[ Invoke ]]
 *     │─ [[ If ]]
 *     │─ [[ Match ]]
 *     │─ [[ Region ]]
 *     │─ [[ Alloc ]]
 *     │─ [[ Var ]]
 *     │─ [[ Get ]]
 *     │─ [[ Put ]]
 *     │─ [[ Reset ]]
 *     │─ [[ Shift ]]
 *     │─ [[ Resume ]]
 *     │─ [[ Hole ]]
 *
 * -------------------------------------------
 */
enum Stmt extends Tree {

  // Definitions
  case Def(id: Id, block: Block, body: Stmt)
  // The captures [[cparams]] are bound in [[binding]] only. They stand for any captures, each use of [[id]] chooses them.
  // e.g. let x[c] = box {c} { ... }; body
  case Let(id: Id, cparams: List[Id], binding: Expr, body: Stmt)
  case ImpureApp(id: Id, callee: Block.BlockVar, targs: List[ValueType], vargs: List[Expr], bargs: List[Block], body: Stmt)

  // Fine-grain CBV, statements return a (possibly empty) sequence of values
  case Return(exprs: List[Expr])
  case Val(ids: List[Id], binding: Stmt, body: Stmt)
  case App(callee: Block, targs: List[ValueType], vargs: List[Expr], bargs: List[Block])
  case Invoke(callee: Block, method: Id, methodTpe: BlockType, targs: List[ValueType], vargs: List[Expr], bargs: List[Block])

  // Local Control Flow
  case If(cond: Expr, thn: Stmt, els: Stmt)
  case Match(scrutinee: Expr, annotatedTpe: List[ValueType], clauses: List[(Id, BlockLit)], default: Option[Stmt])

  // (Type-monomorphic?) Regions
  case Region(body: BlockLit)
  // e.g. var x in r @ c = e; body
  case Alloc(id: Id, init: Expr, region: Id, annotatedCapt: Captures, body: Stmt)

  // creates a fresh state handler to model local (backtrackable) state.
  // [[capture]] is a binding occurrence.
  // e.g. state(init) { [x]{x: Ref} => ... }
  case Var(ref: Id, init: Expr, capture: Id, body: Stmt)

  // e.g. let x: T = !ref @ r; body
  case Get(id: Id, annotatedTpe: ValueType, ref: Id, annotatedCapt: Captures, body: Stmt)

  // e.g. ref @ r := value; body
  case Put(ref: Id, annotatedCapt: Captures, value: Expr, body: Stmt)

  // binds a fresh prompt as [[id]] in [[body]] and delimits the scope of captured continuations
  //  Reset({ [cap]{p: Prompt[answer] at cap} => stmt: answer}): answer
  case Reset(body: Block.BlockLit)

  // captures the continuation up to the given prompt
  case Shift(prompt: BlockVar, k: BlockParam, body: Stmt)

  // bidirectional resume: runs the given statement in the original context
  //  Resume(k: Resume[result, answer], stmt: result): answer
  case Resume(k: BlockVar, body: Stmt)

  // Others
  case Hole(annotatedTpe: List[ValueType], span: effekt.source.Span)

  lazy val typing: Typing[List[ValueType]] = Type.typecheck(this)
  lazy val tpe: List[ValueType] = Type.inferType(this)
  lazy val capt: Captures = Type.inferCapt(this)
  lazy val free: Free = freeVariables.free(this)
  lazy val size: Int = sizes.size(this)

  def show: String = util.show(this)
}
export Stmt.*


/**
 * An instance of an interface, concretely implementing the operations.
 *
 * Used to represent handlers / capabilities, and objects / modules.
 */
case class Implementation(interface: BlockType.Interface, operations: List[Operation]) extends Tree {
  lazy val typing: Typing[BlockType.Interface] = Type.typecheck(this)
  lazy val tpe: BlockType.Interface = Type.inferType(this)
  lazy val capt: Captures = Type.inferCapt(this)
  lazy val size: Int = sizes.size(this)
  lazy val free: Free = freeVariables.free(this)
}

/**
 * Implementation of a method / effect operation.
 */
case class Operation(name: Id, tparams: List[Id], cparams: List[Id], vparams: List[ValueParam], bparams: List[BlockParam], body: Stmt) extends Tree {
  lazy val typing: Typing[BlockType.Function] = Type.typecheck(this)
  lazy val tpe: BlockType.Function = Type.inferType(this)
  lazy val capt: Captures = Type.inferCapt(this)
  lazy val size: Int = sizes.size(this)
  lazy val free: Free = freeVariables.free(this)
}

/**
 * Bindings are not part of the tree but used in transformations
 *
 * Invariant: all intrusive linked lists (like Val) should appear here as non-intrusive where
 *   the body / rest is implicit.
 */
private[core] enum Binding {
  case Val(ids: List[Id], binding: Stmt)
  case Let(id: Id, cparams: List[Id], binding: Expr)
  case ImpureApp(id: Id, callee: Block.BlockVar, targs: List[ValueType], vargs: List[Expr], bargs: List[Block])
  case Def(id: Id, binding: Block)
  case Alloc(id: Id, init: Expr, region: Id, annotatedCapt: Captures)
  case Var(ref: Id, init: Expr, capture: Id)
  case Get(id: Id, annotatedTpe: ValueType, ref: Id, annotatedCapt: Captures)
  case Put(ref: Id, annotatedCapt: Captures, value: Expr)

  def toStmt(rest: Stmt): Stmt = this match {
    case Binding.Val(ids, binding) => Stmt.Val(ids, binding, rest)
    case Binding.Let(id, cparams, binding) => Stmt.Let(id, cparams, binding, rest)
    case Binding.ImpureApp(id, callee, targs, vargs, bargs) => Stmt.ImpureApp(id, callee, targs, vargs, bargs, rest)
    case Binding.Def(id, binding) => Stmt.Def(id, binding, rest)
    case Binding.Alloc(id, init, region, annotatedCapt) => Stmt.Alloc(id, init, region, annotatedCapt, rest)
    case Binding.Var(ref, init, capture) => Stmt.Var(ref, init, capture, rest)
    case Binding.Get(id, annotatedTpe, ref, annotatedCapt) => Stmt.Get(id, annotatedTpe, ref, annotatedCapt, rest)
    case Binding.Put(ref, annotatedCapt, value) => Stmt.Put(ref, annotatedCapt, value, rest)
  }
}
private[core] object Binding {
  def apply(bindings: List[Binding], body: Stmt): Stmt = bindings match {
    case Nil => body
    case binding :: rest => binding.toStmt(Binding(rest, body))
  }

  def toToplevel(b: Binding): Toplevel = b match {
    case Binding.Val(List(name), binding) => Toplevel.Val(name, binding)
    case Binding.Val(names, binding) => ???
    case Binding.Let(name, cparams, binding) => ??? //Toplevel.Val(name, tpe, Stmt.Return(binding))
    case Binding.ImpureApp(name, callee, targs, vargs, bargs) => ??? //Toplevel.Val(name, tpe, ???)
    case Binding.Def(name, binding) => Toplevel.Def(name, binding)
    case Binding.Alloc(name, init, region, capt) => ???
    case Binding.Var(ref, init, capture) => ???
    case Binding.Get(id, annotatedTpe, ref, annotatedCapt) => ???
    case Binding.Put(ref, annotatedCapt, value) => ???
  }
}

// Binding Monad
// -------------
case class Bind[+A](value: A, bindings: List[Binding]) {
  def run(f: A => Stmt): Stmt = Binding(bindings, f(value))
  def map[B](f: A => B): Bind[B] = Bind(f(value), bindings)
  def flatMap[B](f: A => Bind[B]): Bind[B] =
    val Bind(result, other) = f(value)
    Bind(result, bindings ++ other)
  def apply[B](f: A => Bind[B]): Bind[B] = flatMap(f)

  /** Moves the bindings out of the scope of [[captures]]; every `let` that mentions one of them binds it itself. */
  def outOf(captures: List[Id]): Bind[A] = Bind(value, bindings.map {
    case let: Binding.Let => captures.foldLeft(let) { (let, capture) =>
      val fresh = Id(capture)
      val renamed = substitutions.substituteCaptures(let.binding, DB(capture, Set(fresh)))
      if renamed == let.binding then let else Binding.Let(let.id, let.cparams :+ fresh, renamed)
    }
    case other => other
  })
}
object Bind {
  def pure[A](value: A): Bind[A] = Bind(value, Nil)
  def bind[A](expr: Expr): Bind[ValueVar] =
    val id = Id("tmp")
    Bind(ValueVar(id, expr.tpe), List(Binding.Let(id, Nil, expr)))

  def bind[A](b: Block.BlockVar, targs: List[ValueType], vargs: List[Expr], bargs: List[Block]): Bind[ValueVar] =
    val id = Id("tmp")
    val binding: Binding.ImpureApp = Binding.ImpureApp(id, b, targs, vargs, bargs)
    Bind(ValueVar(id, Type.bindingType(binding)), List(Binding.ImpureApp(id, b, targs, vargs, bargs)))

  def bind[A](block: Block): Bind[BlockVar] =
    val id = Id("tmp")
    Bind(BlockVar(id, block.tpe, block.capt), List(Binding.Def(id, block)))

  def delimit(b: Bind[Stmt]): Stmt = b.run(a => a)

  def traverse[S, T](l: List[S])(f: S => Bind[T]): Bind[List[T]] =
    l match {
      case Nil => pure(Nil)
      case head :: tail => for { x <- f(head); xs <- traverse(tail)(f) } yield x :: xs
    }
}

object Tree {

  // Generic traversal of trees, applying the partial function `f` to every contained
  // element of type Tree.
  def visit(obj: Any)(f: PartialFunction[Tree, Unit]): Unit = obj match {
    case t: Tree if f.isDefinedAt(t) => f(t)
    case s: symbols.Symbol => ()
    case t: Iterable[t] => t.foreach { t => visit(t)(f) }
    case p: Product => p.productIterator.foreach {
      case t => visit(t)(f)
    }
    case leaf => ()
  }

  trait Query[Ctx, Res] extends Structural {

    def empty: Res
    def combine: (r1: Res, r2: Res) => Res

    def all[T](t: IterableOnce[T], f: T => Res): Res =
      t.iterator.foldLeft(empty) { case (xs, t) => combine(f(t), xs) }

    def pure(using Ctx): PartialFunction[Expr, Res] = PartialFunction.empty
    def stmt(using Ctx): PartialFunction[Stmt, Res] = PartialFunction.empty
    def block(using Ctx): PartialFunction[Block, Res] = PartialFunction.empty
    def toplevel(using Ctx): PartialFunction[Toplevel, Res] = PartialFunction.empty
    def implementation(using Ctx): PartialFunction[Implementation, Res] = PartialFunction.empty
    def operation(using Ctx): PartialFunction[Operation, Res] = PartialFunction.empty
    def clause(using Ctx): PartialFunction[(Id, BlockLit), Res] = PartialFunction.empty
    def externBody(using Ctx): PartialFunction[ExternBody[ExternSplice], Res] = PartialFunction.empty

    /**
     * Hook that can be overridden to perform an action at every node in the tree
     */
    def visit[T](t: T)(visitor: Ctx ?=> T => Res)(using Ctx): Res = visitor(t)

    inline def structuralQuery[T](el: T, pf: PartialFunction[T, Res])(using Ctx): Res = visit(el) { t =>
      if pf.isDefinedAt(el) then pf.apply(el) else queryStructurally(t, empty, combine)
    }

    def query(p: Expr)(using Ctx): Res = structuralQuery(p, pure)
    def query(s: Stmt)(using Ctx): Res = structuralQuery(s, stmt)
    def query(b: Block)(using Ctx): Res = structuralQuery(b, block)
    def query(d: Toplevel)(using Ctx): Res = structuralQuery(d, toplevel)
    def query(d: Implementation)(using Ctx): Res = structuralQuery(d, implementation)
    def query(d: Operation)(using Ctx): Res = structuralQuery(d, operation)
    def query(matchClause: (Id, BlockLit))(using Ctx): Res =
      if clause.isDefinedAt(matchClause) then clause.apply(matchClause) else matchClause match {
        case (id, lit) => query(lit)
    }
    def query(b: ExternBody[ExternSplice])(using Ctx): Res = visit(b){
      case ExternBody.StringExternBody(ff, body) => all(body.args.collect { case ExternSplice.Value(e) => e }, query)
      case ExternBody.Unsupported(_) => empty
    }
    def query(m: ModuleDecl)(using Ctx) = structuralQuery(m, PartialFunction.empty)
  }

  trait Rewrite {
    def rewrite(x: Id): Id = x

    def rewrite(p: Expr): Expr = p match {
      case Expr.ValueVar(id, annotatedType) =>
        Expr.ValueVar(rewrite(id), rewrite(annotatedType))
      case Expr.Literal(value, annotatedType) =>
        Expr.Literal(value, rewrite(annotatedType))
      case Expr.PureApp(b, targs, vargs) =>
        Expr.PureApp(rewrite(b), targs map rewrite, vargs map rewrite)
      case Expr.Make(data, tag, targs, vargs) =>
        Expr.Make(rewrite(data), rewrite(tag), targs map rewrite, vargs map rewrite)
      case Expr.Box(b, annotatedCapture) =>
        Expr.Box(rewrite(b), rewrite(annotatedCapture))
    }
    def rewrite(s: Stmt): Stmt = s match {
      case Stmt.Def(id, block, body) =>
        Stmt.Def(rewrite(id), rewrite(block), rewrite(body))
      case Stmt.Let(id, cparams, binding, body) =>
        Stmt.Let(rewrite(id), cparams map rewrite, rewrite(binding), rewrite(body))
      case Stmt.ImpureApp(id, callee, targs, vargs, bargs, body) =>
        Stmt.ImpureApp(rewrite(id), rewrite(callee), targs map rewrite, vargs map rewrite, bargs map rewrite, rewrite(body))
      case Stmt.Return(exprs) =>
        Stmt.Return(exprs map rewrite)
      case Stmt.Val(ids, binding, body) =>
        Stmt.Val(ids map rewrite, rewrite(binding), rewrite(body))
      case Stmt.App(callee, targs, vargs, bargs) =>
        Stmt.App(rewrite(callee), targs map rewrite, vargs map rewrite, bargs map rewrite)
      case Stmt.Invoke(callee, method, methodTpe, targs, vargs, bargs) =>
        Stmt.Invoke(rewrite(callee), rewrite(method), rewrite(methodTpe), targs map rewrite, vargs map rewrite, bargs map rewrite)
      case Stmt.If(cond, thn, els) =>
        Stmt.If(rewrite(cond), rewrite(thn), rewrite(els))
      case Stmt.Match(scrutinee, annotatedTpe, clauses, default) =>
        Stmt.Match(rewrite(scrutinee), annotatedTpe map rewrite, clauses map rewrite, default map rewrite)
      case Stmt.Region(body) =>
        Stmt.Region(rewrite(body))
      case Stmt.Alloc(id, init, region, annotatedCapt, body) =>
        Stmt.Alloc(rewrite(id), rewrite(init), rewrite(region), rewrite(annotatedCapt), rewrite(body))
      case Stmt.Var(ref, init, capture, body) =>
        Stmt.Var(rewrite(ref), rewrite(init), rewrite(capture), rewrite(body))
      case Stmt.Get(id, annotatedTpe, ref, annotatedCapt, body) =>
        Stmt.Get(rewrite(id), rewrite(annotatedTpe), rewrite(ref), rewrite(annotatedCapt), rewrite(body))
      case Stmt.Put(ref, annotatedCapt, value, body) =>
        Stmt.Put(rewrite(ref), rewrite(annotatedCapt), rewrite(value), rewrite(body))
      case Stmt.Reset(body) =>
        Stmt.Reset(rewrite(body))
      case Stmt.Shift(prompt, k, body) =>
        Stmt.Shift(rewrite(prompt), rewrite(k), rewrite(body))
      case Stmt.Resume(k, body) =>
        Stmt.Resume(rewrite(k), rewrite(body))
      case Stmt.Hole(annotatedTpe, span) =>
        Stmt.Hole(annotatedTpe map rewrite, span)
    }
    def rewrite(b: Block): Block = b match {
      case b @ Block.BlockVar(_, _, _) => rewrite(b)
      case b @ Block.BlockLit(_, _, _, _, _) => rewrite(b)
      case Block.Unbox(pure) => Block.Unbox(rewrite(pure))
      case Block.New(impl) => Block.New(rewrite(impl))
    }
    def rewrite(d: Toplevel): Toplevel = d match {
      case Toplevel.Def(id, block) => Toplevel.Def(rewrite(id), rewrite(block))
      case Toplevel.Val(id, binding) => Toplevel.Val(rewrite(id), rewrite(binding))
    }
    def rewrite(e: Implementation): Implementation = e match {
      case Implementation(interface, operations) =>
        Implementation(rewrite(interface), operations map rewrite)
    }
    def rewrite(o: Operation): Operation = o match {
      case Operation(name, tparams, cparams, vparams, bparams, body) =>
        Operation(rewrite(name), tparams map rewrite, cparams map rewrite, vparams map rewrite, bparams map rewrite, rewrite(body))
    }
    def rewrite(p: ValueParam): ValueParam = p match {
      case ValueParam(id, tpe) => ValueParam(rewrite(id), rewrite(tpe))
    }
    def rewrite(p: BlockParam): BlockParam = p match {
      case BlockParam(id, tpe, capt) => BlockParam(rewrite(id), rewrite(tpe), rewrite(capt))
    }
    def rewrite(b: ExternBody[ExternSplice]): ExternBody[ExternSplice] = b match {
      case ExternBody.StringExternBody(ff, Template(strings, args)) =>
        ExternBody.StringExternBody(ff, Template(strings, args.map(rewrite)))
      case e: ExternBody.Unsupported => e
    }
    def rewrite(s: ExternSplice): ExternSplice = s match {
      case ExternSplice.Value(e) => ExternSplice.Value(rewrite(e))
      case ExternSplice.TypeArg(t) => ExternSplice.TypeArg(rewrite(t))
    }
    def rewrite(e: Extern): Extern = e match {
      case e @ (Extern.Data(_,_,_) | Extern.Include(_,_) | Extern.Interface(_,_,_)) => e
      case Extern.Def(id, qualifiedSignature, tps, cps, vps, bps, ret, capts, body) =>
        Extern.Def(rewrite(id), qualifiedSignature, tps map rewrite, cps map rewrite, vps map rewrite, bps map rewrite, rewrite(ret), rewrite(capts), rewrite(body))
    }
    def rewrite(d: Declaration): Declaration = d match {
      case Declaration.Data(id, tparams, constructors) =>
        Declaration.Data(rewrite(id), tparams map rewrite, constructors map rewrite)
      case Declaration.Interface(id, tparams, properties) =>
        Declaration.Interface(rewrite(id), tparams map rewrite, properties map rewrite)
    }
    def rewrite(c: Constructor): Constructor = c match {
      case Constructor(id, tparams, fields) =>
        Constructor(rewrite(id), tparams map rewrite, fields map rewrite)
    }
    def rewrite(f: Field): Field = f match {
      case Field(id, tpe) => Field(rewrite(id), rewrite(tpe))
    }

    def rewrite(b: BlockLit): BlockLit = b match {
      case BlockLit(tparams, cparams, vparams, bparams, body) =>
        BlockLit(tparams map rewrite, cparams map rewrite, vparams map rewrite, bparams map rewrite, rewrite(body))
    }
    def rewrite(b: BlockVar): BlockVar = b match {
      case BlockVar(id, annotatedTpe, annotatedCapt) =>
        BlockVar(rewrite(id), rewrite(annotatedTpe), rewrite(annotatedCapt))
    }

    def rewrite(t: ValueType): ValueType = t match {
      case ValueType.Var(name) => ValueType.Var(rewrite(name))
      case ValueType.Data(name, targs) => ValueType.Data(rewrite(name), targs map rewrite)
      case ValueType.Boxed(tpe, capt) => ValueType.Boxed(rewrite(tpe), rewrite(capt))
    }
    def rewrite(t: ValueType.Data): ValueType.Data = t match {
      case ValueType.Data(name, targs) => ValueType.Data(rewrite(name), targs map rewrite)
    }

    def rewrite(t: BlockType): BlockType = t match {
      case BlockType.Function(tparams, cparams, vparams, bparams, result) =>
        BlockType.Function(tparams map rewrite, cparams map rewrite, vparams map rewrite, bparams map rewrite, result map rewrite)
      case BlockType.Interface(name, targs) =>
        BlockType.Interface(rewrite(name), targs map rewrite)
      case BlockType.Prompt(answer, capt) => BlockType.Prompt(answer map rewrite, rewrite(capt))
      case BlockType.Resume(result, resultCapt, answer, answerCapt) =>
        BlockType.Resume(result map rewrite, rewrite(resultCapt), answer map rewrite, rewrite(answerCapt))
    }
    def rewrite(t: BlockType.Interface): BlockType.Interface = t match {
      case BlockType.Interface(name, targs) => BlockType.Interface(rewrite(name), targs map rewrite)
    }
    def rewrite(capt: Captures): Captures = capt.map(rewrite)
    def rewrite(p: Property): Property = p match {
      case Property(id, tpe) => Property(rewrite(id), rewrite(tpe))
    }

    def rewrite(m: ModuleDecl): ModuleDecl =
      m match {
        case ModuleDecl(path, includes, declarations, externs, definitions, exports) =>
          ModuleDecl(path, includes, declarations map rewrite, externs map rewrite, definitions map rewrite, exports map rewrite)
      }

    def rewrite(matchClause: (Id, BlockLit)): (Id, BlockLit) = matchClause match {
      case (p, b) => (rewrite(p), rewrite(b))
    }
  }

  trait TrampolinedRewrite {

    import Trampoline.done

    final def all[T](xs: List[T], f: T => Trampoline[T]): Trampoline[List[T]] = xs match {
      case Nil => done(Nil)
      case x :: xs => f(x).flatMap(x => all(xs, f).map(x :: _))
    }

    final def opt[T](xs: Option[T], f: T => Trampoline[T]): Trampoline[Option[T]] = xs match {
      case Some(value) => f(value).map(v => Some(v))
      case None => done(None)
    }

    def rewrite(x: Id): Id = x

    def rewrite(e: Expr): Trampoline[Expr] = e match {
      case Expr.ValueVar(id, tpe) => done(Expr.ValueVar(rewrite(id), rewrite(tpe)))
      case Expr.Literal(value, tpe) => done(Expr.Literal(value, rewrite(tpe)))
      case Expr.PureApp(b, targs, vargs) => for {
        b2     <- done(rewrite(b))
        targs2 <- done(targs.map(rewrite))
        vargs2 <- all(vargs, rewrite)
      } yield Expr.PureApp(b2, targs2, vargs2)
      case Expr.Make(data, tag, targs, vargs) => for {
        data2  <- done(rewrite(data))
        tag2   <- done(rewrite(tag))
        targs2 <- done(targs.map(rewrite))
        vargs2 <- all(vargs, rewrite)
      } yield Expr.Make(data2, tag2, targs2, vargs2)
      case Expr.Box(b, capt) => for {
        b2 <- rewrite(b)
        capt2 <- done(rewrite(capt))
      } yield Expr.Box(b2, capt2)
    }

    def rewrite(s: Stmt): Trampoline[Stmt] = s match {
      case Stmt.Def(id, block, body) => for {
        id2    <- done(rewrite(id))
        block2 <- rewrite(block)
        body2  <- rewrite(body)
      } yield Stmt.Def(id2, block2, body2)

      case Stmt.Let(id, cparams, binding, body) => for {
        id2      <- done(rewrite(id))
        cparams2 <- done(cparams map rewrite)
        binding2 <- rewrite(binding)
        body2    <- rewrite(body)
      } yield Stmt.Let(id2, cparams2, binding2, body2)

      case Stmt.ImpureApp(id, callee, targs, vargs, bargs, body) => for {
        id2     <- done(rewrite(id))
        callee2 <- done(rewrite(callee))
        targs2  <- done(targs.map(rewrite))
        vargs2  <- all(vargs, rewrite)
        bargs2  <- all(bargs, rewrite)
        body2   <- rewrite(body)
      } yield Stmt.ImpureApp(id2, callee2, targs2, vargs2, bargs2, body2)

      case Stmt.Return(exprs) => for {
        exprs2 <- all(exprs, rewrite)
      } yield Stmt.Return(exprs2)

      case Stmt.Val(ids, binding, body) => for {
        ids2     <- done(ids.map(rewrite))
        binding2 <- rewrite(binding)
        body2    <- rewrite(body)
      } yield Stmt.Val(ids2, binding2, body2)

      case Stmt.App(callee, targs, vargs, bargs) => for {
        callee2 <- rewrite(callee)
        targs2  <- done(targs.map(rewrite))
        vargs2  <- all(vargs, rewrite)
        bargs2  <- all(bargs, rewrite)
      } yield Stmt.App(callee2, targs2, vargs2, bargs2)

      case Stmt.Invoke(callee, method, tpe, targs, vargs, bargs) => for {
        callee2 <- rewrite(callee)
        method2 <- done(rewrite(method))
        tpe2    <- done(rewrite(tpe))
        targs2  <- done(targs.map(rewrite))
        vargs2  <- all(vargs, rewrite)
        bargs2  <- all(bargs, rewrite)
      } yield Stmt.Invoke(callee2, method2, tpe2, targs2, vargs2, bargs2)

      case Stmt.If(cond, thn, els) => for {
        cond2 <- rewrite(cond)
        thn2  <- rewrite(thn)
        els2  <- rewrite(els)
      } yield Stmt.If(cond2, thn2, els2)

      case Stmt.Match(scrutinee, tpe, clauses, default) => for {
        scrutinee2 <- rewrite(scrutinee)
        tpe2       <- done(tpe.map(rewrite))
        clauses2   <- all(clauses, rewrite)
        default2   <- opt(default, rewrite)
      } yield Stmt.Match(scrutinee2, tpe2, clauses2, default2)

      case Stmt.Region(body) => for {
        body2 <- rewrite(body)
      } yield Stmt.Region(body2)

      case Stmt.Alloc(id, init, region, annotatedCapt, body) => for {
        id2     <- done(rewrite(id))
        init2   <- rewrite(init)
        region2 <- done(rewrite(region))
        capt2   <- done(rewrite(annotatedCapt))
        body2   <- rewrite(body)
      } yield Stmt.Alloc(id2, init2, region2, capt2, body2)

      case Stmt.Var(ref, init, capture, body) => for {
        ref2     <- done(rewrite(ref))
        init2    <- rewrite(init)
        capture2 <- done(rewrite(capture))
        body2    <- rewrite(body)
      } yield Stmt.Var(ref2, init2, capture2, body2)

      case Stmt.Get(id, tpe, ref, annotatedCapt, body) => for {
        id2   <- done(rewrite(id))
        tpe2  <- done(rewrite(tpe))
        ref2  <- done(rewrite(ref))
        body2 <- rewrite(body)
      } yield Stmt.Get(id2, tpe2, ref2, annotatedCapt, body2)

      case Stmt.Put(ref, annotatedCapt, value, body) => for {
        ref2   <- done(rewrite(ref))
        value2 <- rewrite(value)
        body2  <- rewrite(body)
      } yield Stmt.Put(ref2, annotatedCapt, value2, body2)

      case Stmt.Reset(body) => for {
        body2 <- rewrite(body)
      } yield Stmt.Reset(body2)

      case Stmt.Shift(prompt, k, body) => for {
        prompt2 <- done(rewrite(prompt))
        k2      <- done(rewrite(k))
        body2   <- rewrite(body)
      } yield Stmt.Shift(prompt2, k2, body2)

      case Stmt.Resume(k, body) => for {
        k2    <- done(rewrite(k))
        body2 <- rewrite(body)
      } yield Stmt.Resume(k2, body2)

      case Stmt.Hole(tpe, span) =>
        done(Stmt.Hole(tpe.map(rewrite), span))
    }

    def rewrite(b: Block): Trampoline[Block] = b match {
      case Block.BlockVar(id, tpe, capt) =>
        done(Block.BlockVar(rewrite(id), rewrite(tpe), rewrite(capt)))
      case lit: Block.BlockLit => rewrite(lit: Block.BlockLit)
      case Block.Unbox(pure) => rewrite(pure).map(pure2 => Block.Unbox(pure2))
      case Block.New(impl) => rewrite(impl).map(impl2 => Block.New(impl2))
    }

    def rewrite(impl: Implementation): Trampoline[Implementation] = impl match {
      case Implementation(interface, operations) => for {
        interface2  <- done(rewrite(interface))
        operations2 <- all(operations, rewrite)
      } yield Implementation(interface2, operations2)
    }

    def rewrite(o: Operation): Trampoline[Operation] = o match {
      case Operation(name, tparams, cparams, vparams, bparams, body) =>
        val name2 = rewrite(name)
        val tparams2 = tparams map rewrite
        val cparams2 = cparams map rewrite
        val vparams2 = vparams map rewrite
        val bparams2 = bparams map rewrite
        rewrite(body).map { body2 => Operation(name2, tparams2, cparams2, vparams2, bparams2, body2) }
    }

    def rewrite(p: ValueParam): ValueParam = p match {
      case ValueParam(id, tpe) => ValueParam(rewrite(id), rewrite(tpe))
    }

    def rewrite(p: BlockParam): BlockParam = p match {
      case BlockParam(id, tpe, capt) => BlockParam(rewrite(id), rewrite(tpe), rewrite(capt))
    }

    def rewrite(b: ExternBody[ExternSplice]): Trampoline[ExternBody[ExternSplice]] = b match {
      case ExternBody.StringExternBody(featureFlag, Template(strings, args)) =>
        def rewriteSplice(s: ExternSplice): Trampoline[ExternSplice] = s match {
          case ExternSplice.Value(e) => rewrite(e).map(ExternSplice.Value(_))
          case ExternSplice.TypeArg(t) => done(ExternSplice.TypeArg(rewrite(t)))
        }
        all(args, rewriteSplice).map { args2 => ExternBody.StringExternBody(featureFlag, Template(strings, args2)) }
      case ExternBody.Unsupported(_) => done(b)
    }

    def rewrite(d: Toplevel): Toplevel = d match {
      case Toplevel.Def(id, block) => Toplevel.Def(rewrite(id), rewrite(block).run())
      case Toplevel.Val(id, binding) => Toplevel.Val(rewrite(id), rewrite(binding).run())
    }

    def rewrite(e: Extern): Extern = e match {
      case Extern.Def(id, qualifiedSignature, tparams, cparams, vparams, bparams, ret, annotatedCapture, body) =>
        Extern.Def(rewrite(id), qualifiedSignature, tparams.map(rewrite), cparams.map(rewrite), vparams.map(rewrite), bparams.map(rewrite),
          rewrite(ret), rewrite(annotatedCapture), rewrite(body).run())
      case Extern.Include(featureFlag, contents) => e
      case Extern.Data(id, tparams, body) => Extern.Data(rewrite(id), tparams.map(rewrite), body)
      case Extern.Interface(id, tparams, body) => Extern.Interface(rewrite(id), tparams.map(rewrite), body)
    }

    def rewrite(d: Declaration): Declaration = d match {
      case Declaration.Data(id, tparams, constructors) => Declaration.Data(rewrite(id), tparams.map(rewrite), constructors.map(rewrite))
      case Declaration.Interface(id, tparams, properties) => Declaration.Interface(rewrite(id), tparams.map(rewrite), properties.map(rewrite))
    }

    def rewrite(c: Constructor): Constructor = c match {
      case Constructor(id, tparams, params) => Constructor(rewrite(id), tparams.map(rewrite), params.map(rewrite))
    }

    def rewrite(f: Field): Field = f match {
      case Field(id, tpe) => Field(rewrite(id), rewrite(tpe))
    }

    def rewrite(b: BlockLit): Trampoline[BlockLit] = b match {
      case BlockLit(tparams, cparams, vparams, bparams, body) =>
        val tparams2 = tparams map rewrite
        val cparams2 = cparams map rewrite
        val vparams2 = vparams map rewrite
        val bparams2 = bparams map rewrite
        rewrite(body).map { body2 => BlockLit(tparams2, cparams2, vparams2, bparams2, body2) }
    }
    def rewrite(b: BlockVar): BlockVar = b match {
      case BlockVar(id, tpe, capt) => BlockVar(rewrite(id), rewrite(tpe), rewrite(capt))
    }

    def rewrite(tpe: ValueType): ValueType = tpe match {
      case ValueType.Var(name) => ValueType.Var(rewrite(name))
      case data: ValueType.Data => rewrite(data)
      case ValueType.Boxed(tpe, capt) => ValueType.Boxed(rewrite(tpe), rewrite(capt))
    }
    def rewrite(tpe: ValueType.Data): ValueType.Data = tpe match {
      case ValueType.Data(name, targs) => ValueType.Data(rewrite(name), targs.map(rewrite))
    }

    def rewrite(tpe: BlockType): BlockType = tpe match {
      case BlockType.Function(tparams, cparams, vparams, bparams, result) =>
        BlockType.Function(tparams.map(rewrite), cparams.map(rewrite), vparams.map(rewrite), bparams.map(rewrite), result.map(rewrite))
      case interface: BlockType.Interface => rewrite(interface)
      case BlockType.Prompt(answer, capt) => BlockType.Prompt(answer.map(rewrite), rewrite(capt))
      case BlockType.Resume(result, resultCapt, answer, answerCapt) =>
        BlockType.Resume(result.map(rewrite), rewrite(resultCapt), answer.map(rewrite), rewrite(answerCapt))
    }
    def rewrite(tpe: BlockType.Interface): BlockType.Interface = tpe match {
      case BlockType.Interface(name, targs) => BlockType.Interface(rewrite(name), targs.map(rewrite))
    }
    def rewrite(capt: Captures): Captures = capt.map(rewrite)
    def rewrite(prop: Property): Property = prop match {
      case Property(id, tpe) => Property(rewrite(id), rewrite(tpe))
    }

    def rewrite(m: ModuleDecl): ModuleDecl =
      m match {
        case ModuleDecl(path, includes, declarations, externs, definitions, exports) =>
          ModuleDecl(path, includes, declarations.map(rewrite), externs.map(rewrite), definitions.map(rewrite), exports)
      }

    def rewrite(matchClause: (Id, BlockLit)): Trampoline[(Id, BlockLit)] = matchClause match {
      case (p, b) => rewrite(b).map { b2 => (p, b2) }
    }
  }

  class RewriteWithContext[Ctx] {

    def rewrite(x: Id)(using Ctx): Id = x
    def rewrite(p: Expr)(using Ctx): Expr = p match {
      case Expr.ValueVar(id, annotatedType) =>
        Expr.ValueVar(rewrite(id), rewrite(annotatedType))
      case Expr.Literal(value, annotatedType) =>
        Expr.Literal(value, rewrite(annotatedType))
      case Expr.PureApp(b, targs, vargs) =>
        Expr.PureApp(rewrite(b), targs map rewrite, vargs map rewrite)
      case Expr.Make(data, tag, targs, vargs) =>
        Expr.Make(rewrite(data), rewrite(tag), targs map rewrite, vargs map rewrite)
      case Expr.Box(b, annotatedCapture) =>
        Expr.Box(rewrite(b), rewrite(annotatedCapture))
    }
    def rewrite(s: Stmt)(using Ctx): Stmt = s match {
      case Stmt.Def(id, block, body) =>
        Stmt.Def(rewrite(id), rewrite(block), rewrite(body))
      case Stmt.Let(id, cparams, binding, body) =>
        Stmt.Let(rewrite(id), cparams map rewrite, rewrite(binding), rewrite(body))
      case Stmt.ImpureApp(id, callee, targs, vargs, bargs, body) =>
        Stmt.ImpureApp(rewrite(id), rewrite(callee), targs map rewrite, vargs map rewrite, bargs map rewrite, rewrite(body))
      case Stmt.Return(exprs) =>
        Stmt.Return(exprs map rewrite)
      case Stmt.Val(ids, binding, body) =>
        Stmt.Val(ids map rewrite, rewrite(binding), rewrite(body))
      case Stmt.App(callee, targs, vargs, bargs) =>
        Stmt.App(rewrite(callee), targs map rewrite, vargs map rewrite, bargs map rewrite)
      case Stmt.Invoke(callee, method, methodTpe, targs, vargs, bargs) =>
        Stmt.Invoke(rewrite(callee), rewrite(method), rewrite(methodTpe), targs map rewrite, vargs map rewrite, bargs map rewrite)
      case Stmt.If(cond, thn, els) =>
        Stmt.If(rewrite(cond), rewrite(thn), rewrite(els))
      case Stmt.Match(scrutinee, annotatedTpe, clauses, default) =>
        Stmt.Match(rewrite(scrutinee), annotatedTpe map rewrite, clauses map rewrite, default map rewrite)
      case Stmt.Region(body) =>
        Stmt.Region(rewrite(body))
      case Stmt.Alloc(id, init, region, annotatedCapt, body) =>
        Stmt.Alloc(rewrite(id), rewrite(init), rewrite(region), rewrite(annotatedCapt), rewrite(body))
      case Stmt.Var(ref, init, capture, body) =>
        Stmt.Var(rewrite(ref), rewrite(init), rewrite(capture), rewrite(body))
      case Stmt.Get(id, annotatedTpe, ref, annotatedCapt, body) =>
        Stmt.Get(rewrite(id), rewrite(annotatedTpe), rewrite(ref), rewrite(annotatedCapt), rewrite(body))
      case Stmt.Put(ref, annotatedCapt, value, body) =>
        Stmt.Put(rewrite(ref), rewrite(annotatedCapt), rewrite(value), rewrite(body))
      case Stmt.Reset(body) =>
        Stmt.Reset(rewrite(body))
      case Stmt.Shift(prompt, k, body) =>
        Stmt.Shift(rewrite(prompt), rewrite(k), rewrite(body))
      case Stmt.Resume(k, body) =>
        Stmt.Resume(rewrite(k), rewrite(body))
      case Stmt.Hole(annotatedTpe, span) =>
        Stmt.Hole(annotatedTpe map rewrite, span)
    }
    def rewrite(b: Block)(using Ctx): Block = b match {
      case b @ Block.BlockVar(_, _, _) => rewrite(b)
      case b @ Block.BlockLit(_, _, _, _, _) => rewrite(b)
      case Block.Unbox(pure) => Block.Unbox(rewrite(pure))
      case Block.New(impl) => Block.New(rewrite(impl))
    }
    def rewrite(d: Toplevel)(using Ctx): Toplevel = d match {
      case Toplevel.Def(id, block) => Toplevel.Def(rewrite(id), rewrite(block))
      case Toplevel.Val(id, binding) => Toplevel.Val(rewrite(id), rewrite(binding))
    }
    def rewrite(e: Implementation)(using Ctx): Implementation = e match {
      case Implementation(interface, operations) =>
        Implementation(rewrite(interface), operations map rewrite)
    }
    def rewrite(o: Operation)(using Ctx): Operation = o match {
      case Operation(name, tparams, cparams, vparams, bparams, body) =>
        Operation(rewrite(name), tparams map rewrite, cparams map rewrite, vparams map rewrite, bparams map rewrite, rewrite(body))
    }
    def rewrite(p: ValueParam)(using Ctx): ValueParam = p match {
      case ValueParam(id, tpe) => ValueParam(rewrite(id), rewrite(tpe))
    }
    def rewrite(p: BlockParam)(using Ctx): BlockParam = p match {
      case BlockParam(id, tpe, capt) => BlockParam(rewrite(id), rewrite(tpe), rewrite(capt))
    }
    def rewrite(b: ExternBody[ExternSplice])(using Ctx): ExternBody[ExternSplice] = b match {
      case ExternBody.StringExternBody(ff, Template(strings, args)) =>
        ExternBody.StringExternBody(ff, Template(strings, args.map(rewrite)))
      case e: ExternBody.Unsupported => e
    }
    def rewrite(s: ExternSplice)(using Ctx): ExternSplice = s match {
      case ExternSplice.Value(e) => ExternSplice.Value(rewrite(e))
      case ExternSplice.TypeArg(t) => ExternSplice.TypeArg(rewrite(t))
    }
    def rewrite(e: Extern)(using Ctx): Extern = e match {
      case e @ (Extern.Data(_,_,_) | Extern.Include(_,_) | Extern.Interface(_,_,_)) => e
      case Extern.Def(id, qualifiedSignature, tps, cps, vps, bps, ret, capts, body) =>
        Extern.Def(rewrite(id), qualifiedSignature, tps map rewrite, cps map rewrite, vps map rewrite, bps map rewrite, rewrite(ret), rewrite(capts), rewrite(body))
    }
    def rewrite(d: Declaration)(using Ctx): Declaration = d match {
      case Declaration.Data(id, tparams, constructors) =>
        Declaration.Data(rewrite(id), tparams map rewrite, constructors map rewrite)
      case Declaration.Interface(id, tparams, properties) =>
        Declaration.Interface(rewrite(id), tparams map rewrite, properties map rewrite)
    }
    def rewrite(c: Constructor)(using Ctx): Constructor = c match {
      case Constructor(id, tparams, fields) =>
        Constructor(rewrite(id), tparams map rewrite, fields map rewrite)
    }
    def rewrite(f: Field)(using Ctx): Field = f match {
      case Field(id, tpe) => Field(rewrite(id), rewrite(tpe))
    }

    def rewrite(b: BlockLit)(using Ctx): BlockLit = b match {
      case BlockLit(tparams, cparams, vparams, bparams, body) =>
        BlockLit(tparams map rewrite, cparams map rewrite, vparams map rewrite, bparams map rewrite, rewrite(body))
    }
    def rewrite(b: BlockVar)(using Ctx): BlockVar = b match {
      case BlockVar(id, annotatedTpe, annotatedCapt) =>
        BlockVar(rewrite(id), rewrite(annotatedTpe), rewrite(annotatedCapt))
    }

    def rewrite(t: ValueType)(using Ctx): ValueType = t match {
      case ValueType.Var(name) => ValueType.Var(rewrite(name))
      case ValueType.Data(name, targs) => ValueType.Data(rewrite(name), targs map rewrite)
      case ValueType.Boxed(tpe, capt) => ValueType.Boxed(rewrite(tpe), rewrite(capt))
    }
    def rewrite(t: ValueType.Data)(using Ctx): ValueType.Data = t match {
      case ValueType.Data(name, targs) => ValueType.Data(rewrite(name), targs map rewrite)
    }

    def rewrite(t: BlockType)(using Ctx): BlockType = t match {
      case BlockType.Function(tparams, cparams, vparams, bparams, result) =>
        BlockType.Function(tparams map rewrite, cparams map rewrite, vparams map rewrite, bparams map rewrite, result map rewrite)
      case BlockType.Interface(name, targs) =>
        BlockType.Interface(rewrite(name), targs map rewrite)
      case BlockType.Prompt(answer, capt) => BlockType.Prompt(answer map rewrite, rewrite(capt))
      case BlockType.Resume(result, resultCapt, answer, answerCapt) =>
        BlockType.Resume(result map rewrite, rewrite(resultCapt), answer map rewrite, rewrite(answerCapt))
    }
    def rewrite(t: BlockType.Interface)(using Ctx): BlockType.Interface = t match {
      case BlockType.Interface(name, targs) => BlockType.Interface(rewrite(name), targs map rewrite)
    }
    def rewrite(capt: Captures)(using Ctx): Captures = capt.map(rewrite)
    def rewrite(p: Property)(using Ctx): Property = p match {
      case Property(id, tpe) => Property(rewrite(id), rewrite(tpe))
    }

    def rewrite(m: ModuleDecl)(using Ctx): ModuleDecl =
      m match {
        case ModuleDecl(path, includes, declarations, externs, definitions, exports) =>
          ModuleDecl(path, includes, declarations map rewrite, externs map rewrite, definitions map rewrite, exports map rewrite)
      }

    def rewrite(matchClause: (Id, BlockLit))(using Ctx): (Id, BlockLit) = matchClause match {
      case (p, b) => (rewrite(p), rewrite(b))
    }
  }
}

object substitutions {

  import effekt.util.DB

  case class Substitution(
    vtypes: DB[ValueType],
    captures: DB[Captures],
    values: DB[Expr],
    blocks: DB[Block]
  ) {
    def shadowTypes(shadowed: IterableOnce[Id]): Substitution = copy(vtypes = vtypes -- shadowed)
    def shadowCaptures(shadowed: IterableOnce[Id]): Substitution = copy(captures = captures -- shadowed)
    def shadowValues(shadowed: IterableOnce[Id]): Substitution = copy(values = values -- shadowed)
    def shadowBlocks(shadowed: IterableOnce[Id]): Substitution = copy(blocks = blocks -- shadowed)

    def shadowParams(vparams: Seq[ValueParam], bparams: Seq[BlockParam]): Substitution =
      copy(values = values -- vparams.map(_.id), blocks = blocks -- bparams.map(_.id))
  }

  // Starting point for inlining, creates Maps(params -> args) and passes to normal substitute
  def substitute(block: BlockLit, targs: List[ValueType], vargs: List[Expr], bargs: List[Block]): Stmt =
    block match {
      case BlockLit(tparams, cparams, vparams, bparams, body) =>
        assert(tparams.size == targs.size, s"Wrong number of type arguments: ${tparams.map(util.show)} vs ${targs.map(util.show)}")
        assert(cparams.size == bargs.size, s"Wrong number of capture arguments: ${cparams} vs ${bargs}")
        assert(bparams.size == bargs.size, s"Wrong number of block arguments: ${bparams} vs ${bargs}")
        assert(vparams.size == vargs.size, s"Wrong number of value arguments: ${vparams} vs ${vargs}")
        val tSubst = DB.from(tparams zip targs)
        val cSubst = DB.from(cparams zip bargs.map(_.capt))
        val vSubst = DB.from(vparams.map(_.id) zip vargs)
        val bSubst = DB.from(bparams.map(_.id) zip bargs)

        substitute(body)(using Substitution(tSubst, cSubst, vSubst, bSubst))
    }

  def substituteCaptures(expression: Expr, captures: DB[Captures]): Expr =
    substitute(expression)(using Substitution(DB.empty, captures, DB.empty, DB.empty))

  /** The value of `let x[cparams] = binding` for a use of `x` with type [[tpe]]. */
  def instantiate(cparams: List[Id], binding: Expr, tpe: ValueType): Expr =
    if cparams.isEmpty then binding else substituteCaptures(binding, Type.choose(cparams, binding.tpe, tpe))

  def substitute(statement: Stmt)(using subst: Substitution): Stmt =
    statement match {
      case Def(id, block, body) =>
        Def(id, substitute(block)(using subst `shadowBlocks` List(id)),
          substitute(body)(using subst `shadowBlocks` List(id)))

      case Let(id, cparams, binding, body) =>
        Let(id, cparams, substitute(binding),
          substitute(body)(using subst `shadowValues` List(id)))

      case ImpureApp(id, callee, targs, vargs, bargs, body) =>
        substitute(callee) match {
          case g : Block.BlockVar =>
            ImpureApp(id, g, targs.map(substitute), vargs.map(substitute), bargs.map(substitute),
              substitute(body)(using subst `shadowValues` List(id)))
          case _ => INTERNAL_ERROR("Should never substitute a concrete block for an FFI function.")
        }


      case Return(exprs) =>
        Return(exprs.map(substitute))

      case Val(ids, binding, body) =>
        Val(ids, substitute(binding),
          substitute(body)(using subst `shadowValues` ids))

      case App(callee, targs, vargs, bargs) =>
        App(substitute(callee), targs.map(substitute), vargs.map(substitute), bargs.map(substitute))

      case Invoke(callee, method, methodTpe, targs, vargs, bargs) =>
        Invoke(substitute(callee), method, substitute(methodTpe), targs.map(substitute), vargs.map(substitute), bargs.map(substitute))

      case If(cond, thn, els) =>
        If(substitute(cond), substitute(thn), substitute(els))

      case Match(scrutinee, tpe, clauses, default) =>
        Match(substitute(scrutinee), tpe.map(substitute), clauses.map {
          case (id, b) => (id, substitute(b))
        }, default.map(substitute))

      case Alloc(id, init, region, annotatedCapt, body) =>
        Alloc(id, substitute(init), substituteAsVar(region), substitute(annotatedCapt),
          substitute(body)(using subst `shadowBlocks` List(id)))

      case Var(ref, init, capture, body) =>
        Var(ref, substitute(init), capture, substitute(body)(using subst `shadowBlocks` List(ref)))

      case Get(id, tpe, ref, capt, body) =>
        Get(id, substitute(tpe), substituteAsVar(ref), substitute(capt), substitute(body)(using subst `shadowBlocks` List(id)))

      case Put(ref, capt, value, body) =>
        Put(substituteAsVar(ref), substitute(capt), substitute(value), substitute(body))

      // We annotate the answer type here since it needs to be the union of body.tpe and all shifts
      case Reset(body) =>
        Reset(substitute(body))

      case Shift(prompt, k, body) =>
        val after = substitute(body)(using subst `shadowBlocks` List(k.id))
        Shift(substitute(prompt).asInstanceOf[BlockVar], substitute(k), after)

      case Resume(k, body) =>
        Resume(substitute(k).asInstanceOf[BlockVar], substitute(body))

      case Region(body) =>
        Region(substitute(body))

      case Hole(tpe, span) => Hole(tpe.map(substitute), span)
    }

  def substitute(b: BlockLit)(using subst: Substitution): BlockLit = b match {
    case BlockLit(tparams, cparams, vparams, bparams, body) =>
      val shadowedTypelevel = subst `shadowTypes` tparams `shadowCaptures` cparams
      BlockLit(tparams, cparams,
        vparams.map(p => substitute(p)(using shadowedTypelevel)),
        bparams.map(p => substitute(p)(using shadowedTypelevel)),
        substitute(body)(using shadowedTypelevel.shadowParams(vparams, bparams)))
  }

  def substituteAsVar(id: Id)(using subst: Substitution): Id =
    subst.blocks.get(id) map {
      case BlockVar(x, _, _) => x
      case _ => INTERNAL_ERROR("Regions should always be variables")
    } getOrElse id

  def substitute(block: Block)(using subst: Substitution): Block =
    block match {
      case BlockVar(id, tpe, capt) if subst.blocks.isDefinedAt(id) => subst.blocks(id)
      case BlockVar(id, tpe, capt) => BlockVar(id, substitute(tpe), substitute(capt))
      case b: BlockLit => substitute(b)
      case Unbox(pure) => Unbox(substitute(pure))
      case New(impl) => New(substitute(impl))
    }

  def substitute(pure: Expr)(using subst: Substitution): Expr =
    pure match {
      case ValueVar(id, _) if subst.values.isDefinedAt(id) => subst.values(id)
      case ValueVar(id, annotatedType) => ValueVar(id, substitute(annotatedType))

      case Literal(value, annotatedType) =>
        Literal(value, substitute(annotatedType))

      case Make(tpe, tag, targs, vargs) =>
        Make(substitute(tpe).asInstanceOf, tag, targs.map(substitute), vargs.map(substitute))

      case PureApp(f, targs, vargs) => substitute(f) match {
        case g : Block.BlockVar => PureApp(g, targs.map(substitute), vargs.map(substitute))
        case _ => INTERNAL_ERROR("Should never substitute a concrete block for an FFI function.")
      }

      case Box(b, annotatedCapture) =>
        Box(substitute(b), substitute(annotatedCapture))
    }

  def substitute(impl: Implementation)(using Substitution): Implementation =
    impl match {
      case Implementation(interface, operations) =>
        Implementation(substitute(interface).asInstanceOf, operations.map(substitute))
    }

  def substitute(op: Operation)(using subst: Substitution): Operation =
    op match {
      case Operation(name, tparams, cparams, vparams, bparams, body) =>
        val shadowedTypelevel = subst `shadowTypes` tparams `shadowCaptures` cparams
        Operation(name, tparams, cparams,
          vparams.map(p => substitute(p)(using shadowedTypelevel)),
          bparams.map(p => substitute(p)(using shadowedTypelevel)),
          substitute(body)(using shadowedTypelevel.shadowParams(vparams, bparams)))
    }

  def substitute(param: ValueParam)(using Substitution): ValueParam =
    param match {
      case ValueParam(id, tpe) => ValueParam(id, substitute(tpe))
    }

  def substitute(param: BlockParam)(using Substitution): BlockParam =
    param match {
      case BlockParam(id, tpe, capt) => BlockParam(id, substitute(tpe), substitute(capt))
    }

  def substitute(tpe: ValueType)(using subst: Substitution): ValueType =
    Type.substitute(tpe, subst.vtypes, subst.captures)

  def substitute(tpe: BlockType)(using subst: Substitution): BlockType =
    Type.substitute(tpe, subst.vtypes, subst.captures)

  def substitute(capt: Captures)(using subst: Substitution): Captures =
    Type.substitute(capt, subst.captures)

  def substitute(binding: Binding)(using subst: Substitution): Binding =
    binding match {
      case Binding.Val(ids, binding) =>
        Binding.Val(ids, substitute(binding))

      case Binding.Let(id, cparams, binding) =>
        Binding.Let(id, cparams, substitute(binding))

      case Binding.ImpureApp(id, callee, targs, vargs, bargs) =>
        substitute(callee) match {
          case g: Block.BlockVar =>
            Binding.ImpureApp(id, g, targs.map(substitute), vargs.map(substitute), bargs.map(substitute))
          case _ => INTERNAL_ERROR("Should never substitute a concrete block for an FFI function.")
        }

      case Binding.Def(id, binding) =>
        Binding.Def(id, substitute(binding)(using subst `shadowBlocks` List(id)))

      case Binding.Alloc(id, init, region, annotatedCapt) =>
        Binding.Alloc(id, substitute(init), substituteAsVar(region), substitute(annotatedCapt))

      case Binding.Var(ref, init, capture) =>
        Binding.Var(ref, substitute(init), capture)

      case Binding.Get(id, annotatedTpe, ref, annotatedCapt) =>
        Binding.Get(id, substitute(annotatedTpe), substituteAsVar(ref), substitute(annotatedCapt))

      case Binding.Put(ref, annotatedCapt, value) =>
        Binding.Put(substituteAsVar(ref), substitute(annotatedCapt), substitute(value))
    }
}

/**
 * The number of nodes of this tree (potentially used by inlining heuristics)
 */
object sizes {

  private inline def all[T](t: Iterable[T], inline size: T => Int): Int = t.foldLeft(0)(_ + size(_))

  inline def size(stmt: Stmt): Int = stmt match {
    case Stmt.Def(id, block, body) => block.size + body.size + 1
    case Stmt.Let(id, cparams, binding, body) => binding.size + body.size + 1
    case Stmt.ImpureApp(id, callee, targs, vargs, bargs, body) => all(vargs, _.size) + all(bargs, _.size) + body.size + 1
    case Stmt.Return(exprs) => all(exprs, _.size) + 1
    case Stmt.Val(ids, binding, body) => binding.size + body.size + 1
    case Stmt.App(callee, targs, vargs, bargs) => callee.size + all(vargs, _.size) + all(bargs, _.size) + 1
    case Stmt.Invoke(callee, method, methodTpe, targs, vargs, bargs) => callee.size + all(vargs, _.size) + all(bargs, _.size) + 1
    case Stmt.If(cond, thn, els) => cond.size + thn.size + els.size + 1
    case Stmt.Match(scrutinee, annotatedTpe, clauses, default) => scrutinee.size + all(clauses, { case (tag, cl) => cl.size }) + all(default, _.size) + 1
    case Stmt.Region(body) => body.size + 1
    case Stmt.Alloc(id, init, region, annotatedCapt, body) => init.size + body.size + 1
    case Stmt.Var(ref, init, capture, body) => init.size + body.size + 1
    case Stmt.Get(id, annotatedTpe, ref, annotatedCapt, body) => body.size + 1
    case Stmt.Put(ref, annotatedCapt, value, body) => value.size + body.size + 1
    case Stmt.Reset(body) => body.size + 1
    case Stmt.Shift(prompt, k, body) => body.size + 1
    case Stmt.Resume(k, body) => body.size + 1
    case Stmt.Hole(annotatedTpe, span) => 1
  }

  inline def size(expr: Expr): Int = expr match {
    case Expr.ValueVar(id, annotatedType) => 1
    case Expr.Literal(value, annotatedType) => 1
    case Expr.PureApp(b, targs, vargs) => all(vargs, _.size) + 1
    case Expr.Make(data, tag, targs, vargs) => all(vargs, _.size) + 1
    case Expr.Box(b, annotatedCapture) => b.size + 1
  }

  inline def size(block: Block): Int = block match {
    case Block.BlockVar(id, annotatedTpe, annotatedCapt) => 1
    case Block.BlockLit(tparams, cparams, vparams, bparams, body) => body.size + 1
    case Block.Unbox(pure) => pure.size + 1
    case Block.New(impl) => impl.size + 1
  }

  inline def size(impl: Implementation): Int = impl match {
    case Implementation(interface, operations) => all(operations, _.size) + 1
  }

  inline def size(op: Operation): Int = op match {
    case Operation(name, tparams, cparams, vparams, bparams, body) => body.size + 1
  }

  inline def size(m: ModuleDecl): Int = m match {
    case ModuleDecl(path, includes, declarations, externs, definitions, exports) => all(definitions, _.size)
  }

  inline def size(t: Toplevel): Int = t match {
    case Toplevel.Def(id, block) => block.size
    case Toplevel.Val(id, binding) => binding.size
  }
}

case class Free(values: DB[ValueType], blocks: DB[(BlockType, Captures)]) {

  /** Whether [[id]] occurs free. Prefer this to `freeIds.contains`, which builds two sets to answer it. */
  def contains(id: Id): Boolean = values.isDefinedAt(id) || blocks.isDefinedAt(id)

  def freeIds: Set[Id] = values.keySet ++ blocks.keySet

  def without(boundValues: List[ValueParam], boundBlocks: List[BlockParam]): Free =
    Free(
      values.removedAll(boundValues.map(_.id)),
      blocks.removedAll(boundBlocks.map(_.id))
    )
   def withoutBlock(id: Id, tpe: BlockType, capt: Captures): Free = without(Nil, BlockParam(id, tpe, capt) :: Nil)
   def withoutValue(id: Id, tpe: ValueType): Free = without(ValueParam(id, tpe) :: Nil, Nil)

  def ++(other: Free): Free = other match {
    case Free(otherValues, otherBlocks) =>
      debug {
        Free(Free.mergeValues(values, otherValues), Free.mergeBlocks(blocks, otherBlocks))
      } {
        Free(values ++ otherValues, blocks ++ otherBlocks)
      }
  }
}
object Free {
  val empty = Free(DB.empty, DB.empty)

  def value(id: Id, tpe: ValueType): Free = Free(DB(id, tpe), DB.empty)
  def block(id: Id, tpe: BlockType, capt: Captures): Free = Free(DB.empty, DB(id, (tpe, capt)))

  def mergeValues(free1: DB[ValueType], free2: DB[ValueType]): DB[ValueType] =
    free1.unionWith(free2, {
      case (tpe1, tpe2) =>
        Type.valueShouldEqual(tpe1, tpe2)
        tpe2
    })

  def mergeBlocks(free1: DB[(BlockType, Captures)], free2: DB[(BlockType, Captures)]): DB[(BlockType, Captures)] =
    free1.unionWith(free2, {
      case ((tpe1, capt1), (tpe2, capt2)) =>
        Type.blockShouldEqual(tpe1, tpe2)
        (tpe1, capt1)
    })
}

object freeVariables {
  inline def all[T](it: IterableOnce[T], inline free: T => Free): Free =
    it.iterator.foldLeft(Free.empty) { case (f, t) => f ++ free(t) }

  def free(stmt: Stmt): Free = stmt match {
    case Stmt.Def(id, block, body) =>
      // recursive: block can refer to itself
      body.free.withoutBlock(id, block.tpe, block.capt) ++
        block.free.withoutBlock(id, block.tpe, block.capt)

    case Stmt.Let(id, cparams, binding, body) =>
      body.free.withoutValue(id, binding.tpe) ++ binding.free

    case s @ Stmt.ImpureApp(id, callee, targs, vargs, bargs, body) =>
      val retType = Type.bindingType(s)
      Free.block(callee.id, callee.annotatedTpe, callee.annotatedCapt) ++
        all(vargs, _.free) ++
        all(bargs, _.free) ++
        body.free.withoutValue(id, retType)

    case Stmt.Return(exprs) => all(exprs, _.free)

    case Stmt.Val(ids, binding, body) =>
      body.free.without(ids.zip(binding.tpe).map(ValueParam.apply), Nil) ++ binding.free

    case Stmt.App(callee, targs, vargs, bargs) =>
      callee.free ++ all(vargs, _.free) ++ all(bargs, _.free)

    case Stmt.Invoke(callee, method, methodTpe, targs, vargs, bargs) =>
      callee.free ++ all(vargs, _.free) ++ all(bargs, _.free)

    case Stmt.If(cond, thn, els) =>
      cond.free ++ thn.free ++ els.free

    case Stmt.Match(scrutinee, annotatedTpe, clauses, default) =>
      scrutinee.free ++
        all(clauses, (tag, cl)=> cl.free) ++
        all(default, _.free)

    case Stmt.Region(body) => body.free

    case Stmt.Alloc(id, init, region, annotatedCapt, body) =>
      init.free ++
        Free.block(region, Type.TRegion, annotatedCapt) ++
        body.free.withoutBlock(id, Type.TState(init.tpe), annotatedCapt)

    case Stmt.Var(ref, init, capture, body) =>
      init.free ++ body.free.withoutBlock(ref, Type.TState(init.tpe), Set(capture))

    case Stmt.Get(id, annotatedTpe, ref, annotatedCapt, body) =>
      Free.block(ref, Type.TState(annotatedTpe), annotatedCapt) ++
        body.free.withoutValue(id, annotatedTpe)

    case Stmt.Put(ref, annotatedCapt, value, body) =>
      Free.block(ref, Type.TState(value.tpe), annotatedCapt) ++ value.free ++ body.free

    case Stmt.Reset(body) => body.free

    case Stmt.Shift(prompt, k, body) =>
      body.free.withoutBlock(k.id, k.tpe, k.capt) ++
        Free.block(prompt.id, prompt.annotatedTpe, prompt.annotatedCapt)

    case Stmt.Resume(k, body) =>
      body.free ++ Free.block(k.id, k.annotatedTpe, k.annotatedCapt)

    case Stmt.Hole(annotatedTpe, span) => Free.empty
  }

  def free(expr: Expr): Free = expr match {
    case Expr.ValueVar(id, annotatedType) =>
      Free.value(id, annotatedType)

    case Expr.Literal(value, annotatedType) => Free.empty

    case Expr.PureApp(callee, targs, vargs) =>
      all(vargs, _.free) ++
        Free.block(callee.id, callee.annotatedTpe, callee.annotatedCapt)

    case Expr.Make(data, tag, targs, vargs) =>
      all(vargs, _.free)

    case Expr.Box(b, annotatedCapture) => b.free
  }

  def free(block: Block): Free = block match {
    case Block.BlockVar(id, annotatedTpe, annotatedCapt) =>
      Free.block(id, annotatedTpe, annotatedCapt)

    case Block.BlockLit(tparams, cparams, vparams, bparams, body) =>
      body.free.without(vparams, bparams)

    case Block.Unbox(pure) => pure.free

    case Block.New(impl) => impl.free
  }

  def free(impl: Implementation): Free = impl match {
    case Implementation(interface, operations) =>
      all(operations, _.free)
  }

  def free(op: Operation): Free = op match {
    case Operation(name, tparams, cparams, vparams, bparams, body) =>
      body.free.without(vparams, bparams)
  }

  def free(t: Toplevel): Free = t match {
    case Toplevel.Def(id, block) => block.free
    case Toplevel.Val(id, binding) => binding.free
  }
}

/**
 * Checks that every name is bound, and that it is used with the type of its binder.
 *
 * If [[captures]] is set, it also checks that blocks are used with what they capture, and
 * that the types and captures of binders only mention captures that are in scope.
 */
class checkNames(captures: Boolean) extends Tree.Query[checkNames.Scope, Unit] {
  import checkNames.{ Scope, Value }

  def empty = ()
  def combine = (_, _) => ()

  def apply(m: ModuleDecl): Unit = {
    val values = m.definitions.collect { case Toplevel.Val(id, binding) => ValueParam(id, Type.single(binding.tpe)) }
    val blocks = m.definitions.collect { case Toplevel.Def(id, block) => BlockParam(id, block.tpe, block.capt) }
    val externs = m.externs.collect {
      case Extern.Def(id, _, tparams, cparams, vparams, bparams, ret, capt, _) =>
        BlockParam(id, BlockType.Function(tparams, cparams, vparams.map(_.tpe), bparams.map(_.tpe), List(ret)), capt)
    }
    given toplevel: Scope = params(Nil, values, blocks ++ externs)(using Scope(Map.empty, Map.empty, Set.empty))
    m.definitions.foreach(query)
    m.externs.foreach {
      case d: Extern.Def => query(d.body)(using params(d.cparams, d.vparams, d.bparams))
      case _ => ()
    }
  }

  // Binders
  // -------
  private def params(cparams: List[Id], vparams: List[ValueParam], bparams: List[BlockParam])(using scope: Scope): Scope = {
    val inner = scope.copy(captures = scope.captures ++ cparams)
    vparams.foreach { p => scoped(p.id, p.tpe, Set.empty)(using inner) }
    bparams.foreach { p => scoped(p.id, p.tpe, p.capt)(using inner) }
    inner.copy(
      values = inner.values ++ vparams.map(p => p.id -> Value(Nil, p.tpe)),
      blocks = inner.blocks ++ bparams.map(p => p.id -> p))
  }
  private def value(id: Id, tpe: ValueType)(using Scope): Scope = params(Nil, List(ValueParam(id, tpe)), Nil)
  private def block(id: Id, tpe: BlockType, capt: Captures)(using Scope): Scope = params(Nil, Nil, List(BlockParam(id, tpe, capt)))

  private def unbound(capt: Captures)(using scope: Scope): Captures =
    if captures then capt.filterNot { c => c.isInstanceOf[symbols.Resource] || scope.captures(c) } else Set.empty

  private def scoped(id: Id, tpe: Type, capt: Captures)(using Scope): Unit = {
    val free = unbound(Type.freeCaptures(tpe) ++ capt)
    if free.nonEmpty then error(s"${util.show(id)} is bound with type ${util.show(tpe)} at ${Type.showCaptures(capt)}, but ${Type.showCaptures(free)} is not in scope")
  }

  // Uses
  // ----
  private def used(id: Id, tpe: ValueType)(using scope: Scope): Unit =
    scope.values.get(id) match {
      case Some(value) if Type.equals(value.tpe, tpe) =>
        if captures && !instance(value, tpe) then error(s"${util.show(id)} is used with type ${util.show(tpe)}, but is bound with type ${util.show(value.tpe)}")
      case bound => mismatch(id, tpe, bound.map(_.tpe))
    }

  private def used(id: Id, tpe: BlockType, capt: Captures)(using scope: Scope): Unit =
    scope.blocks.get(id) match {
      case Some(bound) if Type.equals(bound.tpe, tpe) =>
        Type.checkCaptures(Type.SameCaptures(bound.tpe, tpe), captures)
        if captures && !bound.capt.subsetOf(capt) then error(s"${util.show(id)} captures ${Type.showCaptures(bound.capt)}, but is used with ${Type.showCaptures(capt)}")
      case bound => mismatch(id, tpe, bound.map(_.tpe))
    }

  /** Is there a choice for the captures bound by a `let` that makes the type of the value the same as [[tpe]]? */
  private def instance(value: Value, tpe: ValueType)(using Scope): Boolean = {
    val chosen = Type.substitute(value.tpe, DB.empty, Type.choose(value.cparams, value.tpe, tpe))
    unbound(Type.freeCaptures(tpe)).isEmpty && Type.captures(chosen, tpe).forall(Type.equals(_, _))
  }

  private def mismatch(id: Id, used: Type, bound: Option[Type]) =
    val binder = bound.fold("is not bound") { tpe => s"is bound with type ${util.show(tpe)}" }
    error(s"${util.show(id)} is used with type ${util.show(used)}, but ${binder}")

  private def error(msg: String) = throw TypeError(msg, Nil)

  override def pure(using Scope) = {
    case Expr.ValueVar(id, tpe) => used(id, tpe)
  }

  override def block(using Scope) = {
    case Block.BlockVar(id, tpe, capt) => used(id, tpe, capt)
    case Block.BlockLit(_, cparams, vparams, bparams, body) => query(body)(using params(cparams, vparams, bparams))
  }

  override def operation(using Scope) = {
    case Operation(_, _, cparams, vparams, bparams, body) => query(body)(using params(cparams, vparams, bparams))
  }

  override def stmt(using scope: Scope) = {
    case Stmt.Def(id, block, body) =>
      given Scope = this.block(id, block.tpe, block.capt)
      query(block); query(body)
    case Stmt.Let(id, cparams, binding, body) =>
      val inner = scope.copy(captures = scope.captures ++ cparams)
      scoped(id, binding.tpe, Set.empty)(using inner); query(binding)(using inner)
      query(body)(using scope.copy(values = scope.values.updated(id, Value(cparams, binding.tpe))))
    case s @ Stmt.ImpureApp(id, callee, _, vargs, bargs, body) =>
      query(callee); vargs.foreach(query); bargs.foreach(query)
      query(body)(using value(id, Type.bindingType(s)))
    case Stmt.Val(ids, binding, body) =>
      query(binding); query(body)(using params(Nil, ids.zip(binding.tpe).map(ValueParam.apply), Nil))
    case Stmt.Alloc(id, init, region, capt, body) =>
      query(init); used(region, Type.TRegion, capt); query(body)(using this.block(id, Type.TState(init.tpe), capt))
    case Stmt.Var(ref, init, capture, body) =>
      // The type of the initial value can mention the capture, but not the variable.
      given Scope = params(List(capture), Nil, Nil)
      query(init); query(body)(using this.block(ref, Type.TState(init.tpe), Set(capture)))
    case Stmt.Get(id, tpe, ref, capt, body) =>
      used(ref, Type.TState(tpe), capt); query(body)(using value(id, tpe))
    case Stmt.Put(ref, capt, value, body) =>
      used(ref, Type.TState(value.tpe), capt); query(value); query(body)
    case Stmt.Shift(prompt, k, body) =>
      query(prompt); query(body)(using params(Nil, Nil, List(k)))
  }
}
object checkNames {
  case class Value(cparams: List[Id], tpe: ValueType)
  case class Scope(values: Map[Id, Value], blocks: Map[Id, BlockParam], captures: Set[Id])
}
