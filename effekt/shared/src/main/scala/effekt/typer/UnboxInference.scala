package effekt
package typer

import effekt.context.{ Annotations, Context, ContextOps }
import effekt.symbols.*
import effekt.util.messages.{help, insertAfter, insertBefore, ErrorMessageReifier}

object UnboxInference extends Phase[NameResolved, NameResolved] {

  import source._

  val phaseName = "unbox"

  def run(input: NameResolved)(using Context) = {
    val NameResolved(source, tree, mod) = input
    val transformedTree = Context.timed(phaseName, source.name) { rewrite(tree) }

    Some(NameResolved(source, transformedTree, mod))
  }


  def rewrite(e: ModuleDecl)(using C: Context): ModuleDecl = visit(e) {
    case ModuleDecl(path, imports, defs, doc, span) =>
      ModuleDecl(path, imports, defs.map(rewrite), doc, span)
  }

  /**
   * There are only a few limited constructors for blocks:
   *
   * - identifiers (e.g., `f`)
   * - explicit unboxing (e.g. `unbox EXPR`, or maybe postfix `EXPR!`)
   * - object literals (e.g. `new T {}`)
   * - selection (e.g., `f.m.n`)
   */
  def rewriteAsBlock(e: Term)(using C: Context): Term = visit(e) {
    case v: Var => v.definition match {
      case sym: (ValueSymbol | symbols.RefBinder) => Unbox(v, v.span.synthesized).inheritPosition(v)
      case sym: BlockSymbol => v
    }

    case Unbox(t, span) => Unbox(rewriteAsExpr(t), span)
    case New(impl, span) => New(rewrite(impl), span)
    case BlockLiteral(tps, vps, bps, body, span) => BlockLiteral(tps, vps, bps, rewrite(body), span)
    case other => Unbox(rewriteAsExpr(other), other.span.synthesized)
  }

  def rewriteAsExpr(a: ValueArg)(using C: Context): ValueArg = ValueArg(a.name, rewriteAsExpr(a.value), a.span)

  def rewriteAsExpr(e: Term)(using C: Context): Term = visit(e) {

    case Unbox(expr, _) => rewriteAsExpr(expr)

    case v: Var => v.definition match {
      // TODO maybe we should synthesize a call to get here already?
      case sym: (ValueSymbol | symbols.RefBinder) => v
      case sym: BlockSymbol =>
        C.error(pretty"Expected a value, but ${sym.name} is a computation.") {
          sym match {
            case c: symbols.Constructor if c.fields.isEmpty =>
              help(pretty"Did you mean to call the constructor using `${c.name}()`?") { insertAfter(v.span, "()") }
            case c: symbols.Constructor =>
              help(pretty"Did you mean to call the constructor using `${c.name}(...)`?")
            case _ =>
              help(pretty"Use `box ${sym.name}` to pass it as a value.") { insertBefore(v.span, "box ") }
          }
          // Heuristic for a specific misunderstanding: Scala sometimes allows calling nullary fns without args, we do not
          sym match {
            case UserFunction(_, _, Nil, Nil, _, _, _, _)
               | TrackedParam.BlockParam(_, Some(BlockType.FunctionType(_, Nil, Nil, _, _)),_, _,  _)
              => help(pretty"Did you mean to call the function using `${sym.name}()`?") { insertAfter(v.span, "()") }
            case ResumeParam(_) // NOTE: we don't know the type of `resume` here, so this is not _great_ advice...
              => help(pretty"Did you mean to resume using `resume(...)`?")
            case _ => ()
          }
        }
        v
    }

    case n: New =>
      C.error(pretty"Expected a value, but `new` creates a computation (an object instance).") {
        help(pretty"Use `box new ${n.impl.id}[...] { ... }` to pass it as a value.") { insertBefore(n.span, "box ") }
      }
      rewriteAsBlock(n)

    case b: BlockLiteral =>
      C.error(pretty"Expected a value, but block (function) literals are computations.") {
        help(pretty"Use `box { (${b.vparams.map(_.id).mkString(", ")}) => ... }` to pass it as a value.")
      }
      rewriteAsBlock(b)

    case l: Literal => l

    case Assign(id, expr, span) =>
      Assign(id, rewriteAsExpr(expr), span)

    case If(guards, thn, els, span) =>
      If(guards.map(rewrite), rewrite(thn), rewrite(els), span)

    case While(guards, body, default, span) =>
      While(guards.map(rewrite), rewrite(body), default.map(rewrite), span)

    case Match(scs, clauses, default, span) =>
      Match(scs.map(rewriteAsExpr), clauses.map(rewrite), default.map(rewrite), span)

    case Select(recv, name, span) =>
      C.panic("Cannot happen: Select is only introduced later")

    case Do(id, targs, vargs, bargs, span) =>
      Do(id, targs, vargs.map(rewriteAsExpr), bargs.map(rewriteAsBlock), span)

    case Call(fun, targs, vargs, bargs, span) =>
      Call(rewrite(fun), targs, vargs.map(rewriteAsExpr), bargs.map(rewriteAsBlock), span)

    case MethodCall(receiver, id, targs, vargs, bargs, span) =>
      val recv = if (isBlockLike(receiver)) rewriteAsBlock(receiver) else rewriteAsExpr(receiver)
      MethodCall(recv, id, targs, vargs.map(rewriteAsExpr), bargs.map(rewriteAsBlock), span)

    case TryHandle(prog, handlers, span) =>
      TryHandle(rewrite(prog), handlers.map(rewrite), span)

    case Region(name, body, span) =>
      Region(name, rewrite(body), span)

    case Hole(id, Template(strings, args), span) =>
      Hole(id, Template(strings, args.map(rewrite)), span)

    case Box(c, b, span) =>
      Box(c, rewriteAsBlock(b), span)
  }

  // the unbox of a called value
  def unboxCallee(t: source.IdTarget)(using C: Context): source.Term = {
    // Since we synthesized this `Unbox`, we mark the `IdTarget` in question for better error messages.
    // See [[Annotations.UnboxParent]] for more details about this annotation.
    val u = source.Unbox(source.Var(t.id, t.id.span).inheritPosition(t), t.span.synthesized).inheritPosition(t)
    C.annotate(Annotations.UnboxParent, u, t)
    u
  }

  def rewrite(target: source.CallTarget)(using C: Context): source.CallTarget = visit(target) {
    case source.ExprTarget(receiver) => source.ExprTarget(rewriteAsBlock(receiver))
    case t: source.IdTarget => t.definition match {
      case sym: (ValueSymbol | symbols.RefBinder) =>
        source.ExprTarget(unboxCallee(t)).inheritPosition(t)
      case sym: BlockSymbol =>
        t
    }
  }

  def rewrite(t: Def)(using C: Context): Def = visit(t) {

    case FunDef(id, tparams, vparams, bparams, captures, ret, body, doc, span) =>
      FunDef(id, tparams, vparams, bparams, captures, ret, rewrite(body), doc, span)

    case ValDef(id, annot, binding, doc, span) =>
      ValDef(id, annot, rewrite(binding), doc, span)

    case RegDef(id, annot, region, binding, doc, span) =>
      RegDef(id, annot, region, rewrite(binding), doc, span)

    case VarDef(id, annot, binding, doc, span) =>
      VarDef(id, annot, rewrite(binding), doc, span)

    case DefDef(id, captures, annot, binding, doc, span) =>
      val block = rewriteAsBlock(binding)
      (binding, block) match {
        case (Unbox(_, _), _) => ()
        // If the binding wasn't an `Unbox` and now it is, it means that the compiler synthesized it.
        // We therefore annotate the new `Unbox` expression with its original definition.
        // See [[Annotations.UnboxParent]] for more details about this annotation.
        case (_, u @ Unbox(_, _)) => C.annotate(Annotations.UnboxParent, u, t)
        case (_, _) => ()
      }
      DefDef(id, captures, annot, block, doc, span)

    case NamespaceDef(name, defs, doc, span) =>
      NamespaceDef(name, defs.map(rewrite), doc, span)

    case d: InterfaceDef   => d
    case d: DataDef        => d
    case d: RecordDef      => d
    case d: TypeDef        => d
    case d: EffectDef      => d

    case d: ExternType     => d
    case d: ExternDef      => d
    case d: ExternResource => d
    case d: ExternInterface => d
    case d: ExternInclude  => d
  }

  def rewrite(t: Stmt)(using C: Context): Stmt = visit(t) {
    case DefStmt(d, rest, span) =>
      DefStmt(rewrite(d), rewrite(rest), span)

    case ExprStmt(e, rest, span) =>
      ExprStmt(rewriteAsExpr(e), rewrite(rest), span)

    case Return(e, span) =>
      Return(rewriteAsExpr(e), span)

    case BlockStmt(b, span) =>
      BlockStmt(rewrite(b), span)
  }

  def rewrite(h: Handler)(using Context): Handler = visit(h) {
    case Handler(capability, impl, span) =>
      Handler(capability, rewrite(impl), span)
  }

  def rewrite(i: Implementation)(using Context): Implementation = visit(i) {
    case Implementation(interface, clauses, span) =>
      Implementation(interface, clauses.map(rewrite), span)
  }

  def rewrite(h: OpClause)(using Context): OpClause = visit(h) {
    case OpClause(id, tparams, vparams, bparams, ret, body, resume, span) =>
      OpClause(id, tparams, vparams, bparams, ret, rewrite(body), resume, span)
  }

  def rewrite(c: MatchClause)(using Context): MatchClause = visit(c) {
    case MatchClause(pattern, guards, body, span) =>
      MatchClause(pattern, guards.map(rewrite), rewrite(body), span)
  }

  def rewrite(g: MatchGuard)(using Context): MatchGuard = g match {
    case BooleanGuard(condition, span) => BooleanGuard(rewriteAsExpr(condition), span)
    case PatternGuard(scrutinee, pattern, span) => PatternGuard(rewriteAsExpr(scrutinee), pattern, span)
  }

  /**
   * Copies all annotations and position information from source to target
   */
  def visit[T <: Tree, R <: Tree](source: T)(block: T => R)(using C: Context): R = C.at(source) {
    val target = block(source)
    target.inheritPosition(source)
    C.copyAnnotations(source, target)
    target
  }

  def asBlock(receiver: Term)(using Context): Term =
    if (isBlockLike(receiver)) receiver else Unbox(receiver, receiver.span.synthesized)

  /**
   * Determines if a term is inherently a block (computation) based on its syntactic form & definition.
   *
   * Notes:
   * 1. [[RefBinder]] (VarBinder, RegBinder) are treated as values, not blocks,
   * even though they technically extend [[BlockSymbol]].  This is because mutable
   * variables hold values and are accessed like values.
   *
   * 2. [[BlockLiteral]] are skipped for the purposes of UFCS, see PR #1250
   */
  def isBlockLike(e: Term)(using C: Context): Boolean = e match {
    case v: Var => v.definition match {
      case _: symbols.RefBinder => false   // VarBinder, RegBinder - treated as values!
      case _: symbols.BlockSymbol => true  // Other block symbols (capabilities, functions, etc.)
      case _ => false                      // ValueSymbol
    }
    case _: Unbox => true
    case _: New => true
    case _: BlockLiteral => false // explicitly disallowed, see PR #1250
    case _ => false
  }
}
