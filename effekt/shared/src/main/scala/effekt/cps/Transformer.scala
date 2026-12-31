package effekt
package cps

import core.Id
import symbols.builtins.TState

case class TransformationContext(values: Map[Id, Expr], blocks: Map[Id, Block]) {
  def lookupValue(id: Id): Expr = values.getOrElse(id, ValueVar(id))
  def lookupBlock(id: Id): Block = blocks.getOrElse(id, BlockVar(id))
  def bind(id: Id, value: Expr): TransformationContext = copy(values = values + (id -> value))
  def bind(id: Id, block: Block): TransformationContext = copy(blocks = blocks + (id -> block))
}

def binding[R](id: Id, value: Expr)(body: TransformationContext ?=> R)(using C: TransformationContext): R =
  body(using C.bind(id, value))

def binding[R](id: Id, block: Block)(body: TransformationContext ?=> R)(using C: TransformationContext): R =
  body(using C.bind(id, block))

def bindings[R](ids: List[Id], values: List[Expr])(body: TransformationContext ?=> R)(using C: TransformationContext): R =
  body(using (ids zip values).foldLeft(C) { case (c, (id, value)) => c.bind(id, value) })


object Transformer {

  def transform(module: core.ModuleDecl): ModuleDecl = core.ExternSplices.specialize(module, core.Type.spliceName) match {
    case core.ModuleDecl(path, includes, declarations, externs, definitions, exports) =>
      given TransformationContext(Map.empty, Map.empty)
      ModuleDecl(path, includes, declarations, externs.map(transform), definitions.map(transformToplevel), exports)
  }

  def transformToplevel(definition: core.Toplevel)(using TransformationContext): ToplevelDefinition = definition match {
    case core.Toplevel.Def(id, block) => ToplevelDefinition.Def(id, transform(block))
    case core.Toplevel.Val(id, stmt) =>
      val ks = Id("ks")
      val k = Id("k")
      ToplevelDefinition.Val(id, ks, k, transform(stmt, ks, Continuation.Dynamic(k)))
  }

  def transform(extern: core.Extern)(using TransformationContext): Extern = extern match {
    case core.Extern.Def(id, qualifiedSignature, tparams, cparams, vparams, bparams, ret, annotatedCapture, body) =>
      Extern.Def(id, vparams.map(_.id), bparams.map(_.id), annotatedCapture.contains(symbols.builtins.AsyncCapability.capture), transform(body))
    case core.Extern.Include(featureFlag, contents) => Extern.Include(featureFlag, contents)
    case core.Extern.Data(id, tparams, body) =>
      val tBody = body match {
        case core.ExternBody.StringExternBody(ff, Template(strings, args)) =>
          ExternBody.StringExternBody(ff, Template(strings, args.map { absurd => absurd }))
        case core.ExternBody.Unsupported(missing) => ExternBody.Unsupported(missing)
      }
      Extern.Data(id, tparams, tBody)
    case core.Extern.Interface(id, tparams, body) =>
      val tBody = body match {
        case core.ExternBody.StringExternBody(ff, Template(strings, args)) =>
          ExternBody.StringExternBody(ff, Template(strings, args.map { absurd => absurd }))
        case core.ExternBody.Unsupported(missing) => ExternBody.Unsupported(missing)
      }
      Extern.Interface(id, tparams, tBody)
  }

  def transform(externBody: core.ExternBody[core.ExternSplice])(using TransformationContext): ExternBody[Expr] = externBody match {
    case core.ExternBody.StringExternBody(featureFlag, template) =>
      ExternBody.StringExternBody(featureFlag, template.inline {
        case core.ExternSplice.Value(e) => Right(transform(e))
        case core.ExternSplice.TypeArg(t) => Left(core.Type.spliceName(t))
      })
    case core.ExternBody.Unsupported(missing) => ExternBody.Unsupported(missing)
  }

  def transform(stmt: core.Stmt, ks: Id, k: Continuation)(using C: TransformationContext): Stmt = stmt match {

    // dealiasing
    case core.Stmt.Def(id, core.BlockVar(x, _, _), body) =>
      binding(id, C.lookupBlock(x)) { transform(body, ks, k) }

    case core.Stmt.Def(id, block, body) =>
      LetDef(id, transform(block), transform(body, ks, k))

    // dealiasing
    case core.Stmt.Let(id, _, core.Expr.ValueVar(x, _), body) =>
      binding(id, C.lookupValue(x)) { transform(body, ks, k) }

    case core.Stmt.ImpureApp(id, b, targs, vargs, bargs, body) =>
      transform(b) match {
        case Block.BlockVar(f) =>
          ImpureApp(id, f, vargs.map(transform), bargs.map(transform),
            transform(body, ks, k))
        case _ => sys error "Should not happen"
      }

    case core.Stmt.Let(id, _, pure: core.Expr, body) =>
      LetExpr(id, transform(pure), transform(body, ks, k))

    case core.Stmt.Return(values) =>
      k(values.map(transform), ks)

    case core.Stmt.Val(ids, rhs, body) =>
      transform(rhs, ks, Continuation.Static(ids) { (values, ks) =>
        bindings(ids, values) { transform(body, ks, k) }
      })

    case core.Stmt.App(callee, targs, vargs, bargs) =>
      App(transform(callee), vargs.map(transform), bargs.map(transform), MetaCont(ks), k.reifyAt(stmt.tpe))

    case core.Stmt.Invoke(callee, method, tpe, targs, vargs, bargs) =>
      Invoke(transform(callee), method, vargs.map(transform), bargs.map(transform), MetaCont(ks), k.reifyAt(stmt.tpe))

    case core.Stmt.If(cond, thn, els) =>
      withJoinpoint(k) { k2 =>
        If(transform(cond), transform(thn, ks, k2), transform(els, ks, k2))
      }

    case core.Stmt.Match(scrutinee, tpe, List((id, rhs)), None) =>
      Match(
        transform(scrutinee),
        List((id, transformClause(rhs, ks, k))), None)

    case core.Stmt.Match(scrutinee, tpe, clauses, default) =>
      withJoinpoint(k) { k =>
        Match(
          transform(scrutinee),
          clauses.map { case (id, rhs) => (id, transformClause(rhs, ks, k)) },
          default.map(transform(_, ks, k)))
      }

    case core.Stmt.Reset(core.Block.BlockLit(_, _, _, prompt :: Nil, body)) =>
      val ks2 = Id("ks")
      val k2 = Id("k")
      Reset(Block.BlockLit(Nil, List(prompt.id), ks2, k2, transform(body, ks2, Continuation.Dynamic(k2))),
        stmt.tpe.size, MetaCont(ks), k.reify)

    case core.Stmt.Reset(body) => sys error "Shouldn't happen"

    // Only unidirectional, yet
    // core.Block.BlockLit(tparams, cparams, vparams, List(resume), body)
    case core.Stmt.Shift(prompt, resume, body) =>
      val ks2 = Id("ks")
      val k2 = Id("k")

      val translatedBody: BlockLit = BlockLit(Nil, List(resume.id), ks2, k2,
        transform(body, ks2, Continuation.Dynamic(k2)))

      Shift(prompt.id, translatedBody, MetaCont(ks), k.reifyAt(stmt.tpe))

    case core.Stmt.Resume(cont, body) =>
      val ks2 = Id("ks")
      val k2 = Id("k")
      Resume(cont.id, Block.BlockLit(Nil, Nil, ks2, k2, transform(body, ks2, Continuation.Dynamic(k2))),
        MetaCont(ks), k.reifyAt(stmt.tpe))

    case core.Stmt.Hole(tpe, span) => Hole(span)

    case core.Stmt.Region(core.Block.BlockLit(_, _, _, List(region), body)) =>
      cps.Region(region.id, MetaCont(ks),
        transform(body, ks,
          Continuation.Static(stmt.tpe.map { _ => Id("tmp") }) { (xs, ks) =>
            Dealloc(region.id, k(xs, ks))
          }))

    case core.Stmt.Region(_) => sys error "Shouldn't happen"

    case core.Stmt.Alloc(id, init, region, capt, body) =>
      cps.Alloc(id, transform(init), region, transform(body, ks, k))

    case core.Stmt.Var(id, init, capture, body) =>
      cps.Var(id, transform(init), MetaCont(ks),
        transform(body, ks,
          Continuation.Static(stmt.tpe.map { _ => Id("tmp") }) { (xs, ks) =>
            Dealloc(id, k(xs, ks))
          }))

    case core.Stmt.Get(id, tpe, ref, capt, body) =>
      cps.Get(ref, id, transform(body, ks, k))

    case core.Stmt.Put(ref, capt, value, body) =>
      cps.Put(ref, transform(value), transform(body, ks, k))
  }

  def transformClause(clause: core.Block.BlockLit, ks: Id, k: Continuation)(using C: TransformationContext): Clause =
    clause match {
      case core.Block.BlockLit(tparams, cparams, vparams, bparams, body) =>
        Clause(vparams.map(_.id), transform(body, ks, k))
    }

  def transform(impl: core.Implementation)(using C: TransformationContext): Implementation =
    Implementation(impl.interface, impl.operations.map(transform))

  def transform(op: core.Operation)(using C: TransformationContext): Operation =
    op match {
      case core.Operation(name, tparams, cparams, vparams, bparams, body) =>
        val ks = Id("ks")
        val k = Id("k")
        Operation(name, vparams.map(_.id), bparams.map(_.id), ks, k,
          transform(body, ks, Continuation.Dynamic(k)))
    }

  def transform(pure: core.Expr)(using C: TransformationContext): Expr = pure match {
    case core.Expr.ValueVar(id, annotatedType) => C.lookupValue(id)
    case core.Expr.Literal(value, annotatedType) => Literal(value, annotatedType)
    case core.Expr.PureApp(b, targs, vargs) => transform(b) match {
      case Block.BlockVar(id) => PureApp(id, vargs.map(transform))
      case _ => sys error "Should not happen"
    }
    case core.Expr.Make(data, tag, targs, vargs) => Make(data, tag, vargs.map(transform))
    case core.Expr.Box(b, annotatedCapture) => Box(transform(b))
  }

  def transformBlockLit(b: core.BlockLit)(using TransformationContext): BlockLit = b match {
    case core.Block.BlockLit(tparams, cparams, vparams, bparams, body) =>
      val ks = Id("ks")
      val k = Id("k")
      BlockLit(vparams.map { p => p.id }, bparams.map { p => p.id }, ks, k, transform(body, ks, Continuation.Dynamic(k)))
  }

  def transform(block: core.Block)(using C: TransformationContext): Block = block match {
    case core.Block.BlockVar(id, annotatedTpe, annotatedCapt) => C.lookupBlock(id)
    case b @ core.Block.BlockLit(tparams, cparams, vparams, bparams, body) => transformBlockLit(b)
    case core.Block.Unbox(pure) => Unbox(transform(pure))
    case core.Block.New(impl) => New(transform(impl))
  }
}

def withJoinpoint(k: Continuation)(body: Continuation => Stmt): Stmt = k match {
  case k : Continuation.Dynamic => body(k)
  case k : Continuation.Static =>
    val name = core.Id("k")
    val reified = k.reify.asInstanceOf[Cont.ContLam]

    // do not create a joinpoint for continuations roughly of the size of a return cont...
    if reified.body.size <= 5 then
      body(k)
    else
      LetCont(name, reified.asInstanceOf, body(Continuation.Dynamic(name)))
}

enum Continuation {
  case Dynamic(id: Id) // in ml this is an arbitrary term, why?
  case Static(hints: List[Id], k: (List[Expr], Id) => Stmt)

  def apply(args: List[Expr], ks: Id): Stmt = this match {
    case Continuation.Dynamic(id) => Jump(id, args, MetaCont(ks))
    case Continuation.Static(hints, k) => k(args, ks)
  }
  def reify: Cont =
    this match {
      case c : Continuation.Dynamic => cps.Cont.ContVar(c.id)
      case Continuation.Static(hints, k) =>
        val params = hints.map(Id(_))
        val ks = Id("ks")
        cps.Cont.ContLam(params, ks, k(params.map(Expr.ValueVar.apply), ks))
    }

  def reifyAt(tpe: List[core.ValueType]): Cont =
    if (tpe.contains(core.Type.TBottom)) Cont.Abort else reify
}
object Continuation {
  def Static(hints: List[Id])(k: (List[Expr], Id) => Stmt): Continuation.Static = Continuation.Static(hints, k)
}
