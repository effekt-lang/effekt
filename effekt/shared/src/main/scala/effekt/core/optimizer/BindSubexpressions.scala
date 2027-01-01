package effekt
package core
package optimizer

import core.Bind.*

// Establishes a normal form in which every subexpression
// is explicitly named and aliasing (val x = y) is removed.
//
// let x = Cons(1, Cons(2, Cons(3, Nil())))
//
// ->
// let x1 = Nil()
// let x2 = Cons(3, x1)
// let x3 = Cons(2, x2)
// let x  = Cons(1, x3)
object BindSubexpressions {

  type Env = Map[Id, Id]
  def alias(from: Id, to: Id, env: Env): Env =
    env + (from -> env.getOrElse(to, to))

  def transform(m: ModuleDecl): ModuleDecl = m match {
    case ModuleDecl(path, includes, declarations, externs, definitions, exports) =>
      given Env = Map.empty
      ModuleDecl(path, includes, declarations, externs, transformToplevel(definitions), exports)
  }

  def transformToplevel(definitions: List[Toplevel])(using env: Env): List[Toplevel] =
    definitions.flatMap {
      case Toplevel.Def(id, block) => transform(block) match {
        case Bind(block, bindings) => bindings.map(Binding.toToplevel) :+ Toplevel.Def(id, block)

      }
      case Toplevel.Val(id, binding) => Toplevel.Val(id, transform(binding)) :: Nil
    }

  def transform(s: Stmt)(using env: Env): Stmt = s match {

    case Stmt.Def(id, block, body) => transform(block) match {
      case Bind(Block.BlockVar(x, _, _), bindings) =>
        Binding(bindings, transform(body)(using alias(id, x, env)))
      case Bind(other, bindings) =>
        Binding(bindings, Stmt.Def(id, other, transform(body)))
    }

    case Stmt.Let(id, cparams, binding, body) => transform(binding).outOf(cparams) match {
      case Bind(Expr.ValueVar(x, _), bindings) =>
        Binding(bindings, transform(body)(using alias(id, x, env)))
      case Bind(other, bindings) =>
        Binding(bindings, Stmt.Let(id, cparams, other, transform(body)))
    }

    case Stmt.ImpureApp(id, callee, targs, vargs, bargs, body) => delimit {
      for {
        vs <- transformExprs(vargs)
        bs <- transformBlocks(bargs)
      } yield Stmt.ImpureApp(id, transform(callee), targs.map(transform), vs, bs, transform(body))
    }

    case Stmt.App(callee, targs, vargs, bargs) => delimit {
      for {
        c <- transform(callee)
        vs <- transformExprs(vargs)
        bs <- transformBlocks(bargs)
      } yield Stmt.App(c, targs.map(transform), vs, bs)
    }

    case Stmt.Invoke(callee, method, methodTpe, targs, vargs, bargs) => delimit {
      for {
        c <- transform(callee)
        vs <- transformExprs(vargs)
        bs <- transformBlocks(bargs)
      } yield Stmt.Invoke(c, method, transform(methodTpe), targs.map(transform), vs, bs)
    }

    case Stmt.Return(exprs) => transformExprs(exprs).run { res => Stmt.Return(res) }
    case Stmt.Alloc(id, init, region, capt, body) => transform(init).run { v => Stmt.Alloc(id, v, transform(region), transform(capt), transform(body)) }
    case Stmt.Var(ref, init, capture, body) => transform(init).outOf(List(capture)).run { v => Stmt.Var(ref, v, transform(capture), transform(body)) }
    case Stmt.Get(id, tpe, ref, capt, body) => Stmt.Get(id, transform(tpe), transform(ref), transform(capt), transform(body))
    case Stmt.Put(ref, capt, value, body) => transform(value).run { v => Stmt.Put(transform(ref), transform(capt), v, transform(body)) }

    case Stmt.If(cond, thn, els) => transform(cond).run { c =>
      Stmt.If(c, transform(thn), transform(els))
    }
    case Stmt.Match(scrutinee, tpe, clauses, default) => transform(scrutinee).run { sc =>
      Stmt.Match(sc, tpe, clauses.map { case (tag, rhs) => (tag, transform(rhs)) }, default.map(transform))
    }

    // Congruences
    case Stmt.Region(body) => Stmt.Region(transform(body))
    case Stmt.Val(ids, binding, body) => Stmt.Val(ids, transform(binding), transform(body))
    case Stmt.Reset(body) => Stmt.Reset(transform(body))
    case Stmt.Shift(prompt, k, body) => Stmt.Shift(transform(prompt), k, transform(body))
    case Stmt.Resume(k, body) => Stmt.Resume(transform(k), transform(body))
    case Stmt.Hole(tpe, span) => Stmt.Hole(tpe.map(transform), span)
  }

  def transform(b: Block)(using Env): Bind[Block] = b match {
    case b: Block.BlockVar => pure(transform(b))
    case b: Block.BlockLit => pure(transform(b))
    case Block.New(impl) => pure(Block.New(transform(impl)))
    case Block.Unbox(pure) => transform(pure) { v => bind(Block.Unbox(v)) }
  }

  def transform(b: BlockLit)(using Env): BlockLit = b match {
    case BlockLit(tparams, cparams, vparams, bparams, body) =>
      BlockLit(tparams, cparams, vparams.map(transform), bparams.map(transform), transform(body))
  }

  def transform(b: BlockVar)(using Env): BlockVar = b match {
    case BlockVar(id, annotatedTpe, annotatedCapt) =>
      BlockVar(transform(id), transform(annotatedTpe), transform(annotatedCapt))
  }

  def transform(impl: Implementation)(using Env): Implementation = impl match {
    case Implementation(interface, operations) => Implementation(transform(interface).asInstanceOf, operations.map {
      case Operation(name, tparams, cparams, vparams, bparams, body) =>
        Operation(name, tparams, cparams, vparams.map(transform), bparams.map(transform), transform(body))
    })
  }

  def transform(p: ValueParam)(using Env): ValueParam = p match {
    case ValueParam(id, tpe) => ValueParam(id, transform(tpe))
  }
  def transform(p: BlockParam)(using Env): BlockParam = p match {
    case BlockParam(id, tpe, capt) => BlockParam(id, transform(tpe), transform(capt))
  }

  def transform(id: Id)(using env: Env): Id = env.getOrElse(id, id)

  def transform(e: Expr)(using Env): Bind[ValueVar | Literal] = e match {
    case Expr.ValueVar(id, tpe) => pure(ValueVar(transform(id), transform(tpe)))
    case Expr.Literal(value, tpe) => pure(Expr.Literal(value, transform(tpe)))

    case Expr.Make(data, tag, targs, vargs) => transformExprs(vargs) { vs =>
      bind(Expr.Make(data, tag, targs, vs))
    }
    case Expr.PureApp(f, targs, vargs) => for {
      vs <- transformExprs(vargs);
      res <- bind(Expr.PureApp(f, targs.map(transform), vs))
    } yield res
    case Expr.Box(block, capt) => transform(block) { b => bind(Expr.Box(b, transform(capt))) }
  }

  def transformExprs(es: List[Expr])(using Env): Bind[List[ValueVar | Literal]] = traverse(es)(transform)
  def transformBlocks(es: List[Block])(using Env): Bind[List[Block]] = traverse(es)(transform)

  // Types
  // -----
  // Types mention captures and captures might require renaming after dealiasing
  def transform(tpe: ValueType)(using Env): ValueType = tpe match {
    case ValueType.Var(name) => ValueType.Var(transform(name))
    case ValueType.Data(name, targs) => ValueType.Data(name, targs.map(transform))
    case ValueType.Boxed(tpe, capt) => ValueType.Boxed(transform(tpe), transform(capt))
  }
  def transform(tpe: BlockType)(using Env): BlockType = tpe match {
    case BlockType.Function(tparams, cparams, vparams, bparams, result) =>
      BlockType.Function(tparams, cparams, vparams.map(transform), bparams.map(transform), result.map(transform))
    case BlockType.Interface(name, targs) =>
      BlockType.Interface(name, targs.map(transform))
    case BlockType.Prompt(answer, capt) => BlockType.Prompt(answer.map(transform), transform(capt))
    case BlockType.Resume(result, resultCapt, answer, answerCapt) =>
      BlockType.Resume(result.map(transform), transform(resultCapt), answer.map(transform), transform(answerCapt))
  }
  def transform(captures: Captures)(using Env): Captures = captures.map(transform)
}
