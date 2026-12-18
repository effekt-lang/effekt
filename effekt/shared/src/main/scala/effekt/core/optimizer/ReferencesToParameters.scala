package effekt
package core
package optimizer

import scala.annotation.tailrec
import scala.collection.mutable

/**
 * Turns a local mutable reference that does not escape into an ordinary value:
 * the definitions that use it take its current value as an extra parameter
 * and return its new value as an extra result.
 *
 * A top-level definition that the reference is passed to is copied, and the copy takes and returns the value:
 *
 *   def f(x){r: Ref[S]} = s
 *   [[ var r = v; C[ f(a){r} ] ]]  =  def f'(x, state) = [[ s ]]; C'[ f'(a, state) ]
 */
object ReferencesToParameters {

  def transform(m: ModuleDecl): ModuleDecl = Eliminating(m).transformed

  /**
   * How a call to the top-level definition [[callee]] is given the state: which block parameter is the reference,
   * if any, and which ones are prompts whose answer carries the state.
   */
  private case class Passing(callee: Id, reference: Option[Int], carrying: Set[Int], state: ValueType)

  private class Eliminating(m: ModuleDecl) extends Tree.Rewrite {

    val definitions = mutable.Map.empty[Id, BlockLit]
    val copies = mutable.Map.empty[Passing, (Id, BlockType)]
    val generated = mutable.ListBuffer.empty[Toplevel]
    val passable = mutable.Set.empty[Passing]
    val impassable = mutable.Set.empty[Passing]

    m.definitions.foreach {
      case Toplevel.Def(id, block: BlockLit) => definitions(id) = block
      case _ => ()
    }

    def transformed: ModuleDecl = {
      val rewritten = m.definitions.map {
        case Toplevel.Def(id, block: BlockLit) =>
          val literal = rewrite(block)
          definitions(id) = literal
          Toplevel.Def(id, literal)
        case other => rewrite(other)
      }
      m.copy(definitions = rewritten ++ generated.toList)
    }

    override def rewrite(s: Stmt): Stmt = s match {
      case Stmt.Var(ref, init, capture, body) =>
        val rewrittenInit = rewrite(init)
        val rewrittenBody = rewrite(body)
        val using = uses(ref, rewrittenBody, Set.empty)
        val visited = mutable.Set.empty[Passing]
        if escapes(ref, using, rewrittenBody, rewrittenInit.tpe, visited) then Stmt.Var(ref, rewrittenInit, capture, rewrittenBody)
        else {
          passable ++= visited
          eliminate(ref, rewrittenInit, capture, using, rewrittenBody)
        }
      case other => super.rewrite(other)
    }

    /**
     * The local definitions, prompts and continuations in [[body]] that use the reference,
     * directly or through one that does.
     */
    private def uses(ref: Id, body: Stmt, carrying: Set[Id]): Set[Id] = {
      val dependencies = dependenciesIn(body)

      @tailrec def leastFixedPoint(uses: Set[Id]): Set[Id] = {
        val next = carrying ++ dependencies.collect {
          case (id, Dependency(free, handler)) if (free.contains(ref) || uses.exists(free.contains)) && handler.forall(uses.contains) => id
        }
        if next == uses then uses else leastFixedPoint(next)
      }

      leastFixedPoint(carrying)
    }

    /**
     * How the call `callee{bargs}` is given the state, if it can be: the reference is passed at most once,
     * a prompt that uses the reference carries the state, and nothing else passed uses the reference.
     */
    private def passing(ref: Id, uses: Set[Id], outside: Free, state: ValueType, callee: Id, bargs: List[Block]): Option[Passing] = {
      val indexed = bargs.zipWithIndex
      val references = indexed.collect { case (BlockVar(id, _, _), index) if id == ref => index }
      val carrying = indexed.collect { case (BlockVar(id, BlockType.Prompt(_), _), index) if uses.contains(id) => index }.toSet
      val others = indexed.filterNot { case (_, index) => references.contains(index) || carrying.contains(index) }
      val separate = others.forall {
        case (BlockVar(id, BlockType.Prompt(_), _), _) => outside.contains(id)
        case (argument, _) => !mentions(ref, uses, argument.free)
      }
      Option.when(references.size <= 1 && separate) { Passing(callee, references.headOption, carrying, state) }
    }

    /** The reference and the prompts carrying the state among the parameters of the definition that [[passing]] calls. */
    private def received(passing: Passing): (Id, Set[Id]) = {
      val bparams = definitions(passing.callee).bparams
      (passing.reference.map { index => bparams(index).id }.getOrElse(Id("state")), passing.carrying.map { index => bparams(index).id })
    }

    /** Whether the reference escapes from the definition that [[passing]] calls. A definition we are looking at does not let it escape. */
    private def escapes(passing: Passing, visited: mutable.Set[Passing]): Boolean =
      if passable.contains(passing) || visited.contains(passing) then false
      else if impassable.contains(passing) then true
      else {
        visited += passing
        val body = definitions(passing.callee).body
        val (reference, carrying) = received(passing)
        val escaped = escapes(reference, uses(reference, body, carrying), body, passing.state, visited)
        if escaped then impassable += passing
        escaped
      }

    /**
     * Whether the reference escapes from [[body]]: it, or one of the definitions that use it,
     * occurs other than in `get` and `put`, as the callee of a call, as a definition,
     * or as an argument to a top-level definition that does not let it escape either.
     * For example as an argument to a local definition, in a closure, or under a `reset`.
     */
    private def escapes(ref: Id, uses: Set[Id], body: Stmt, state: ValueType, visited: mutable.Set[Passing]): Boolean = {
      def mentioned(free: Free): Boolean = mentions(ref, uses, free)
      val outside = body.free

      def escaping(s: Stmt): Boolean = s match {
        case Stmt.Def(id, lit: BlockLit, rest) if uses.contains(id) => escaping(lit.body) || escaping(rest)
        case Stmt.Def(id, block, rest) => mentioned(block.free) || escaping(rest)
        case Stmt.Let(id, binding, rest) => mentioned(binding.free) || escaping(rest)
        case Stmt.ImpureApp(id, callee, targs, vargs, bargs, rest) =>
          mentioned(callee.free) || vargs.exists(v => mentioned(v.free)) || bargs.exists(b => mentioned(b.free)) || escaping(rest)
        case Stmt.Return(exprs) => exprs.exists(e => mentioned(e.free))
        case Stmt.Val(ids, binding, rest) => escaping(binding) || escaping(rest)
        case Stmt.App(BlockVar(id, _, _), targs, vargs, bargs) if uses.contains(id) =>
          vargs.exists(v => mentioned(v.free)) || bargs.exists(b => mentioned(b.free))
        case Stmt.App(BlockVar(callee, _, _), targs, vargs, bargs) if definitions.contains(callee) && bargs.exists(b => mentioned(b.free)) =>
          vargs.exists(v => mentioned(v.free)) || passing(ref, uses, outside, state, callee, bargs).forall { passing => escapes(passing, visited) }
        case Stmt.If(cond, thn, els) => mentioned(cond.free) || escaping(thn) || escaping(els)
        case Stmt.Match(scrutinee, tpe, clauses, default) =>
          mentioned(scrutinee.free) || clauses.exists { case (_, lit) => escaping(lit.body) } || default.exists(escaping)
        case Stmt.Var(other, init, capture, rest) => mentioned(init.free) || escaping(rest)
        case Stmt.Alloc(id, init, region, rest) => mentioned(init.free) || escaping(rest)
        case Stmt.Get(id, tpe, other, capt, rest) => escaping(rest)
        case Stmt.Put(other, capt, value, rest) => mentioned(value.free) || escaping(rest)
        case Stmt.Hole(_, _) => false
        case Stmt.Reset(BlockLit(_, _, _, List(BlockParam(prompt, _, _)), body)) if uses.contains(prompt) => escaping(body)
        case Stmt.Shift(BlockVar(prompt, _, _), _, body) if uses.contains(prompt) => escaping(body)
        case Stmt.Resume(BlockVar(k, _, _), body) if uses.contains(k) => escaping(body)
        case shift @ Stmt.Shift(prompt, BlockParam(k, BlockType.Resume(result, _), _), _) if mentioned(shift.free) =>
          val captured = StaticResumptions.Shift(shift, k, result)
          !outside.contains(prompt.id) || !captured.resumesOnly ||
            mentioned(captured.replaceResumptions { _ => Stmt.Return(Nil) }.free) ||
            resumed(k, shift.body).exists(escaping)
        case other => mentioned(other.free)
      }

      escaping(body)
    }

    /** Replaces `var ref = init; body` by passing the current value of the reference to the definitions that use it. */
    private def eliminate(ref: Id, init: Expr, capture: Id, uses: Set[Id], body: Stmt): Stmt = {
      val stateType = init.tpe
      val initial = Id(ref)
      val transformation = Transformation(ref, stateType, uses, body.free)
      val transformed = Stmt.Let(initial, init,
        transformation.dropState(transformation.go(body, ValueVar(initial, stateType)), body.tpe))
      RemoveCapture(capture).rewrite(transformed)
    }

    /**
     * The copy of the definition that [[passing]] calls, which takes the state as an extra parameter
     * and returns it as an extra result.
     */
    private def copied(passing: Passing): (Id, BlockType) = copies.getOrElse(passing, {
      val BlockLit(tparams, cparams, vparams, bparams, body) = definitions(passing.callee)
      val (reference, carrying) = received(passing)
      val state = ValueParam(Id(reference), passing.state)
      val kept = (cparams zip bparams).zipWithIndex.collect {
        case ((capture, BlockParam(id, BlockType.Prompt(answer), capt)), index) if passing.carrying.contains(index) =>
          (capture, BlockParam(id, BlockType.Prompt(answer :+ passing.state), capt))
        case (parameter, index) if !passing.reference.contains(index) => parameter
      }
      val keptCaptures = kept.map { case (capture, _) => capture }
      val keptBlocks = kept.map { case (_, parameter) => parameter }
      val id = Id(passing.callee)
      val tpe = BlockType.Function(tparams, keptCaptures, vparams.map(_.tpe) :+ passing.state, keptBlocks.map(_.tpe), body.tpe :+ passing.state)
      copies(passing) = (id, tpe)
      val transformation = Transformation(reference, passing.state, uses(reference, body, carrying), body.free)
      val threaded = transformation.go(body, ValueVar(state.id, passing.state))
      val cleaned = passing.reference.map { index => RemoveCapture(cparams(index)).rewrite(threaded) }.getOrElse(threaded)
      val copy: BlockLit = BlockLit(tparams, keptCaptures, vparams :+ state, keptBlocks, cleaned)
      val (literal, _) = Renamer.rename(copy)
      definitions(id) = literal
      generated += Toplevel.Def(id, literal)
      (id, tpe)
    })

    /** The statements [[k]] is resumed with in [[body]]. */
    private def resumed(k: Id, body: Stmt): List[Stmt] = {
      object query extends Tree.Query[Unit, List[Stmt]] {
        def empty = Nil
        def combine = _ ++ _
        override def stmt(using Unit) = {
          case Stmt.Resume(BlockVar(id, _, _), resumed) if id == k => List(resumed)
        }
      }
      query.query(body)(using ())
    }

    /** Whether [[free]] contains the reference or one of the definitions that use it. */
    private def mentions(ref: Id, uses: Set[Id], free: Free): Boolean =
      free.contains(ref) || uses.exists(free.contains)

    /**
     * What a local definition, prompt or continuation refers to: a definition and a prompt their
     * body, a continuation the prompt it is captured up to. One bound in the handler of a shift
     * only uses the reference if the continuation of that shift does.
     */
    private case class Dependency(free: Set[Id], handler: Option[Id])

    private def dependenciesIn(s: Stmt): Map[Id, Dependency] = {
      object collector extends Tree.Query[Option[Id], Map[Id, Dependency]] {
        def empty = Map.empty
        def combine = _ ++ _
        override def stmt(using handler: Option[Id]) = {
          case Stmt.Def(id, lit: BlockLit, body) => Map(id -> Dependency(lit.free.freeIds, handler)) ++ query(lit) ++ query(body)
          case Stmt.Reset(lit @ BlockLit(_, _, _, List(BlockParam(prompt, _, _)), body)) => Map(prompt -> Dependency(lit.free.freeIds, handler)) ++ query(body)
          case Stmt.Shift(BlockVar(prompt, _, _), BlockParam(k, _, _), body) => Map(k -> Dependency(Set(prompt), handler)) ++ query(body)(using Some(k))
          case Stmt.Resume(_, body) => query(body)(using None)
        }
      }
      collector.query(s)(using None)
    }

    /** Removes the capture of the eliminated reference from all capture sets. */
    private class RemoveCapture(capture: Id) extends Tree.Rewrite {
      override def rewrite(capt: Captures): Captures = capt - capture
    }

    /** Passes the current value of the reference explicitly; every transformed statement returns it as an extra result. */
    private case class Transformation(ref: Id, stateType: ValueType, uses: Set[Id], outside: Free) {

      /** The type of a definition that uses the reference, with the state as extra parameter and extra result. */
      def extended(callee: BlockVar): BlockVar = callee match {
        case BlockVar(id, BlockType.Function(tparams, cparams, vparams, bparams, result), capt) =>
          BlockVar(id, BlockType.Function(tparams, cparams, vparams :+ stateType, bparams, result :+ stateType), capt)
        case _ => sys error "Local definition without function type"
      }

      /** `val r = s; return r, current` for a statement that does not return the state itself. */
      def andReturn(s: Stmt, current: Expr): Stmt = {
        val results = s.tpe.map { _ => Id("r") }
        Stmt.Val(results, s, Stmt.Return((results zip s.tpe).map(ValueVar.apply) :+ current))
      }

      /** `val r, state = s; return r` where [[tpe]] are the types of `r`. */
      def dropState(s: Stmt, tpe: List[ValueType]): Stmt = {
        val results = tpe.map { _ => Id("r") }
        Stmt.Val(results :+ Id(ref), s, Stmt.Return((results zip tpe).map(ValueVar.apply)))
      }

      /** Transforms [[s]] where [[current]] holds the current value of the reference. */
      def go(s: Stmt, current: Expr): Stmt = s match {
        case Stmt.Def(id, BlockLit(tparams, cparams, vparams, bparams, body), rest) if uses.contains(id) =>
          val param = ValueParam(Id(ref), stateType)
          val lit = BlockLit(tparams, cparams, vparams :+ param, bparams, go(body, ValueVar(param.id, stateType)))
          Stmt.Def(id, lit, go(rest, current))
        case Stmt.Def(id, block, rest) => Stmt.Def(id, block, go(rest, current))
        case Stmt.Let(id, binding, rest) => Stmt.Let(id, binding, go(rest, current))
        case Stmt.ImpureApp(id, callee, targs, vargs, bargs, rest) =>
          Stmt.ImpureApp(id, callee, targs, vargs, bargs, go(rest, current))
        case Stmt.Return(exprs) => Stmt.Return(exprs :+ current)
        case Stmt.Val(ids, binding, rest) if mentions(ref, uses, binding.free) =>
          val next = Id(ref)
          Stmt.Val(ids :+ next, go(binding, current), go(rest, ValueVar(next, stateType)))
        case Stmt.Val(ids, binding, rest) => Stmt.Val(ids, binding, go(rest, current))
        case Stmt.App(callee @ BlockVar(id, _, _), targs, vargs, bargs) if uses.contains(id) =>
          Stmt.App(extended(callee), targs, vargs :+ current, bargs)
        case Stmt.App(BlockVar(callee, _, capt), targs, vargs, bargs) if definitions.contains(callee) && bargs.exists(b => mentions(ref, uses, b.free)) =>
          passing(ref, uses, outside, stateType, callee, bargs) match {
            case Some(passing) =>
              val (copy, tpe) = copied(passing)
              val kept = bargs.zipWithIndex.collect {
                case (BlockVar(prompt, BlockType.Prompt(answer), promptCapt), index) if passing.carrying.contains(index) =>
                  BlockVar(prompt, BlockType.Prompt(answer :+ stateType), promptCapt)
                case (argument, index) if !passing.reference.contains(index) => argument
              }
              Stmt.App(BlockVar(copy, tpe, capt), targs, vargs :+ current, kept)
            case None => andReturn(s, current)
          }
        case Stmt.If(cond, thn, els) => Stmt.If(cond, go(thn, current), go(els, current))
        case Stmt.Match(scrutinee, tpe, clauses, default) =>
          Stmt.Match(scrutinee, tpe :+ stateType,
            clauses.map { case (id, lit) => (id, lit.copy(body = go(lit.body, current))) },
            default.map(go(_, current)))
        case Stmt.Var(other, init, capture, rest) => Stmt.Var(other, init, capture, go(rest, current))
        case Stmt.Alloc(id, init, region, rest) => Stmt.Alloc(id, init, region, go(rest, current))
        case Stmt.Get(id, tpe, other, capt, rest) if other == ref => Stmt.Let(id, current, go(rest, current))
        case Stmt.Get(id, tpe, other, capt, rest) => Stmt.Get(id, tpe, other, capt, go(rest, current))
        case Stmt.Put(other, capt, value, rest) if other == ref =>
          val next = Id(ref)
          Stmt.Let(next, value, go(rest, ValueVar(next, stateType)))
        case Stmt.Put(other, capt, value, rest) => Stmt.Put(other, capt, value, go(rest, current))
        case Stmt.Hole(tpe, span) => Stmt.Hole(tpe :+ stateType, span)
        case Stmt.Reset(BlockLit(tparams, cparams, vparams, List(BlockParam(prompt, BlockType.Prompt(answer), capt)), body)) if uses.contains(prompt) =>
          Stmt.Reset(BlockLit(tparams, cparams, vparams, List(BlockParam(prompt, BlockType.Prompt(answer :+ stateType), capt)), go(body, current)))
        case Stmt.Shift(BlockVar(prompt, BlockType.Prompt(answer), promptCapt), BlockParam(k, BlockType.Resume(result, _), capt), body) if uses.contains(prompt) =>
          Stmt.Shift(BlockVar(prompt, BlockType.Prompt(answer :+ stateType), promptCapt),
            BlockParam(k, BlockType.Resume(result :+ stateType, answer :+ stateType), capt), go(body, current))
        case Stmt.Resume(BlockVar(k, BlockType.Resume(result, answer), capt), body) if uses.contains(k) =>
          Stmt.Resume(BlockVar(k, BlockType.Resume(result :+ stateType, answer :+ stateType), capt), go(body, current))
        case shift @ Stmt.Shift(prompt, BlockParam(k, BlockType.Resume(result, answer), capt), _) if mentions(ref, uses, shift.free) =>
          val retyped = BlockParam(k, BlockType.Resume(result :+ stateType, answer), capt)
          Stmt.Shift(prompt, retyped, StaticResumptions.Shift(shift, k, result).replaceResumptions { resumed =>
            Stmt.Resume(BlockVar(k, retyped.tpe, retyped.capt), go(resumed, current))
          })
        case other => andReturn(other, current)
      }
    }
  }
}
