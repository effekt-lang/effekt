package effekt
package core
package optimizer

import scala.annotation.tailrec

/**
 * Removes the parameters that a definition does not use, together with what is passed for them:
 *
 *   [[ def f(x, y){g} = s; C[ f(a, b){h} ] ]]  =  def f(x) = [[ s ]]; C[ f(a) ]    if `y` and `g` do not occur in `s`
 *
 * Only for definitions that are called wherever they occur.
 *
 * A parameter is used when it occurs other than as an argument for a parameter of such a definition,
 * or as an argument for one that is used. So a parameter that recursive definitions only pass around is removed.
 */
object UnusedParameters {

  case class Used(values: List[Boolean], blocks: List[Boolean])

  def remove(m: ModuleDecl): ModuleDecl = {
    object defining extends Tree.Query[Unit, Map[Id, BlockLit]] {
      def empty = Map.empty
      def combine = _ ++ _
      override def stmt(using Unit) = {
        case Stmt.Def(id, block: BlockLit, rest) => Map(id -> block) ++ query(block) ++ query(rest)
      }
      override def toplevel(using Unit) = {
        case Toplevel.Def(id, block: BlockLit) => Map(id -> block) ++ query(block)
      }
    }

    object passing extends Tree.Query[Unit, Set[Id]] {
      def empty = Set.empty
      def combine = _ ++ _
      override def stmt(using Unit) = {
        case Stmt.App(BlockVar(_, _, _), _, vargs, bargs) => all(vargs, query) ++ all(bargs, query)
      }
      override def block(using Unit) = {
        case BlockVar(id, _, _) => Set(id)
      }
    }
    val passed = passing.query(m)(using ())

    val called = defining.query(m)(using ()).filter { case (id, _) => !passed.contains(id) }

    object flowing extends Tree.Query[Unit, List[(Id, Id)]] {
      def empty = Nil
      def combine = _ ++ _
      override def stmt(using Unit) = {
        case Stmt.App(BlockVar(callee, _, _), _, vargs, bargs) if called.contains(callee) =>
          val BlockLit(_, _, vparams, bparams, _) = called(callee)
          (vargs zip vparams).collect { case (ValueVar(argument, _), parameter) => argument -> parameter.id } ++
            (bargs zip bparams).collect { case (BlockVar(argument, _, _), parameter) => argument -> parameter.id } ++
            all(vargs, query) ++ all(bargs, query)
      }
    }
    val flows = flowing.query(m)(using ())

    object forgetting extends Tree.Rewrite {
      override def rewrite(s: Stmt): Stmt = s match {
        case Stmt.App(callee @ BlockVar(id, _, _), targs, vargs, bargs) if called.contains(id) =>
          Stmt.App(callee, targs,
            vargs.flatMap { case ValueVar(_, _) => None; case other => Some(rewrite(other)) },
            bargs.flatMap { case BlockVar(_, _, _) => None; case other => Some(rewrite(other)) })
        case other => super.rewrite(other)
      }
    }
    val occurring = called.values.flatMap { case BlockLit(_, _, vparams, bparams, body) =>
      val free = forgetting.rewrite(body).free
      (vparams.map(_.id) ++ bparams.map(_.id)).filter(free.contains)
    }.toSet

    @tailrec def reaching(needed: Set[Id]): Set[Id] = {
      val next = needed ++ flows.collect { case (argument, parameter) if needed.contains(parameter) => argument }
      if next == needed then needed else reaching(next)
    }
    val needed = reaching(occurring)

    val used = called.map { case (id, BlockLit(_, _, vparams, bparams, _)) =>
      id -> Used(vparams.map { parameter => needed.contains(parameter.id) }, bparams.map { parameter => needed.contains(parameter.id) })
    }.filter { case (_, Used(values, blocks)) => values.contains(false) || blocks.contains(false) }

    def select[A](used: List[Boolean], all: List[A]): List[A] = (used zip all).collect { case (true, kept) => kept }

    object removing extends Tree.Rewrite {
      def definition(id: Id, block: BlockLit): BlockLit = block match {
        case BlockLit(tparams, cparams, vparams, bparams, body) if used.contains(id) =>
          val Used(values, blocks) = used(id)
          BlockLit(tparams, select(blocks, cparams), select(values, vparams), select(blocks, bparams), rewrite(body))
        case other => rewrite(other)
      }
      override def rewrite(d: Toplevel): Toplevel = d match {
        case Toplevel.Def(id, block: BlockLit) => Toplevel.Def(id, definition(id, block))
        case other => super.rewrite(other)
      }
      override def rewrite(s: Stmt): Stmt = s match {
        case Stmt.Def(id, block: BlockLit, rest) => Stmt.Def(id, definition(id, block), rewrite(rest))
        case Stmt.App(BlockVar(id, BlockType.Function(tparams, cparams, vparams, bparams, result), capt), targs, vargs, bargs) if used.contains(id) =>
          val Used(values, blocks) = used(id)
          val tpe = BlockType.Function(tparams, select(blocks, cparams), select(values, vparams), select(blocks, bparams), result)
          Stmt.App(BlockVar(id, tpe, capt), targs, select(values, vargs).map(rewrite), select(blocks, bargs).map(rewrite))
        case other => super.rewrite(other)
      }
    }
    removing.rewrite(m)
  }
}
