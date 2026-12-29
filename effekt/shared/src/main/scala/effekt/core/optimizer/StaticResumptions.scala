package effekt
package core
package optimizer

import scala.annotation.tailrec

/** What the passes that remove control have in common: where a statement ends, and how a shift uses its continuation. */
object StaticResumptions {

  /**
   * Whether [[k]] escapes in [[stmt]]: it, or a local definition closing over it, occurs other than as
   * the callee of a call, or in a block that is not bound by a definition.
   */
  def escapes(k: Id, stmt: Stmt): Boolean = {
    object definitions extends Tree.Query[Unit, Map[Id, Block]] {
      def empty = Map.empty
      def combine = _ ++ _
      override def stmt(using Unit) = {
        case Stmt.Def(id, block, rest) => Map(id -> block) ++ query(block) ++ query(rest)
      }
    }
    val defined = definitions.query(stmt)(using ())

    @tailrec def closing(over: Set[Id]): Set[Id] = {
      val next = over ++ defined.collect { case (id, block) if block.free.freeIds.exists(over) => id }
      if next == over then over else closing(next)
    }
    val closed = closing(Set(k))

    object escaping extends Tree.Query[Unit, Boolean] {
      def empty = false
      def combine = _ || _
      override def stmt(using Unit) = {
        case Stmt.Def(id, BlockLit(_, _, _, _, body), rest) => query(body) || query(rest)
        case Stmt.App(Block.BlockVar(f, _, _), _, vargs, bargs) => all(vargs, query) || all(bargs, query)
        case Stmt.Resume(Block.BlockVar(_, _, _), resumed) => query(resumed)
        case Stmt.Reset(BlockLit(_, _, _, _, body)) => query(body)
        case Stmt.Region(BlockLit(_, _, _, _, body)) => query(body)
      }
      override def block(using Unit) = {
        case Block.BlockVar(id, _, _) => closed.contains(id)
        case block: BlockLit => block.free.freeIds.exists(closed)
        case block: Block.New => block.free.freeIds.exists(closed)
      }
      override def clause(using Unit) = {
        case (tag, block) => query(block.body)
      }
    }
    escaping.query(stmt)(using ())
  }

  /** A `Stmt.Shift` + what we need here: the resumption `k` it binds, the `result` values that `k` resumes with, and the body that uses it. */
  case class Shift(stmt: Stmt.Shift, k: Id, result: List[ValueType]) {
    def body: Stmt = stmt.body

    /** `resume(k){s}` */
    object Resume {
      def unapply(stmt: Stmt): Option[Stmt] = stmt match {
        case Stmt.Resume(k2, resumed) if k2.id == k => Some(resumed)
        case _ => None
      }
    }

    /** [[ resume(k){s} ]] = by(s), everywhere in the body */
    def replaceResumptions(by: Stmt => Stmt): Stmt = {
      object replace extends Tree.Rewrite {
        override def rewrite(stmt: Stmt): Stmt = stmt match {
          case Resume(resumed) => by(rewrite(resumed))
          case other => super.rewrite(other)
        }
      }
      replace.rewrite(body)
    }

    /** Whether `k` occurs only as `resume(k){...}`. */
    def resumesOnly: Boolean = {
      object query extends Tree.Query[Unit, Boolean] {
        def empty = true
        def combine = _ && _
        override def stmt(using Unit) = {
          // the shift's own mention of `k` is the use we allow; what it resumes with is not
          case Resume(resumed) => this.query(resumed)
        }
        override def block(using Unit) = {
          case Block.BlockVar(id, _, _) => id != k
        }
      }
      query.query(body)(using ())
    }
  }

  /**
   * A statement that pushes exactly one frame, which the answer pops: a `var` or a `region`.
   *
   * @param before what it evaluates before its body
   */
  private case class Frame(before: Free, body: Stmt)
  private object Frame {
    def unapply(stmt: Stmt): Option[Frame] = stmt match {
      case Stmt.Var(ref, init, capture, body) => Some(Frame(init.free, body))
      case Stmt.Region(BlockLit(_, _, _, _, body)) => Some(Frame(Free.empty, body))
      case _ => None
    }
  }

  /**
   * Stores a [[rewrite]] function that will get applied to all tail positions of a given (partially applied) statement.
   * (thus being somewhat `lens`-ey)
   *
   * @param before what is evaluated before them, so an occurrence there is not in tail position
   */
  case class TailPositions(rewrite: (Stmt => Stmt) => Stmt, before: Free) {
    def tails: List[Stmt] = {
      var found: List[Stmt] = Nil
      rewrite { child => found = child :: found; child }
      found.reverse
    }
    def forall(p: Stmt => Boolean): Boolean = tails.forall(p)
  }

  /**
   * A statement stands in tail position when nothing is pushed on the stack on the way to it: bindings,
   * `if` and `match` push nothing, nor does a call to a block only ever tail-called. A [[Frame]]
   * pushes, so it ends tail position; a caller that may look through one says so itself.
   */
  def tailPositions(stmt: Stmt): Option[TailPositions] = stmt match {
    // a block that is only ever tail-called adds no frame ~> its own tail positions are tail positions here (and so is every call to it)
    case Stmt.Def(id, BlockLit(tps, cps, vps, bps, inner), body)
      if tailCalledOnly(id, body) && tailCalledOnly(id, inner) =>
        Some(TailPositions(f => Stmt.Def(id, BlockLit(tps, cps, vps, bps, f(inner)), f(body)), Free.empty))

    case Stmt.Val(ids, binding, body) =>
      Some(TailPositions(f => Stmt.Val(ids, binding, f(body)), binding.free))
    case Stmt.Let(id, binding, body) =>
      Some(TailPositions(f => Stmt.Let(id, binding, f(body)), binding.free))
    case Stmt.ImpureApp(id, callee, targs, vargs, bargs, body) =>
      val arguments = (vargs.map(_.free) ++ bargs.map(_.free)).foldLeft(callee.free)(_ ++ _)
      Some(TailPositions(f => Stmt.ImpureApp(id, callee, targs, vargs, bargs, f(body)), arguments))
    case Stmt.Def(id, block, body) =>
      Some(TailPositions(f => Stmt.Def(id, block, f(body)), block.free))
    case Stmt.Alloc(id, init, region, body) =>
      Some(TailPositions(f => Stmt.Alloc(id, init, region, f(body)), init.free))
    case Stmt.Get(id, tpe, ref, capt, body) =>
      Some(TailPositions(f => Stmt.Get(id, tpe, ref, capt, f(body)), Free.empty))
    case Stmt.Put(ref, capt, value, body) =>
      Some(TailPositions(f => Stmt.Put(ref, capt, value, f(body)), value.free))

    case Stmt.If(cond, thn, els) =>
      Some(TailPositions(f => Stmt.If(cond, f(thn), f(els)), cond.free))
    case Stmt.Match(scrutinee, tpe, clauses, default) =>
      def rewrite(f: Stmt => Stmt): Stmt = {
        Stmt.Match(scrutinee, tpe, clauses.map {
          case (tag, BlockLit(tps, cps, vps, bps, body)) => tag -> BlockLit(tps, cps, vps, bps, f(body))
        }, default.map(f))
      }
      Some(TailPositions(rewrite, scrutinee.free))

    case _ => None
  }

  /** Whether every use of [[id]] in [[stmt]] is a call to it in tail position. */
  def tailCalledOnly(id: Id, stmt: Stmt): Boolean =
    tailPositions(stmt) match {
      case Some(positions) =>
        !positions.before.contains(id) && positions.forall(tailCalledOnly(id, _))

      case None => stmt match {
        // a `var` or `region` is popped by the answer, so a call under one is still a tail call
        case Frame(frame) =>
          !frame.before.contains(id) && tailCalledOnly(id, frame.body)
        // the only permitted occurrence: a tail call, whose arguments must not mention it again
        case Stmt.App(Block.BlockVar(callee, _, _), _, vargs, bargs) if callee == id =>
          !vargs.exists(_.free.contains(id)) && !bargs.exists(_.free.contains(id))
        // anywhere else it must not occur
        case other => !other.free.contains(id)
      }
    }
}
