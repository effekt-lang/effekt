package effekt
package core
package optimizer

/** What the passes that remove control have in common: how a shift uses its continuation. */
object StaticResumptions {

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
}
