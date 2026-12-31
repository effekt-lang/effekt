package effekt
package core
package optimizer

import util.Trampoline
import effekt.PhaseResult.CoreTransformed
import effekt.context.Context

class Deadcode(reachable: Map[Id, Usage])
    extends core.Tree.TrampolinedRewrite {

  private def used(id: Id): Boolean = reachable.get(id).exists(u => u != Usage.Never)

  private def unused(id: Id): Boolean = !used(id)

  /** A call that cannot be observed: the callee captures nothing, and neither does anything passed to it. */
  private def isPureCall(stmt: Stmt): Boolean = stmt match {
    case Stmt.App(callee, _, _, bargs) => callee.capt.isEmpty && bargs.forall(_.capt.isEmpty) && stmt.tpe != Type.TBottom
    case _ => false
  }

  /** The captures of the prompts that we dropped, nothing can refer to them anymore. */
  private var dropped: Captures = Set.empty

  override def rewrite(capt: Captures): Captures = if dropped.isEmpty then capt else capt -- dropped

  override def rewrite(stmt: Stmt): Trampoline[Stmt] = stmt match {
    // Remove local unused definitions
    case Stmt.Def(id, block, body) if unused(id) => rewrite(body)
    case Stmt.Let(id, cparams, binding, body) if unused(id) => rewrite(body)

    // Remove local unused 'val's as long as they are pure calls.
    case Stmt.Val(ids, binding, body) if ids.forall(unused) && isPureCall(binding) => rewrite(body)

    // Remove prompts that nothing shifts to
    case Stmt.Reset(BlockLit(tparams, cparams, vparams, List(prompt), body)) if unused(prompt.id) =>
      dropped = dropped ++ cparams
      rewrite(body)

    // Remove clauses for constructors that are never built
    case Stmt.Match(sc, tpe, clauses, default) =>
      (clauses.filter { case (id, clause) => used(id) }, default) match {
        case (Nil, Some(stmt)) => rewrite(stmt) // no clauses ~> use the default
        case (liveClauses, default) => for {
          sc2      <- rewrite(sc)
          clauses2 <- all(liveClauses, rewrite)
          default2 <- opt(default, rewrite)
        } yield Match(sc2, tpe, clauses2, default2)
      }

    case other => super.rewrite(other)
  }

  override def rewrite(impl: Implementation): Trampoline[Implementation] = impl match {
    case Implementation(interface, operations) => for {
      interface2  <- Trampoline.done(rewrite(interface))
      operations2 <- all(operations.filter(op => used(op.name)), rewrite)
    } yield Implementation(interface2, operations2)
  }

  override def rewrite(m: ModuleDecl): ModuleDecl = m match {
    case ModuleDecl(path, includes, declarations, externs, definitions, exports) =>
      ModuleDecl(path, includes,
        // drop unused constructors and operations, and types
        declarations.collect{
          case d if used(d.id) => rewrite(d)
        },
        // drop unreachable externs
        m.externs.collect {
          case e: Extern.Def if used(e.id) => e
          case e: Extern.Include => e
          case e: Extern.Data if used(e.id) => e
          case e: Extern.Interface if used(e.id) => e
        },
        // drop unreachable definitions
        definitions.collect { case d if used(d.id) => rewrite(d) },
        exports)
  }

  override def rewrite(d: Declaration): Declaration = d match {
    case Declaration.Data(id, tparams, constructors) =>
      Declaration.Data(id, tparams, constructors.collect {
        case c if used(c.id) => c
      })
    case Declaration.Interface(id, tparams, properties) =>
      Declaration.Interface(id, tparams, properties.collect {
        case p if used(p.id) => p
      })
  }
}

object Deadcode extends Phase[CoreTransformed, CoreTransformed] {

  val phaseName: String = "deadcode-elimination"

  def run(input: CoreTransformed)(using Context): Option[CoreTransformed] =
    input match {
      case CoreTransformed(source, tree, mod, core) =>
        val term = Context.ensureMainExists(mod)
        // when ran "directly" (i.e., before the 'Show' pass),
        // we add the functions required by subsequent passes
        val required = Set(term) ++ Show.requiredNames(core)
        val dce = Context.timed("deadcode-elimination", source.name) {
          Deadcode.remove(required, core)
        }
        Some(CoreTransformed(source, tree, mod, dce))
    }

  def remove(entrypoints: Set[Id], m: ModuleDecl): ModuleDecl =
    val reachable = Reachable(entrypoints, m)
    (new Deadcode(reachable)).rewrite(m)

  def remove(entrypoint: Id, m: ModuleDecl): ModuleDecl =
    remove(Set(entrypoint), m)
}

