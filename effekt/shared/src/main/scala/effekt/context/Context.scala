package effekt
package context

import effekt.namer.NamerOps
import effekt.typer.{TyperOps, Unification}
import effekt.core.TransformerOps
import effekt.source.Tree
import effekt.util.messages.{EffektMessages, ErrorReporter}
import effekt.util.Timers
import effekt.symbols.Module
import kiama.util.Source

import scala.collection.mutable

/**
 * Phases like Typer can add operations to the context by extending this trait
 *
 * For example, see TyperOps
 */
trait ContextOps
    extends ErrorReporter
    with TreeAnnotations
    with SourceAnnotations 
    with SymbolAnnotations
    with Unification { self: Context =>

  /**
   * Used throughout the compiler to create a new "scope"
   *
   * Each XOps slice can define what a new "scope" means and
   * backup and restore state accordingly. Overriding definitions
   * should call `super.in(block)`.
   */
  def in[T](block: => T): T = block
}

/** What a run of `target` annotated: the trees and symbols that had no annotations before, and sources */
class Writes(val target: util.Task.Target[?, ?]) {
  val trees = mutable.ArrayBuffer.empty[Tree]
  val symbols = mutable.ArrayBuffer.empty[effekt.symbols.Symbol]
  val sources = mutable.HashSet.empty[(SourceAnnotation[?, ?], Source)]
}

/**
 * The compiler context consists of
 * - configuration (immutable)
 * - symbols (mutable database)
 * - types (mutable database)
 * - error reporting (mutable focus)
 */
abstract class Context
    extends NamerOps
    with TyperOps
    with ModuleDB
    with TransformerOps
    with Timers {

  // bring the context itself in scope
  implicit val context: Context = this

  // the currently processed module
  var module: Module = scala.compiletime.uninitialized

  // the currently processed node
  var focus: Tree = scala.compiletime.uninitialized

  var _config: EffektConfig = scala.compiletime.uninitialized
  def config = _config

  // cache used by tasks to save their results (in addition to information in the AnnotationsDB)
  var cache: util.Task.Cache = util.Task.emptyCache

  // the targets computed by the task currently running, per context (or `None` if no task is running)
  var trace: Option[List[util.Task.Info]] = None

  // what the last run of each task annotated, also if it was aborted
  private val writes: mutable.HashMap[(util.Task[?, ?], Any), Writes] = mutable.HashMap.empty

  // the task currently running
  private[context] var writing: Option[Writes] = None

  // We assume the backend never changes
  lazy val backend = config.backend()
  lazy val compiler = backend.compiler
  lazy val runner = backend.runner

  /**
   * Clear current context to start processing a fresh unit
   */
  def setup(cfg: EffektConfig): Unit = {
    messaging.clear()
    // No timings are captured in server mode to keep the memory footprint small. Since the server is run continuously,
    // the memory claimed by the timing information would increase continuously.
    clearTimers(cfg.timed())
    _config = cfg
  }

  def using[T](module: Module = module, focus: Tree = focus)(block: => T): T = this in {
    this.module = module
    this.focus = focus
    block
  }

  /**
   * This is useful to write code like: reporter in { ... implicitly uses reporter ... }
   */
  override def in[T](block: => T): T = {
    val focusBefore = focus
    val moduleBefore = module
    try super.in(block) finally {
      focus = focusBefore
      module = moduleBefore
    }
  }

  // temporarily switches the message buffer to collect messages
  def withMessages[T](block: => T): (EffektMessages, T) = {
    val bufferBefore = messaging.buffer

    messaging.clear()

    val res = block
    val msgs = messaging.buffer
    messaging.buffer = bufferBefore
    (msgs, res)
  }

  /** Temporarily switch to a fresh trace to collect the targets which a task needs */
  def withTrace[T](block: => T): (List[util.Task.Info], T) = {
    val traceBefore = trace
    trace = Some(Nil)
    try {
      val res = block
      (trace.getOrElse(Nil), res)
    } finally {
      trace = traceBefore
    }
  }

  /**
   * Records what `block` annotates, and forgets the last run of the same task on the same file or document:
   * its result, and everything it annotated
   */
  def withWrites[T](target: util.Task.Target[?, ?])(block: => T): T = {
    val current = new Writes(target)
    writes.put((target.task, util.Task.subject(target.key)), current).foreach(forget)

    val before = writing
    writing = Some(current)
    try block finally writing = before
  }

  private def forget(old: Writes): Unit = {
    util.Task.remove(old.target)
    old.trees.foreach(db.remove)
    old.symbols.foreach(removeAnnotations)
    old.sources.foreach(removeAnnotation)
  }

  /**
   * The compiler state
   */
  case class State(annotations: DB, cache: util.Task.Cache)

  /**
   * Export the compiler state
   */
  def backup: State = State(this.db, this.cache)

  /**
   * Restores the compiler state from a backup
   */
  def restore(s: State) = {
    db = s.annotations
    cache = s.cache
  }
}

/**
 * Helper method to find the currently implicit context
 */
def Context(using C: Context): C.type = C


/**
 * Returns the failure if there are any errors, or if the block aborted
 *
 * In the case of nested calls, currently only the errors of the innermost failing call
 * are reported
 */
def Try[T](block: => T)(using C: Context): Either[util.messages.Failure, T] = {
  import util.messages.{ Failure, FatalPhaseError, Severity }
  val (msgs, result) = Context withMessages {
    try {
      Right(block)
    } catch {
      case FatalPhaseError(msg) =>
        C.report(msg)
        Left(msg)
    }
  }

  result match {
    case Left(cause) if cause.reason.undecided && msgs.forall { m => (m eq cause) || m.severity != Severity.Error } =>
      Left(Failure.Undecided(cause, msgs.filterNot { m => m eq cause }))
    case Left(_) => Left(Failure.Rejected(msgs.filterNot { m => m.reason.isCascade }))
    case Right(r) if msgs.exists { m => m.severity == Severity.Error } => Left(Failure.Rejected(msgs))
    case Right(r) => Right(r)
  }
}