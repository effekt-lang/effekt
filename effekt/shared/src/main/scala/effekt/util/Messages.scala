package effekt
package util

import effekt.source.{Origin, Span, Tree}
import effekt.symbols.{Capture, Captures, Effects, ErrorMessageInterpolator, Name, QualifiedName, TypePrinter}
import kiama.util.{ Range, StringSource }

object messages {

  type EffektMessages = Vector[Diagnostic]

  enum Failure {
    case Rejected(messages: EffektMessages)
    // Ended by `cause`: a search cut off at its depth bound, with no error before
    case Undecided(cause: Diagnostic, others: EffektMessages)

    def diagnostics: EffektMessages = this match {
      case Rejected(messages)       => messages
      case Undecided(cause, others) => others :+ cause
    }

    def undecidedBy: List[Reason] = this match {
      case Rejected(messages)       => Nil
      case Undecided(cause, others) => cause.reason.undecidedBy
    }
  }

  enum Severity { case Error, Warning, Info, Hint }

  case class Label(span: Span)

  case class Diagnostic(severity: Severity, primary: Option[Label], subdiagnostics: List[Subdiagnostic], reason: Reason, phase: Option[String]) {
    def range: Option[Range] = primary.map(_.span.range)
  }

  enum Subdiagnostic {
    /** A fact about the diagnostic, possibly at its own place. */
    case Note(text: StructuredMessage, at: Option[Span])
    /** A way to fix the diagnostic. Its edits, if any, are applied together and make the diagnostic disappear. */
    case Help(text: StructuredMessage, edits: List[Edit])

    def text: StructuredMessage
  }

  final class Subdiagnostics private () {
    private[messages] val collected = scala.collection.mutable.ListBuffer.empty[Subdiagnostic]
  }
  object Subdiagnostics {
    /** Handler for Subdiagnostics. */
    def apply(block: Subdiagnostics ?=> Unit): List[Subdiagnostic] = {
      val S = new Subdiagnostics()
      block(using S)
      S.collected.toList
    }
  }

  /** Replaces the code at a span by [[text]]. */
  case class Edit(at: Span, text: String)
  object Edit {
    /** The place of every edit, before and after all of them are applied. */
    def applied(edits: List[Edit]): List[(Span, Span)] = {
      val sorted = edits.sortBy { e => e.at.from }
      // earlier edits move the later ones
      val shifts = sorted.scanLeft(0) { case (shift, Edit(at, text)) => shift + text.length - (at.to - at.from) }

      sorted.headOption.toList.flatMap { case Edit(Span(before, _, _, _), _) =>
        val content = sorted.foldRight(before.content) { case (Edit(at, text), content) => content.patch(at.from, text, at.to - at.from) }
        val after = StringSource(content, before.name)
        sorted.zip(shifts).map { case (Edit(at, text), shift) =>
          (at, Span(after, at.from + shift, at.from + shift + text.length))
        }
      }
    }
  }

  final class Edits private () {
    private[messages] val collected = scala.collection.mutable.ListBuffer.empty[Edit]
  }
  object Edits {
    /** Handler for Edits. */
    def apply(block: Edits ?=> Unit): List[Edit] = {
      val E = new Edits()
      block(using E)
      val edits = E.collected.toList
      // only code that the user wrote can be edited
      if (edits.forall { e => e.at.origin == Origin.Real }) edits else Nil
    }
  }

  def replace(at: Span, text: String)(using E: Edits): Unit = E.collected += Edit(at, text)
  def insertBefore(at: Span, text: String)(using Edits): Unit = replace(at.copy(to = at.from), text)
  def insertAfter(at: Span, text: String)(using Edits): Unit = replace(at.copy(from = at.to), text)

  def help(text: StructuredMessage)(using S: Subdiagnostics): Unit = S.collected += Subdiagnostic.Help(text, Nil)
  def help(text: StructuredMessage)(edits: Edits ?=> Unit)(using S: Subdiagnostics): Unit = S.collected += Subdiagnostic.Help(text, Edits(edits))
  def note(text: StructuredMessage, at: Option[Span] = None)(using S: Subdiagnostics): Unit = S.collected += Subdiagnostic.Note(text, at)

  /** The exact (open) kind of an issue of a diagnostic. */
  trait Reason {
    def claim: StructuredMessage

    // why the outcome is unknown (rather than wrong), e.g., because a search was cut off at its depth bound
    def undecidedBy: List[Reason] = Nil

    def undecided: Boolean = undecidedBy.nonEmpty

    // only undecided by definitions that failed, and whose own errors are already reported
    def isCascade: Boolean = undecided && undecidedBy.forall { case _: UnavailableType => true; case _ => false }

    // how the claim reads in an output with lines
    def show: List[StructuredMessage] = List(claim) // claim only by default

    // prose about the claim, e.g. a list's introduction
    def details: List[StructuredMessage] = Nil

    // the candidates of a search, each with the errors that rejected it
    def alternatives: List[Candidate] = Nil

    // diagnostics reported by every alternative (not depending on any overloading choices)
    def independent: EffektMessages = Vector.empty

    // diagnostics dependent on the specific choice made (candidate/alternative taken)
    def dependent(c: Candidate): EffektMessages = c.errors.filterNot(independent.contains)

    // the causes for this diagnostic
    def causes: EffektMessages = Vector.empty
  }

  // what a part of a diagnostic is, so each output can style it
  enum Role {
    case Title, Code, Dim, Removed, Added
    case Severity(severity: messages.Severity)
    case Token(highlight: Highlight)
  }

  /** Semantic style for parts of error messages, leaving the styling to each output. */
  trait Style {
    // how this output starts each role, "" for none
    def escape: Role => String

    def styled(role: Role, s: String): String = escape(role) match {
      case ""    => s
      case start => start + s + Console.RESET
    }

    def code(s: String): String = styled(Role.Code, s)

    def message(text: StructuredMessage): String = text.pieces.map {
      case Piece.Code(s) => code(s)
      case Piece.Text(s) => s
    }.mkString
  }

  object Style {
    val plain: Role => String = _ => ""
    val ansi: Role => String = {
      case Role.Title                      => Console.BOLD
      case Role.Code                       => Console.BLACK + Console.WHITE_B
      case Role.Dim                        => "\u001b[2m"
      case Role.Removed                    => Console.RED
      case Role.Added                      => Console.GREEN
      case Role.Severity(Severity.Error)   => Console.RED
      case Role.Severity(Severity.Warning) => Console.YELLOW
      case Role.Severity(Severity.Info)    => Console.WHITE
      case Role.Severity(Severity.Hint)    => ""
      case Role.Token(Highlight.Number)    => Console.BLUE
      case Role.Token(Highlight.Str)       => Console.GREEN
      case Role.Token(Highlight.Comment)   => Console.WHITE
      case Role.Token(Highlight.Keyword)   => Console.MAGENTA
      case Role.Token(Highlight.Error)     => Console.RED + Console.UNDERLINED
      case Role.Token(Highlight.Ident)     => ""
    }
  }

  def lspSource(d: Diagnostic): String = d.phase match {
    case Some(phase) => s"effekt [${phase}]"
    case None => "effekt"
  }

  case class StructuredMessage(stringContext: StringContext, args: Seq[Any]) {
    def pieces: List[Piece] = {
      val arguments = args.toList.map {
        case id: source.IdDef          => List(Piece.Code(TypePrinter.show(id)))
        case id: source.IdRef          => List(Piece.Code(TypePrinter.show(id)))
        case name: Name                => List(Piece.Code(name.name))
        case t: symbols.Type           => List(Piece.Code(TypePrinter.show(t)))
        case t: core.ValueType         => List(Piece.Code(core.PrettyPrinter(printDetails = false, printInternalIds = false).format(t)))
        case t: Capture                => List(Piece.Code(TypePrinter.show(t)))
        case t: Captures               => List(Piece.Code(TypePrinter.show(t)))
        case t: Effects                => List(Piece.Code(TypePrinter.show(t)))
        case n: Int                    => List(Piece.Code(n.toString))
        case nested: StructuredMessage => nested.pieces
        case piece: Piece              => List(piece)
        case other                     => List(Piece.Text(other.toString))
      }
      val parts = stringContext.parts.toList.map { p => Piece.Text(StringContext.processEscapes(p)) }
      parts.head :: arguments.zip(parts.tail).flatMap { (arg, part) => arg :+ part }
    }
  }

  enum Piece {
    case Code(text: String)
    case Text(text: String)
  }

  implicit class ErrorMessageReifier(private val sc: StringContext) extends AnyVal {
    def pretty(args: Any*): StructuredMessage = StructuredMessage(sc, args)
  }

  case class Message(text: StructuredMessage) extends Reason {
    def claim = text
  }
  object Message {
    def apply(text: String): Message = Message(pretty"${text}")
  }

  def pluralized(n: Int, singular: String): String =
    if (n == 1) s"$n $singular" else s"$n ${singular}s"

  /** Offers names in place of one that cannot be found, at most three: `Did you mean a, b or c?` */
  def suggestion(names: List[String]): Option[StructuredMessage] =
    Option.when(names.nonEmpty) { pretty"Did you mean ${enumerated(names.take(3), "or")}?" }

  /** `a`, `a and b`, `a, b and c` for the conjunction `and` */
  def enumerated(items: List[String], conjunction: String): String = items match {
    case Nil => ""
    case List(item) => item
    case items => s"${items.init.mkString(", ")} ${conjunction} ${items.last}"
  }

  case class TypeMismatch(expected: symbols.Type, got: symbols.Type) extends Reason {
    def claim = pretty"Expected ${expected} but got ${got}."

    // long types are shown aligned, one above the other
    override def show: List[StructuredMessage] = {
      val expectedShown = TypePrinter.show(expected)
      val gotShown = TypePrinter.show(got)
      if ((expectedShown.size + gotShown.size) < 25) List(claim) // TODO: think of a better way to do this...
      else List(pretty"Expected type", pretty"  ${expected}", pretty"but got type", pretty"  ${got}")
    }
  }

  private[effekt] def fullname(n: Name): String = n match {
    case n: QualifiedName => n.qualifiedName
    case n: Name          => n.name
  }

  /** A search that did not resolve: either no candidate fits, or several do. */
  sealed trait Resolution extends Reason {
    def candidates: List[Candidate]
    def ambiguous: Boolean = candidates.count { c => c.failure.isEmpty } > 1

    override def alternatives = candidates

    override def independent = candidates.map(_.failure) match {
      case failures if failures.forall(_.isDefined) =>
        val diagnostics = failures.flatten.map { f => f.diagnostics }
        diagnostics.head.distinct.filter { d => diagnostics.tail.forall(_.contains(d)) }
      case _ => Vector.empty
    }
  }

  /** Overload resolution that did not resolve. */
  case class OverloadResolution(candidates: List[Candidate]) extends Resolution {

    override lazy val undecidedBy =
      if ambiguous then Nil
      else candidates.flatMap { c => c.failure }.flatMap { f => f.undecidedBy }.distinct

    def claim =
      if ambiguous then pretty"Ambiguous overload."
      else if undecided then pretty"Cannot decide which overload to call: an implicit search reached its depth limit."
      else pretty"Cannot typecheck call."

    override def details =
      if ambiguous then List(pretty"There are multiple overloads, which all would type check:")
      else if undecided then List(pretty"There are multiple overloads, which all could type check:")
      else List(pretty"There are multiple overloads, which all fail to check:")

  }

  /** The handlers in scope for an effect that did not resolve to exactly one. */
  case class CapabilityResolution(effect: symbols.InterfaceType, candidates: List[Candidate]) extends Resolution {
    def claim =
      if ambiguous then pretty"Ambiguous effect ${effect}."
      else pretty"Effect ${effect} is not allowed in this context."

    override def details =
      if ambiguous then List(pretty"There are multiple handlers in scope, which all could handle it:")
      else List(pretty"There are handlers for it in scope, but for other types:")
  }

  /** An alternative of a search: what it is (without its declaration), where it is declared, and why it did not fit. */
  case class Candidate(show: StructuredMessage, place: Option[source.Span], failure: Option[Failure]) {
    def errors: EffektMessages = failure.map(_.diagnostics).getOrElse(Vector.empty)
  }
  object Candidate {
    def apply(symbol: symbols.TermSymbol, tpe: Option[symbols.Type], failure: Option[Failure], definitionTree: Option[source.IdDef]): Candidate =
      val name = Piece.Code(fullname(symbol.name))
      val show = tpe.map { tpe => pretty"${name} of type ${tpe}" }.getOrElse(pretty"${name}")
      Candidate(show, definitionTree.map(_.span), failure)
  }

  case class ImplicitMaxRecursion(text: String) extends Reason {
    def claim = pretty"${text}"

    override def undecidedBy = List(this)
  }

  /** The type of a definition that failed before its type was known. */
  case class UnavailableType(definition: symbols.Symbol) extends Reason {
    def claim = pretty"The type of ${definition.name} is not available, since its definition has an error."

    override def undecidedBy = List(this)
  }

  case class ImplicitInstantiation(stencil: source.GenerateImplicitArgs.Error, tpe: symbols.Type) extends Reason {
    def claim = pretty"Cannot instantiate implicit argument."

    override def details = {
      val index = stencil.index match {
        case 0 => "1st"
        case 1 => "2nd"
        case 2 => "3rd"
        case n => s"${n + 1}th"
      }
      pretty"Cannot instantiate ${index} ${stencil.kind} ${stencil.name} of type ${tpe}." :: stencil.explanation
    }

    override def undecidedBy = stencil.failure.undecidedBy

    override def causes = stencil.failure.diagnostics
  }

  /**
   * Error that aborts a compilation phase
   *
   * Messages are part of the reporting pipeline and can be backtracked by Typer
   */
  case class FatalPhaseError(message: Diagnostic) extends Exception {
    override def getMessage = message.toString // render only when they are asked for
  }

  /**
   * Error that aborts the whole compilation and shows a stack trace
   *
   * Should be used for unexpected internal compiler errors
   */
  case class CompilerPanic(message: Diagnostic) extends Exception {
    override def toString = message.toString // TODO render!
  }

  def TODO(msg: String = ""): Nothing =
    val explanation = if (msg.isEmpty) "Not implemented, yet" else s"Not implemented, yet: ${msg}"
    throw CompilerPanic(Diagnostic(Severity.Error, None, Nil, Message(explanation), None))

  def FIXME[A](a: A, msg: String = ""): A = a

  def NOT_SUPPORTED(msg: String = ""): Nothing =
    val explanation = if (msg.isEmpty) "Currently not supported" else s"Currently not supported: ${msg}"
    throw CompilerPanic(Diagnostic(Severity.Error, None, Nil, Message(explanation), None))

  def INTERNAL_ERROR(msg: String = ""): Nothing =
    val explanation = if (msg.isEmpty) "Internal compiler error" else s"Internal compiler error: ${msg}"
    throw CompilerPanic(Diagnostic(Severity.Error, None, Nil, Message(explanation), None))

  /**
   * Stores messages in a mutable field
   */
  trait BufferedMessaging {
    private var messages: EffektMessages = Vector.empty

    // TODO filter duplicate messages for overlapping positions. If there are multiple ones, pick the most specific location
    def append(msg: EffektMessages): Unit =
      messages = messages ++ msg

    def append(m: Diagnostic): Unit = messages = messages.appended(m)

    def get: EffektMessages = messages

    def hasErrors: Boolean = messages.exists {
      m => m.severity == Severity.Error
    }

    def clear(): Unit = { messages = Vector.empty }

    def buffer: EffektMessages = messages
    def buffer_=(msgs: EffektMessages): Unit = messages = msgs
  }

  trait EffektMessaging extends BufferedMessaging {

    /**
     * To allow uniform testing on all platforms, we homogenize the paths to Unix-style.
     *
     * This way the negative tests look the same on Windows and Linux
     */
    def homogenizePath(label: String): String =
      label.replace('\\', '/')

    def formatContent(msg: Diagnostic): String

    def formatMessage(msg: Diagnostic): String

    // Filter out duplicates
    // TODO this is a hack and should be solved in typer, where the messages are generated by unification
    def formatMessages(messages: EffektMessages): String =
      messages.sortBy { m => m.range.map(r => (r.from.line, r.from.column)) }.map(formatMessage).distinct.mkString("")

    def report(messages: EffektMessages, emitter: kiama.util.Emitter): Unit =
      emitter.emit(formatMessages(messages))
  }

  class DebugMessaging extends EffektMessaging {
    def formatContent(msg: Diagnostic): String = msg.toString
    def formatMessage(msg: Diagnostic): String = s"${formatContent(msg)}\n"
  }

  /**
   * Every phase has a context that extends ErrorReporter
   */
  trait ErrorReporter {

    var focus: Tree // the current focus of the compiler

    /** The innermost phase currently running, recorded in every diagnostic made while it runs. */
    private var phase: Option[String] = None

    def inPhase[T](name: String)(block: => T): T = {
      val before = phase
      phase = Some(name)
      try block finally phase = before
    }

    val messaging: BufferedMessaging

    def diagnostic(reason: Reason, severity: Severity, at: Option[Span]): Diagnostic =
      // spans with a missing origin give no position
      Diagnostic(severity, at.filterNot(_.isMissing).map(Label(_)), Nil, reason, phase)

    def diagnostic(reason: Reason, severity: Severity): Diagnostic =
      diagnostic(reason, severity, spanOf(focus))

    def plainMessage(text: String, severity: Severity): Diagnostic =
      diagnostic(Message(text), severity)

    def structuredMessage(content: StructuredMessage, severity: Severity): Diagnostic =
      diagnostic(Message(content), severity)

    def report(msg: Diagnostic): Unit = messaging.append(msg)

    def error(msg: String): Unit = report(plainMessage(msg, Severity.Error))
    def error(msg: StructuredMessage): Unit = report(structuredMessage(msg, Severity.Error))
    def error(msg: StructuredMessage)(subdiagnostics: Subdiagnostics ?=> Unit): Unit =
      report(structuredMessage(msg, Severity.Error).copy(subdiagnostics = Subdiagnostics(subdiagnostics)))
    def error(reason: Reason)(subdiagnostics: Subdiagnostics ?=> Unit): Unit =
      report(diagnostic(reason, Severity.Error).copy(subdiagnostics = Subdiagnostics(subdiagnostics)))

    def panic(msg: Diagnostic): Nothing = throw CompilerPanic(msg)
    def panic(msg: String): Nothing = panic(plainMessage(msg, Severity.Error))
    def panic(msg: StructuredMessage): Nothing = panic(structuredMessage(msg, Severity.Error))

    def warning(msg: String): Unit = report(plainMessage(msg, Severity.Warning))
    def warning(msg: StructuredMessage): Unit = report(structuredMessage(msg, Severity.Warning))
    def warning(msg: StructuredMessage)(subdiagnostics: Subdiagnostics ?=> Unit): Unit =
      report(structuredMessage(msg, Severity.Warning).copy(subdiagnostics = Subdiagnostics(subdiagnostics)))

    def info(msg: String): Unit = report(plainMessage(msg, Severity.Info))
    def info(msg: StructuredMessage): Unit = report(structuredMessage(msg, Severity.Info))

    def abort(msg: Diagnostic): Nothing = throw FatalPhaseError(msg)
    def abort(msg: String): Nothing = abort(plainMessage(msg, Severity.Error))
    def abort(msg: StructuredMessage): Nothing = abort(structuredMessage(msg, Severity.Error))
    def abort(msg: StructuredMessage)(subdiagnostics: Subdiagnostics ?=> Unit): Nothing =
      abort(structuredMessage(msg, Severity.Error).copy(subdiagnostics = Subdiagnostics(subdiagnostics)))
    def abort(reason: Reason): Nothing = abort(diagnostic(reason, Severity.Error))
    def abort(reason: Reason)(subdiagnostics: Subdiagnostics ?=> Unit): Nothing =
      abort(diagnostic(reason, Severity.Error).copy(subdiagnostics = Subdiagnostics(subdiagnostics)))

    def reraise(msg: EffektMessages): Unit = messaging.append(msg)

    // assumes errs is a non empty vector
    def abortWith(errs: EffektMessages): Nothing = {
      val msg = errs.head
      val msgs = errs.tail
      reraise(msgs)
      abort(msg)
    }

    def abortWith(failure: Failure): Nothing = failure match {
      case Failure.Rejected(messages) => abortWith(messages)
      case Failure.Undecided(cause, others) =>
        reraise(others)
        abort(cause)
    }

    def abortWith(resolution: Resolution): Nothing = abortWith(resolution)(())

    def abortWith(resolution: Resolution)(subdiagnostics: Subdiagnostics ?=> Unit): Nothing = {
      val independent = resolution.independent
      val (errors, others) = independent.partition { d => d.severity == Severity.Error }
      if (errors.nonEmpty && resolution.candidates.exists { c => resolution.dependent(c).forall { d => d.severity != Severity.Error } }) {
        reraise(others)
        abortWith(errors)
      } else {
        reraise(independent)
        abort(resolution)(subdiagnostics)
      }
    }

    def at[T](t: Tree)(block: => T): T = {
      val before = focus
      focus = t
      try block finally focus = before
    }

    def withFocus[T <: Tree, R](block: T => R): T => R = { t =>
      at(t) { block(t) }
    }

    /**
     * Sets the given tree into focus for error reporting
     */
    def focusing[T <: Tree, R](t: T)(f: T => R): R =
      at(t) { f(t) }

    def spanOf(t: Tree): Option[Span] = Option(t).map(_.span)

    def hasErrors: Boolean = messaging.hasErrors
  }
}
