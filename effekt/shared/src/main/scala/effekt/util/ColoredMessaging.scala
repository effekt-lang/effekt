package effekt
package util

import effekt.util.messages.*
import kiama.util.Position

trait ColoredMessaging extends EffektMessaging with Style {
  import Drawing.*

  override def formatMessage(message: Diagnostic): String = render(Drawing(message))

  def showsCode: Boolean = true

  // Where it is drawn
  // -----------------

  // precedes a line's content
  enum Lead {
    case Bullet(kind: Option[ItemKind])
    case Removed, Added
    case Hang
  }

  enum Line {
    case Code(at: Position, depth: Int, lead: Option[Lead], segments: List[Segment])
    case Text(depth: Int, lead: Option[Lead], segments: List[Segment])
    case Blank(depth: Int)
    case Gap
  }

  case class Segment(text: String, role: Option[Role])

  // the lines drawn so far + where the next one goes
  private final class Lines {
    private[ColoredMessaging] val drawn = scala.collection.mutable.ListBuffer.empty[Line]
    private[ColoredMessaging] var depth = 0
    private[ColoredMessaging] var lead: Option[Lead] = None
  }
  private object Lines {
    def apply(block: Lines ?=> Unit): List[Line] = {
      val L = new Lines
      block(using L)
      L.drawn.toList
    }
  }

  private def lead(l: Lead): String = l match {
    case Lead.Bullet(kind) => "* " + kind.map(_.word).getOrElse("")
    case Lead.Removed      => styled(Role.Removed, "- ")
    case Lead.Added        => styled(Role.Added, "+ ")
    case Lead.Hang         => "  "
  }

  private def emit(line: Option[Lead] => Line)(using L: Lines): Unit = {
    L.drawn += line(L.lead)
    L.lead = L.lead.map { _ => Lead.Hang }
  }

  private def text(segments: List[Segment])(using L: Lines): Unit =
    emit { lead => Line.Text(L.depth, lead, segments) }
  private def code(at: Position, segments: List[Segment])(using L: Lines): Unit =
    emit { lead => Line.Code(at, L.depth, lead, segments) }
  private def blank()(using L: Lines): Unit = L.drawn += Line.Blank(L.depth)
  private def gap()(using L: Lines): Unit = L.drawn += Line.Gap

  private def deeper(block: Lines ?=> Unit)(using L: Lines): Unit = {
    val (depth, lead) = (L.depth, L.lead)
    L.depth = depth + 1; L.lead = None
    block
    L.depth = depth; L.lead = lead
  }

  // its bullet on its first line
  private def item(kind: Option[ItemKind])(block: Lines ?=> Unit)(using L: Lines): Unit = {
    L.lead = Some(Lead.Bullet(kind))
    block
    L.lead = None
  }

  // a blank line between a node's place and its children, if it has any
  private def children(block: Lines ?=> Unit)(using L: Lines): Unit = {
    val (before, depth) = (L.drawn.size, L.depth)
    block
    if (L.drawn.size > before) L.drawn.insert(before, Line.Blank(depth))
  }

  private def plain(s: String): List[Segment] = if (s.isEmpty) Nil else List(Segment(s, None))
  private def as(role: Role, s: String): List[Segment] = if (s.isEmpty) Nil else List(Segment(s, Some(role)))

  private def segments(m: StructuredMessage): List[Segment] = m.pieces.flatMap {
    case Piece.Code(s) => as(Role.Code, s)
    case Piece.Text(s) => plain(s)
  }

  private def highlighted(code: String): List[Segment] = Highlight.tokens(code).flatMap {
    case (s, Some(highlight)) => as(Role.Token(highlight), s)
    case (s, None)            => plain(s)
  }

  // the places whose code this output shows
  private def shown(excerpts: List[Excerpt]): List[Excerpt] = if (showsCode) excerpts else Nil

  // the lines of code in a block
  private def places(block: Block): List[Position] = block match {
    case Block.Candidate(_, declaration, errors) => places(declaration) ++ errors.flatMap(places)
    case Block.Item(_, _, excerpts, body)        => places(excerpts) ++ body.blocks.flatMap(places)
    case Block.Nested(_, excerpts, body)         => places(excerpts) ++ body.blocks.flatMap(places)
    case Block.Fix(changes)                      => changes.flatMap { c => places(c.before) ++ places(c.after) }
  }
  private def places(excerpts: List[Excerpt]): List[Position] = shown(excerpts).map(_.at)

  // as wide as the largest line number
  private def gutter(d: Drawing): Int =
    (places(d.excerpts) ++ d.body.blocks.flatMap(places)).map { at => at.line.toString.length }.maxOption.getOrElse(0)

  def layout(d: Drawing): List[Line] = Lines {
    shown(d.excerpts).foreach { e => layout(e, None) }
    children { layout(d.body) }
  }

  private def layout(body: Body)(using Lines): Unit = {
    body.introduction.foreach { m => text(segments(m)) }
    layout(body.blocks)
  }

  // a blank line between consecutive items where either spans several lines
  private def layout(blocks: List[Block])(using Lines): Unit = {
    separated(blocks) { (previous, block) => if (spans(previous) || spans(block)) blank() } { block =>
      layout(block)
    }
  }

  private def spans(block: Block): Boolean = places(block).nonEmpty

  private def layout(block: Block)(using Lines): Unit = block match {
    case Block.Candidate(m, declaration, errors) => shown(declaration) match {
      case first :: rest =>
        item(None) { layout(first, None) }
        deeper { rest.foreach { e => layout(e, None) }; layout(errors) }
      case Nil =>
        item(None) { text(segments(m)) }
        deeper { layout(errors) }
    }

    case Block.Item(kind, m, excerpts, body) =>
      item(Some(kind)) { text(segments(m)) }
      deeper { shown(excerpts).foreach { e => layout(e, None) }; layout(body) }

    // a nested claim hangs from the mark at its first place
    case Block.Nested(claim, excerpts, body) =>
      shown(excerpts) match {
        case first :: rest => layout(first, Some(claim)); rest.foreach { e => layout(e, None) }
        case Nil           => text(segments(claim))
      }
      children { deeper { layout(body) } }

    case Block.Fix(changes) =>
      if (showsCode) separated(changes) { (previous, next) => between(previous.before.last.at, next.before.head.at) }(layout)
  }

  // a single line is shown
  private def between(last: Position, next: Position)(using Lines): Unit = next.line - last.line match {
    case 1 => ()
    case 2 => layout(Excerpt(last.copy(line = last.line + 1), Nil), Lead.Hang, Role.Dim)
    case _ => gap()
  }

  private def layout(change: Change)(using Lines): Unit = {
    def same(before: List[Excerpt], after: List[Excerpt]) =
      before.zip(after).takeWhile { (b, a) => content(b) == content(a) }.size

    // whole lines that stay, before and after the ones that change
    val Change(before, after) = change
    val start = same(before, after)
    val end = same(before.drop(start).reverse, after.drop(start).reverse)

    before.take(start).foreach { e => layout(e, Lead.Hang, Role.Dim) }
    before.drop(start).dropRight(end).foreach { e => layout(e, Lead.Removed, Role.Removed) }
    after.drop(start).dropRight(end).foreach { e => layout(e, Lead.Added, Role.Added) }
    before.takeRight(end).foreach { e => layout(e, Lead.Hang, Role.Dim) }
  }

  // only what is labelled stands out
  private def layout(e: Excerpt, lead: Lead, role: Role)(using L: Lines): Unit = content(e).foreach { line =>
    val (starts, ends) = e.labels.map { case Label(span) =>
      val (from, to) = (span.range.from, span.range.to)
      (if (from.line == e.at.line) from.column - 1 else 0, if (to.line == e.at.line) to.column - 1 else line.length)
    }.unzip
    val changed = starts.zip(ends).map { (from, to) => as(role, line.substring(from, to)) }
    val others = (0 :: ends).zip(starts :+ line.length).map { (from, to) => as(Role.Dim, line.substring(from, to)) }

    L.lead = Some(lead)
    code(e.at, intercalate(others, changed).flatten)
    L.lead = None
  }

  private def content(e: Excerpt): Option[String] = e.at.source.optLineContents(e.at.line)

  private def layout(e: Excerpt, claim: Option[StructuredMessage])(using Lines): Unit =
    content(e).foreach { line =>
      code(e.at, highlighted(line))
      e.labels.foreach { l => marker(l.span, claim) }
    }

  private def marker(span: source.Span, label: Option[StructuredMessage])(using Lines): Unit = {
    val from = span.range.from
    val to = if (from.line == span.range.to.line) span.range.to else from.copy(column = from.column + 1)
    val carets = plain(" " * (from.column - 1) + "^" * (to.column - from.column).max(1))
    text(carets ++ label.toList.flatMap { m => plain(" ") ++ segments(m) })
  }

  // What it looks like
  // ------------------

  private def show(segments: List[Segment]): String =
    segments.map { case Segment(s, role) => role.map { r => styled(r, s) }.getOrElse(s) }.mkString

  def render(d: Drawing): String = {
    val gutter = this.gutter(d)
    def dim(s: String) = styled(Role.Dim, s)
    def guides(depth: Int) = s"${dim("|")}  " * depth
    def leading(l: Option[Lead]) = l.map(lead).getOrElse("")

    def rendered(lines: List[Line], previous: Option[String]): List[String] = lines match {
      case Nil => Nil
      case Line.Code(at, depth, l, segments) :: rest =>
        val location = if (previous.contains(at.source.name)) "" else s"   ${dim(homogenizePath(place(at)).stripSuffix(":"))}"
        val number = dim(" " * (gutter - at.line.toString.length) + at.line)
        s"${number}  ${guides(depth)}${leading(l)}${show(segments)}${location}" :: rendered(rest, Some(at.source.name))
      case Line.Text(depth, l, segments) :: rest =>
        s"${" " * gutter}  ${guides(depth)}${leading(l)}${show(segments)}" :: rendered(rest, previous)
      // among the line numbers, so that it does not look like code
      case Line.Gap :: rest =>
        dim("...") :: rendered(rest, previous)
      case Line.Blank(0) :: rest =>
        "" :: rendered(rest, previous)
      case Line.Blank(depth) :: rest =>
        s"${" " * gutter}  ${List.fill(depth)(dim("|")).mkString("  ")}" :: rendered(rest, previous)
    }
    show(heading(d.header)) + "\n" + rendered(layout(d), d.header.at.map(_.source.name)).map(_ + "\n").mkString
  }

  private def heading(h: Header): List[Segment] = {
    val severity = plain("[") ++ as(Role.Severity(h.severity), severityWord(h.severity)) ++ plain("] ")
    val place = h.at.toList.flatMap { at => plain(homogenizePath(this.place(at)) + " ") }
    val phase = h.phase.toList.flatMap { p => plain(" ") ++ as(Role.Dim, s"[${p}]") }
    val text = h.text match {
      case first :: rest =>
        val title = segments(first).map { s => Segment(s.text, s.role.orElse(Some(Role.Title))) }
        title ++ phase ++ rest.flatMap { m => plain("\n") ++ segments(m) }
      case Nil => phase
    }
    severity ++ place ++ text
  }

  private def severityWord(severity: Severity): String = severity match {
    case Severity.Error   => "error"
    case Severity.Warning => "warning"
    case Severity.Info    => "info"
    case Severity.Hint    => "hint"
  }

  override def formatContent(err: Diagnostic): String = Drawing.header(err).text.map(message).mkString("\n")

  def place(p: Position): String = {
    val name = shownName(p.source)
    if (name == "") s"${p.line}:${p.column}:" else s"${name}:${p.line}:${p.column}:"
  }
}

class PlainMessaging extends ColoredMessaging {
  val escape = Style.plain

  // Don't show context in plain messaging.
  override def showsCode = false
}

class AnsiColoredMessaging extends ColoredMessaging {
  val escape = Style.ansi
}
