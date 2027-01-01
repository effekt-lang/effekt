package effekt
package util

import effekt.source.Span
import effekt.util.messages.*
import kiama.util.Position

case class Drawing(header: Drawing.Header, excerpts: List[Drawing.Excerpt], body: Drawing.Body)

object Drawing {
  case class Header(severity: Severity, at: Option[Position], text: List[StructuredMessage], phase: Option[String])

  case class Body(introduction: List[StructuredMessage], blocks: List[Block])
  object Body { val empty = Body(Nil, Nil) }

  enum Block {
    case Candidate(text: StructuredMessage, declaration: List[Excerpt], errors: List[Block.Nested])
    case Item(kind: ItemKind, text: StructuredMessage, excerpts: List[Excerpt], body: Body)
    case Nested(claim: StructuredMessage, excerpts: List[Excerpt], body: Body)
    case Fix(changes: List[Change])
  }

  case class Excerpt(at: Position, labels: List[Label])

  case class Change(before: List[Excerpt], after: List[Excerpt])

  enum ItemKind {
    case Note, Help

    def word: String = this match {
      case Note      => "note: "
      case Help      => "help: "
    }
  }

  def apply(d: Diagnostic): Drawing = Drawing(header(d), places(d), body(d))

  def header(d: Diagnostic): Header = Header(d.severity, d.range.map(_.from), d.reason.show, d.phase)

  private def places(d: Diagnostic): List[Excerpt] =
    d.primary.toList.flatMap { label => excerpt(label.span) }

  private def body(d: Diagnostic): Body = {
    val blocks = d.reason.alternatives.map { c => block(c, d.reason) } ++ d.reason.causes.toList.map(block) ++ d.subdiagnostics.map(block)
    Body(d.reason.details, blocks)
  }

  private def block(c: Candidate, of: Reason): Block = {
    val declaration = c.place.toList.flatMap(excerpt)
    Block.Candidate(c.show, declaration, of.dependent(c).toList.map(block))
  }

  private def block(d: Diagnostic): Block.Nested =
    Block.Nested(d.reason.claim, places(d), body(d))

  private def block(s: Subdiagnostic): Block = s match {
    case Subdiagnostic.Note(text, at)    => Block.Item(ItemKind.Note, text, at.toList.flatMap(excerpt), Body.empty)
    case Subdiagnostic.Help(text, Nil)   => Block.Item(ItemKind.Help, text, Nil, Body.empty)
    case Subdiagnostic.Help(text, edits) => Block.Item(ItemKind.Help, text, Nil, Body(Nil, List(Block.Fix(changes(edits)))))
  }

  private def changes(edits: List[Edit]): List[Change] =
    // edits that share a line are one change
    Edit.applied(edits).foldRight(List.empty[List[(Span, Span)]]) {
      case (edit, (next :: others) :: rest) if next._1.range.from.line <= edit._1.range.to.line => (edit :: next :: others) :: rest
      case (edit, rest) => List(edit) :: rest
    }.map { places =>
      val (before, after) = places.unzip
      Change(lines(before), lines(after))
    }

  private def lines(spans: List[Span]): List[Excerpt] =
    (spans.head.range.from.line to spans.last.range.to.line).toList.map { line =>
      val here = spans.filter { s => s.range.from.line <= line && line <= s.range.to.line }
      Excerpt(Position(line, 1, spans.head.source), here.map(Label(_)))
    }

  // the code at a span with markings
  private def excerpt(span: Span): Option[Excerpt] = {
    val at = span.range.from
    if span.isMissing then None
    else at.source.optLineContents(at.line).map { _ => Excerpt(at, List(Label(span))) }
  }
}

// the body one level deeper, so that the header stands apart
def contentWithSubdiagnostics(drawing: Drawing, style: Style): String = {
  val lines = scala.collection.mutable.ListBuffer.empty[String]
  def body(b: Drawing.Body, depth: Int): Unit = {
    b.introduction.foreach { m => lines += "  " * depth + style.message(m) }
    b.blocks.foreach { block(_, depth) }
  }
  def block(b: Drawing.Block, depth: Int): Unit = b match {
    case Drawing.Block.Candidate(m, _, errors) =>
      lines += "  " * depth + "* " + style.message(m)
      errors.foreach { block(_, depth + 1) }
    case Drawing.Block.Item(kind, m, _, items) =>
      lines += "  " * depth + "* " + kind.word + style.message(m)
      body(items, depth + 1)
    case Drawing.Block.Nested(claim, _, nested) =>
      lines += "  " * depth + style.message(claim)
      body(nested, depth + 1)
    // an editor shows the fix itself
    case Drawing.Block.Fix(_) => ()
  }
  drawing.header.text.foreach { m => lines += style.message(m) }
  body(drawing.body, 1)
  lines.mkString("\n")
}
