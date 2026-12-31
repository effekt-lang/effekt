package effekt
package util

import effekt.util.messages.Edit
import kiama.util.{ Position, Source }

/** Neighbouring lines that a fix changes. In the original code, these are the lines from [[first]] to [[last]]. */
case class Hunk(first: Int, last: Int, changes: List[Hunk.Change])

object Hunk {
  // an added line has its line number after the fix, all others the one before
  case class Change(at: Position, kind: Kind, pieces: List[Piece])
  case class Piece(text: String, isChanged: Boolean)

  enum Kind { case Removed, Added, Kept }

  def from(edits: List[Edit]): List[Hunk] = {
    var shift = 0 // how many lines were added so far
    val hunks = byLines(edits.sortBy { e => e.at.from }).map { edits =>
      val (hunk, added) = change(edits, shift)
      shift += added
      hunk
    }
    hunks.foldRight(List.empty[Hunk]) {
      // a single line between two hunks is shown
      case (hunk, next :: rest) if next.first - hunk.last <= 2 => join(hunk, next) :: rest
      case (hunk, rest) => hunk :: rest
    }
  }

  // edits that share a line belong together
  private def byLines(edits: List[Edit]): List[List[Edit]] = edits match {
    case first :: rest =>
      val shared = rest.zip(edits).takeWhile { (next, previous) => next.at.range.from.line <= previous.at.range.to.line }.size
      (first :: rest.take(shared)) :: byLines(rest.drop(shared))
    case Nil => Nil
  }

  private def join(hunk: Hunk, next: Hunk): Hunk = {
    val source = hunk.changes.head.at.source
    val between = (hunk.last + 1 until next.first).toList.map { line =>
      kept(source, line, source.optLineContents(line).getOrElse(""))
    }
    Hunk(hunk.first, next.last, hunk.changes ++ between ++ next.changes)
  }

  private def kept(source: Source, line: Int, text: String): Change =
    Change(Position(line, 1, source), Kind.Kept, List(Piece(text, false)))

  // the edited lines before and after, and how many lines were added
  private def change(edits: List[Edit], shift: Int): (Hunk, Int) = {
    val source = edits.head.at.source
    val content = source.content
    val start = content.lastIndexOf('\n', edits.head.at.from - 1) + 1
    val end = content.indexOf('\n', edits.last.at.to) match { case -1 => content.length; case n => n }

    val starts = start :: edits.map { e => e.at.to }
    val ends = edits.map { e => e.at.from } :+ end
    val unchanged = starts.zip(ends).map { (from, to) => Piece(content.substring(from, to), false) }
    def lines(changed: List[Piece]) = splitLines(intercalate(unchanged, changed))

    val before = lines(edits.map { e => Piece(content.substring(e.at.from, e.at.to), true) })
    val after = lines(edits.map { e => Piece(e.text, true) })

    // whole lines that stay the same
    val prefix = same(before, after)
    val suffix = same(before.drop(prefix).reverse, after.drop(prefix).reverse)

    val line = edits.head.at.range.from.line
    def changes(lines: List[List[Piece]], kind: Kind, offset: Int) =
      lines.zipWithIndex.drop(prefix).dropRight(suffix).map { (pieces, i) => Change(Position(line + offset + i, 1, source), kind, pieces) }

    val removed = changes(before, Kind.Removed, 0)
    val added = changes(after, Kind.Added, shift)
    def context(i: Int) = kept(source, line + i, text(before(i)))

    val shown =
      if (removed.nonEmpty) removed ++ added
      // lines are only added: also show the line before them, or else the one after
      else if (prefix > 0) context(prefix - 1) :: added
      else added :+ context(0)

    val original = shown.filter { c => c.kind != Kind.Added }.map { c => c.at.line }
    (Hunk(original.head, original.last, shown), after.size - before.size)
  }

  private def text(pieces: List[Piece]): String = pieces.map { p => p.text }.mkString

  private def same(before: List[List[Piece]], after: List[List[Piece]]): Int =
    before.zip(after).takeWhile { (b, a) => text(b) == text(a) }.size

  private def splitLines(pieces: List[Piece]): List[List[Piece]] =
    pieces.foldLeft(List(List.empty[Piece])) { (lines, piece) =>
      val parts = piece.text.split("\n", -1).toList.map { s => Piece(s, piece.isChanged) }
      lines.init ++ ((lines.last :+ parts.head) :: parts.tail.map { p => List(p) })
    }
}
