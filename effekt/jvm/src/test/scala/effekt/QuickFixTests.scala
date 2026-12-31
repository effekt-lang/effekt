package effekt

import effekt.source.Span
import effekt.util.PlainMessaging
import effekt.util.messages.*
import kiama.util.StringSource

import sbt.io.*
import sbt.io.syntax.*

/**
 * Tests for which fixes the compiler offers and what they do.
 *
 * Every file in `examples/fixes` starts with a program with errors. 
 * `↑` marks the start and end of each one, or a single place if the error is one character long.
 * For every fix, a line follows with the markers of its error, counted from 0 like in [[LSPTests]], and its help.
 * Below that line is the program after the proposed, named fix:
 *
 *     /// FIX(0, 1): Use `box answer` to pass it as a value.
 *
 * Use `EFFEKT_UPDATE_CHECKFILES=1` to write everything but the first program.
 */
class QuickFixTests extends CheckFileTests {

  object driver extends effekt.Driver
  object plain extends PlainMessaging

  // frontend only
  def diagnostics(name: String, content: String): List[Diagnostic] = {
    val configs = driver.createConfig(Seq("--server", "--Koutput", "string"))
    configs.verify()
    driver.compileString(name, content, configs)
    driver.messaging.get.toList
  }

  def errors(name: String, content: String): List[Diagnostic] =
    diagnostics(name, content).filter { d => d.severity == Severity.Error }

  case class Fix(help: String, edits: List[Edit])

  def fixes(d: Diagnostic): List[Fix] =
    d.subdiagnostics.collect { case Subdiagnostic.Help(text, edits) if edits.nonEmpty => Fix(plain.message(text), edits) }

  def applied(edits: List[Edit], content: String): String =
    edits.sortBy { e => e.at.from }.foldRight(content) { case (Edit(at, text), content) => content.patch(at.from, text, at.to - at.from) }

  test("edits are applied together") {
    val content = "f(x, y)"
    def at(from: Int, to: Int) = Span(StringSource(content), from, to)
    val edits = Edits { insertAfter(at(5, 6), "()"); replace(at(2, 3), "long"); insertBefore(at(0, 1), "box ") }
    assertEquals(applied(edits, content), "box f(long, y())")
  }

  test("only code that the user wrote is edited") {
    val span = Span(StringSource("f"), 0, 1)
    assertEquals(Edits { insertAfter(span, "()") }.size, 1)
    assertEquals(Edits { insertAfter(span, "()"); insertAfter(span.synthesized, "()") }, Nil)
  }

  // What a fix does
  // ---------------
  case class Marker(line: Int, column: Int)

  def markers(d: Diagnostic): List[Marker] = {
    val range = d.range.getOrElse { fail(s"Has no position: ${plain.formatContent(d)}") }
    List(Marker(range.from.line, range.from.column), Marker(range.to.line, range.to.column - 1)).distinct
  }

  def marked(program: String, markers: List[Marker]): String =
    program.linesIterator.zipWithIndex.flatMap { case (line, index) =>
      val columns = markers.collect { case Marker(l, column) if l == index + 1 => column }
      if (columns.isEmpty) List(line)
      else List(line, (1 to columns.max).map { c => if (columns contains c) '↑' else ' ' }.mkString)
    }.mkString("\n")

  (file("examples") / "fixes" ** "*.fix").get().sortBy(_.getPath).foreach { f =>
    test(f.getPath) {
      val expected = IO.read(f)
      val program = expected.linesIterator.takeWhile { l => !l.startsWith("///") }.filterNot { l => l.contains('↑') }.mkString("\n").trim

      val before = errors(f.getPath, program)
      val all = before.flatMap(markers).distinct.sortBy { m => (m.line, m.column) }

      val sections = for { error <- before; fix <- fixes(error) } yield {
        val result = applied(fix.edits, program)
        val header = s"/// FIX(${markers(error).map(all.indexOf).mkString(", ")}): ${fix.help}"

        // The other errors may stay, but the fixed one is gone, and there are no new ones
        val others = before.filterNot { e => e eq error }.map(plain.formatContent)
        assertEquals(errors(f.getPath, result).map(plain.formatContent) diff others, Nil, s"After ${header}\n${result}")

        s"${header}\n${result}"
      }

      val obtained = (marked(program, all) :: sections).mkString("", "\n\n", "\n")
      assertCheckFile(f, "fix", obtained, Some(expected))
    }
  }

  // What every fix does
  // -------------------
  (file("examples") / "neg" ** "*.effekt").get().sortBy(_.getPath).foreach { f =>
    test(f.getPath) {
      val content = IO.read(f)
      val before = diagnostics(f.getPath, content)
      def count(d: Diagnostic, in: List[Diagnostic]) = in.count { other => plain.formatContent(other) == plain.formatContent(d) }

      for { d <- before; fix <- fixes(d) } {
        val after = diagnostics(f.getPath, applied(fix.edits, content))
        assert(!after.exists { d => d.phase.contains("parser") }, s"Does not parse after '${fix.help}'")
        assert(count(d, after) < count(d, before), s"Still reported after '${fix.help}': ${plain.formatContent(d)}")
      }
    }
  }
}
