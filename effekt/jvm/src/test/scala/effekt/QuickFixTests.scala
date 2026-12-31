package effekt

import effekt.source.Span
import effekt.util.messages.*
import kiama.util.StringSource

import sbt.io.*
import sbt.io.syntax.*

class QuickFixTests extends munit.FunSuite {
  object driver extends effekt.Driver

  // frontend only
  def diagnostics(name: String, content: String): List[Diagnostic] = {
    val configs = driver.createConfig(Seq("--server", "--Koutput", "string"))
    configs.verify()
    driver.compileString(name, content, configs)
    driver.messaging.get.toList
  }

  def claim(d: Diagnostic): String = d.reason.show.map(_.toString).mkString("\n")

  def fixes(d: Diagnostic): List[List[Edit]] =
    d.subdiagnostics.collect { case Subdiagnostic.Help(_, edits) if edits.nonEmpty => edits }

  def applied(edits: List[Edit], content: String): String =
    edits.sortBy { e => e.at.from }.foldRight(content) { case (Edit(at, text), content) => content.patch(at.from, text, at.to - at.from) }

  def fixed(content: String): List[String] =
    diagnostics("test.effekt", content).flatMap(fixes).map { edits => applied(edits, content) }

  test("call a constructor") {
    assertEquals(
      fixed("type Color { Red() }\ndef main() = { val c: Color = Red; () }"),
      List("type Color { Red() }\ndef main() = { val c: Color = Red(); () }"))
  }

  test("box or call a function") {
    assertEquals(
      fixed("def f(): Int = 1\ndef main() = { val x = f; () }"),
      List("def f(): Int = 1\ndef main() = { val x = box f; () }", "def f(): Int = 1\ndef main() = { val x = f(); () }"))
  }

  test("box an object") {
    assertEquals(
      fixed("interface I { def op(): Unit }\ndef main() = { val x = new I { def op() = () }; () }"),
      List("interface I { def op(): Unit }\ndef main() = { val x = box new I { def op() = () }; () }"))
  }

  test("only code that the user wrote is edited") {
    val span = Span(StringSource("f"), 0, 1)
    assertEquals(Edits { insertAfter(span, "()") }.size, 1)
    assertEquals(Edits { insertAfter(span, "()"); insertAfter(span.synthesized, "()") }, Nil)
  }

  // In every neg test, applying a fix makes its diagnostic disappear
  (file("examples") / "neg" ** "*.effekt").get().sortBy(_.getPath).foreach { f =>
    test(f.getPath) {
      val content = IO.read(f)
      val before = diagnostics(f.getPath, content)
      def count(d: Diagnostic, in: List[Diagnostic]) = in.count { other => claim(other) == claim(d) }

      for { d <- before; edits <- fixes(d) } {
        val after = diagnostics(f.getPath, applied(edits, content))
        assert(count(d, after) < count(d, before), s"Still reported: ${claim(d)}\nafter ${edits.map(_.text)}")
      }
    }
  }
}
