package effekt
package util

import effekt.source.Span
import effekt.util.messages.*
import kiama.util.StringSource

class FixTests extends munit.FunSuite {

  object messaging extends ColoredMessaging { val escape = Style.plain }

  /** Each `(from, to)` replaces the first occurrence of `from`. */
  def assertFix(content: String, replacements: (String, String)*)(expected: String)(using munit.Location): Unit = {
    val code = content.stripMargin
    val source = StringSource(code, "test.effekt")
    val help = Subdiagnostics {
      messages.help(pretty"Fix it.") {
        replacements.foreach { (from, to) =>
          val at = code.indexOf(from)
          replace(Span(source, at, at + from.length), to)
        }
      }
    }
    val drawn = messaging.formatMessage(Diagnostic(Severity.Error, Some(Label(Span(source, 0, 1))), help, Message("Wrong."), None))
    assertNoDiff(drawn.linesIterator.dropWhile { l => !l.contains("* help") }.drop(1).mkString("\n"), expected.stripMargin)
  }

  test("a part of a line") {
    assertFix("""def f() = 1
                |def g() = f
                |""", "= f" -> "= f()")(
      """2  |  - def g() = f
        |2  |  + def g() = f()""")
  }

  test("two parts of the same line") {
    assertFix("f(1, 2)", "(1" -> "((1", "2)" -> "2))")(
      """1  |  - f(1, 2)
        |1  |  + f((1, 2))""")
  }

  test("a single line between two changes is shown") {
    assertFix("""f(
                |  1, 2
                |)""", "f(" -> "f((", "\n)" -> "\n))")(
      """1  |  - f(
        |1  |  + f((
        |2  |      1, 2
        |3  |  - )
        |3  |  + ))""")
  }

  test("more lines between two changes are left out") {
    assertFix("""f(
                |  1,
                |  2
                |)""", "f(" -> "f((", ")" -> "))")(
      """1  |  - f(
        |1  |  + f((
        |...
        |4  |  - )
        |4  |  + ))""")
  }

  test("changes in neighbouring lines") {
    assertFix("""a
                |b
                |""", "a" -> "x", "b" -> "y")(
      """1  |  - a
        |1  |  + x
        |2  |  - b
        |2  |  + y""")
  }

  test("only new lines: the line before them is shown") {
    assertFix("""x match {
                |  case A() => 1
                |}""", "=> 1" -> "=> 1\n  case B() => <>\n  case C() => <>")(
      """2  |      case A() => 1
        |3  |  +   case B() => <>
        |4  |  +   case C() => <>""")
  }

  test("new lines at the start of the file: the line after them is shown") {
    assertFix("def main() = ()", "def" -> "import list\ndef")(
      """1  |  + import list
        |1  |    def main() = ()""")
  }

  test("line numbers after new lines") {
    assertFix("""a
                |b
                |c
                |d
                |e""", "a" -> "a\nnew", "e" -> "f")(
      """1  |    a
        |2  |  + new
        |...
        |5  |  - e
        |6  |  + f""")
  }

  test("several lines become one") {
    assertFix("""if (true) {
                |  1
                |} else {
                |  2
                |}
                |""", "if (true) {\n  1\n} else {\n  2\n}" -> "1")(
      """1  |  - if (true) {
        |2  |  -   1
        |3  |  - } else {
        |4  |  -   2
        |5  |  - }
        |1  |  + 1""")
  }

  test("a line is removed: the line after it is shown") {
    assertFix("""a
                |b
                |c""", "b\n" -> "")(
      """2  |  - b
        |3  |    c""")
  }
}
