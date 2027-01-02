package effekt
package util

import effekt.context.{Annotations, Context}
import effekt.source.Span
import effekt.symbols.builtins

class TaskTests extends munit.FunSuite {
  // like modules, which have fresh symbols each time we check them
  class Result(val dependencies: List[Result])

  class Results {
    private val driver = new Driver {}
    given Context = driver.context

    var timestamps: Map[String, Long] = Map.empty.withDefaultValue(0)
    var whileRunning: String => Unit = _ => ()

    private val dependencies = Map(
      "a" -> Nil,
      "b" -> List("a"),
      "main" -> List("a", "b"))

    private object check extends Task[String, Result] {
      val taskName = "check"
      def run(input: String)(implicit C: Context) = {
        whileRunning(input)
        Some(Result(dependencies(input).flatMap { name => this(name) }))
      }
      def fingerprint(key: String) = timestamps(key)
    }

    def apply(name: String): Result = check(name).get
  }

  test("results are reused if nothing changed") {
    val results = Results()
    val main = results("main")
    results("a")
    assert(results("main") eq main)
  }

  test("results are recomputed if a dependency changed") {
    val results = Results()
    val main = results("main")
    results.timestamps += "a" -> 1
    assert(results("main") ne main)
  }

  test("results are not reused with another result of a dependency") {
    val results = Results()
    results("b")

    // `a` changes, is needed, and then changes back
    results.timestamps += "a" -> 1
    results("a")
    results.timestamps += "a" -> 0

    val List(a, b) = results("main").dependencies: @unchecked
    assert(b.dependencies.head eq a)
  }

  test("results are recomputed if a dependency changed while it was computed") {
    val results = Results()
    results.whileRunning = name => if (name == "a") results.timestamps += "a" -> 1
    val main = results("main")
    assert(results("main") ne main)
  }

  test("only the annotations of the last run are kept") {
    val driver = new Driver {}
    given C: Context = driver.context
    var timestamp = 0L

    object annotate extends Task[String, source.Tree] {
      val taskName = "annotate"
      def run(input: String)(implicit C: Context) = {
        val tree = source.UnitLit(Span.missing)
        C.annotate(Annotations.InferredValueType, tree, builtins.TUnit)
        Some(tree)
      }
      def fingerprint(key: String) = timestamp
    }

    val List(a, b) = List("a", "b").map { name => annotate(name).get }: @unchecked
    timestamp = 1
    val again = annotate("a").get

    assertEquals(C.inferredTypeOption(a), None)
    assertEquals(C.inferredTypeOption(b), Some(builtins.TUnit))
    assertEquals(C.inferredTypeOption(again), Some(builtins.TUnit))
  }
}
