package effekt
package core

import effekt.core.optimizer.*

import effekt.symbols

class OptimizerTests extends CoreTests {

  val mainSymbol = Id("main")

  def assertTransformsTo(
    input: String,
    transformed: String,
    names: Names = Names(defaultNames + ("main" -> mainSymbol))
  )(transform: ModuleDecl => ModuleDecl)(using munit.Location) = {
    val moduleHeader =
      """module test
        |
        |""".stripMargin
    val pInput = parse(moduleHeader + input, "input", names)
    val pExpected = parse(moduleHeader + transformed, "expected", names)

    // the parser is not assigning symbols correctly, so we need to run renamer first
    val renamer = TestRenamer(names)
    val renamed = renamer(pInput)

    val obtained = transform(renamed)
    assertAlphaEquivalent(obtained, pExpected, "Not transformed to")
  }

  def removeUnused(input: String, expected: String)(using munit.Location) =
    assertTransformsTo(input, expected) { tree =>
      Deadcode.remove(Set(mainSymbol), tree)
    }

  def removeTailResumptions(input: String, expected: String)(using munit.Location) =
    assertTransformsTo(input, expected) { tree => StaticResumptions(tree) }


  def normalizeWith(policy: InliningPolicy)(input: String, expected: String)(using munit.Location) =
    assertTransformsTo(input, expected) { tree =>
      val anfed = BindSubexpressions.transform(tree)
      val normalized = Normalizer.normalize(Set(mainSymbol), anfed, policy)
      Deadcode.remove(mainSymbol, normalized)
    }

  def normalize(input: String, expected: String)(using munit.Location) =
    normalizeWith(Unique(threshold = 50))(input, expected)

  test("toplevel"){
    val input =
      """ def foo = { () => return 42 }
        | def main = { () => return 42 }
        |""".stripMargin

    val expected =
      """ def main = { () => return 42 }
        |""".stripMargin

    removeUnused(input, expected)
  }

  test("transitive (length 3)"){
    val input =
      """ def foo = { () => return 42 }
        | def bar = { () => (foo : () => Unit @ {})() }
        | def baz = { () => (bar : () => Unit @ {})() }
        | def bam = { () => (baz : () => Unit @ {})() }
        | def main = { () => (bam : () => Unit @ {})() }
        |""".stripMargin

    removeUnused(input, input)
  }

  test("recursive (unused)"){
    val input =
      """ def foo = { () => (bar : () => Unit @ {})() }
        | def bar = { () => (foo : () => Unit @ {})() }
        | def main = { () => return 42 }
        |""".stripMargin

    val expected =
      """ def main = { () => return 42 }
        |""".stripMargin

    removeUnused(input, expected)
  }

  test("recursive used"){
    val input =
      """ def foo = { () => (bar : () => Unit @ {})() }
        | def bar = { () => (foo : () => Unit @ {})() }
        | def main = { () => (foo : () => Unit @ {})() }
        |""".stripMargin

    removeUnused(input, input)
  }

  test("nested all removed"){
    val input =
      """ def main = { () =>
        |   def foo = { () => return 1 }
        |   return 2
        | }
        |""".stripMargin

    val expected =
      """ def main = { () => return 2 }
        |""".stripMargin

    removeUnused(input, expected)
  }
  // let y = !(println: (String) => Unit @ {io})("hello")
  test("drop pure let expressions"){
    val input =
      """ def main = { () =>
        |   let x = (add : (Int, Int) => Int @ {})(1, 2)
        |   let ! y = (println: (String) => Unit @ {io})("hello")
        |   let z = 7
        |   return z:Int
        | }
        |""".stripMargin

    val expected =
      """ def main = { () =>
        |   let ! y = (println: (String) => Unit @ {io})("hello")
        |   let z = 7
        |   return z:Int
        | }
        |""".stripMargin

    removeUnused(input, expected)
  }

  test("pseudo recursive"){
    val input =
      """ def bar = { () => return 1 }
        | def main = { () =>
        |   def foo = { () => (bar : () => Unit @ {})() }
        |   def bar = { () => return 2 }
        |   (foo : () => Unit @ {})()
        | }
        |""".stripMargin


    val expected =
      """ def bar = { () => return 1 }
        | def main = { () =>
        |   def foo = { () => (bar : () => Unit @ {})() }
        |   (foo : () => Unit @ {})()
        | }
        |""".stripMargin

    removeUnused(input, expected)
  }

  test("inline toplevel"){
    val input =
      """ def foo = { () => return 42 }
        | def main = { () => (foo : () => Int @ {})() }
        |""".stripMargin

    val expected =
      """ def main = { () => return 42 }
        |""".stripMargin

    normalize(input, expected)
  }

  test("inline with argument"){
    val input =
      """ def foo = { (n: Int) => return n:Int }
        | def main = { () => (foo : (Int) => Int @ {})(42) }
        |""".stripMargin

    val expected =
      """ def main = { () => return 42 }
        |""".stripMargin

    normalize(input, expected)
  }

  test("multiple return values are bound positionally"){
    val input =
      """ def main = { () =>
        |   val a, b = return 1, 2;
        |   return b:Int, a:Int
        | }
        |""".stripMargin

    val expected =
      """ def main = { () =>
        |   let a = 1
        |   let b = 2
        |   return b:Int, a:Int
        | }
        |""".stripMargin

    normalize(input, expected)
  }

  test("inline function with multiple return values"){
    val input =
      """ def swap = { (x: Int, y: Int) => return y:Int, x:Int }
        | def main = { () =>
        |   val a, b = (swap : (Int, Int) => (Int, Int) @ {})(1, 2);
        |   return a:Int
        | }
        |""".stripMargin

    val expected =
      """ def main = { () =>
        |   let a = 2
        |   return a:Int
        | }
        |""".stripMargin

    normalize(input, expected)
  }

  test("inline higher order function"){
    val input =
      """ def foo = { (n: Int) => return n:Int }
        | def hof = { (){f : (Int) => Int} =>
        |   (f : (Int) => Int @ {f})(1)
        | }
        | def main = { () =>
        |   (hof : (){f : (Int) => Int} => Int @ {})(){ (foo : (Int) => Int @ {}) }
        | }
        |""".stripMargin

    val expected =
      """ def main = { () => return 1 }
        |""".stripMargin

    normalize(input, expected)
  }

  test("fully inline higher order function"){
    val input =
      """ def foo = { (n: Int) => return n:Int }
        | def hof = { (){f : (Int) => Int} =>
        |   (f : (Int) => Int @ {f})(1)
        | }
        | def main = { () =>
        |   (hof : (){f : (Int) => Int} => Int @ {})(){ (foo : (Int) => Int @ {}) }
        | }
        |""".stripMargin

    val expected =
      """ def main = { () => return 1 }
        |""".stripMargin

    normalize(input, expected)
  }


  test("used once is inlined even when the threshold forbids it") {
    val input =
      """ def foo = { () => return 42 }
        | def main = { () => (foo : () => Int @ {})() }
        |""".stripMargin

    val expected =
      """ def main = { () => return 42 }
        |""".stripMargin

    normalizeWith(Default(threshold = 0, onceLimit = None, carryingLimit = 0))(input, expected)
  }

  test("used once is not inlined once it exceeds the once-limit") {
    val input =
      """ def foo = { () => return 42 }
        | def main = { () => (foo : () => Int @ {})() }
        |""".stripMargin

    normalizeWith(Default(threshold = 0, onceLimit = Some(0), carryingLimit = 0))(input, input)
  }

  test("an object argument is known, so the callee is inlined") {
    val input =
      """ interface Foo { op: () => Int }
        | def main = { () => ({ (){f: Foo} => (f : Foo @ {f}).op : () => Int () })(){ new Foo { def op() = return 42 } } }
        |""".stripMargin

    val expected =
      """ def main = { () => def op = { () => return 42 } (op : () => Int @ {})() }
        |""".stripMargin

    normalizeWith(Default(threshold = 0, onceLimit = Some(0), carryingLimit = 0))(input, expected)
  }

  test("a block variable argument is not known, so the callee is kept") {
    val input =
      """ interface Foo { op: () => Int }
        | def main = { (){g: Foo} => ({ (){f: Foo} => (f : Foo @ {f}).op : () => Int () })(){ (g : Foo @ {g}) } }
        |""".stripMargin

    normalizeWith(Default(threshold = 0, onceLimit = Some(0), carryingLimit = 0))(input, input)
  }

  test("a reset with multiple answers is inlined") {
    val input =
      """ def foo = { () => reset { (){p: Prompt[(Int, Bool) @ {}]} => shift (p : Prompt[(Int, Bool) @ {}] @ {p}) { {k: Resume[(Int, Bool) @ {p}, (Int, Bool) @ {}]} => resume (k : Resume[(Int, Bool) @ {p}, (Int, Bool) @ {}] @ {}) { return 1, true } } } }
        | def main = { () => (foo : () => (Int, Bool) @ {})() }
        |""".stripMargin

    val expected =
      """ def main = { () => reset { (){p: Prompt[(Int, Bool) @ {}]} => shift (p : Prompt[(Int, Bool) @ {}] @ {p}) { {k: Resume[(Int, Bool) @ {p}, (Int, Bool) @ {}]} => resume (k : Resume[(Int, Bool) @ {p}, (Int, Bool) @ {}] @ {}) { return 1, true } } } }
        |""".stripMargin

    normalizeWith(Default(threshold = 0, onceLimit = None, carryingLimit = 0))(input, expected)
  }

  test("a used-once block that installs a scope is inlined where no prompt encloses it") {
    val input =
      """ def foo = { () => reset { (){p: Prompt[Int @ {}]} => shift (p : Prompt[Int @ {}] @ {p}) { {k: Resume[Int @ {p}, Int @ {}]} => resume (k : Resume[Int @ {p}, Int @ {}] @ {}) { return 1 } } } }
        | def main = { () => (foo : () => Int @ {})() }
        |""".stripMargin

    val expected =
      """ def main = { () => reset { (){p: Prompt[Int @ {}]} => shift (p : Prompt[Int @ {}] @ {p}) { {k: Resume[Int @ {p}, Int @ {}]} => resume (k : Resume[Int @ {p}, Int @ {}] @ {}) { return 1 } } } }
        |""".stripMargin

    normalizeWith(Default(threshold = 0, onceLimit = None, carryingLimit = 0))(input, expected)
  }

  test("the same block is kept when the call site is already under a prompt") {
    val input =
      """ def foo = { () => reset { (){p: Prompt[Int @ {}]} => shift (p : Prompt[Int @ {}] @ {p}) { {k: Resume[Int @ {p}, Int @ {}]} => resume (k : Resume[Int @ {p}, Int @ {}] @ {}) { return 1 } } } }
        | def main = { () => reset { (){q: Prompt[Int @ {}]} => shift (q : Prompt[Int @ {}] @ {q}) { {j: Resume[Int @ {q}, Int @ {}]} => resume (j : Resume[Int @ {q}, Int @ {}] @ {}) { (foo : () => Int @ {})() } } } }
        |""".stripMargin

    normalizeWith(Default(threshold = 0, onceLimit = None, carryingLimit = 0))(input, input)
  }

  test("a known argument discounts the call, so an over-budget callee is inlined") {
    val input =
      """ def foo = { (b: Bool) => if (b: Bool) { return 1 } else { return 2 } }
        | def main = { () => (foo : (Bool) => Int @ {})(true) }
        |""".stripMargin

    val expected =
      """ def main = { () => return 1 }
        |""".stripMargin

    normalizeWith(Default(threshold = 4, onceLimit = Some(0), carryingLimit = 0))(input, expected)
  }

  test("an unknown argument earns no discount, so the same callee is kept") {
    val input =
      """ def foo = { (b: Bool) => if (b: Bool) { return 1 } else { return 2 } }
        | def main = { (x: Bool) => (foo : (Bool) => Int @ {})(x: Bool) }
        |""".stripMargin

    normalizeWith(Default(threshold = 4, onceLimit = Some(0), carryingLimit = 0))(input, input)
  }

  test("an aborting shift in tail position of its prompt becomes what it aborts with") {
    val input =
      """ def main = { (b: Bool) => reset { (){p: Prompt[Int @ {}]} => if (b: Bool) { return 1 } else { shift (p : Prompt[Int @ {}] @ {p}) { {k: Resume[Int @ {p}, Int @ {}]} => return 2 } } } }
        |""".stripMargin

    val expected =
      """ def main = { (b: Bool) => reset { (){p: Prompt[Int @ {}]} => if (b: Bool) { return 1 } else { return 2 } } }
        |""".stripMargin

    removeTailResumptions(input, expected)
  }

  test("a binder does not end tail position, so the abort behind one is still removed") {
    val input =
      """ def main = { () => reset { (){p: Prompt[Int @ {}]} => let y = 7 shift (p : Prompt[Int @ {}] @ {p}) { {k: Resume[Int @ {p}, Int @ {}]} => return 2 } } }
        |""".stripMargin

    val expected =
      """ def main = { () => reset { (){p: Prompt[Int @ {}]} => let y = 7 return 2 } }
        |""".stripMargin

    removeTailResumptions(input, expected)
  }

  test("a nested prompt stands between the abort and the prompt it names") {
    val input =
      """ def main = { () => reset { (){p: Prompt[Int @ {}]} => reset { (){q: Prompt[Int @ {p}]} => shift (p : Prompt[Int @ {}] @ {p}) { {k: Resume[Int @ {p}, Int @ {}]} => return 2 } } } }
        |""".stripMargin

    removeTailResumptions(input, input)
  }

  test("a tail resumption crosses a variable its body cannot observe") {
    val input =
      """ def main = { () => reset { (){p: Prompt[Int @ {}]} => shift (p : Prompt[Int @ {}] @ {p}) { {k: Resume[Int @ {p}, Int @ {}]} => var r @ c = 1; resume (k : Resume[Int @ {p}, Int @ {}] @ {}) { return 2 } } } }
        |""".stripMargin

    val expected =
      """ def main = { () => reset { (){p: Prompt[Int @ {}]} => var r @ c = 1; return 2 } }
        |""".stripMargin

    removeTailResumptions(input, expected)
  }

  test("a resumption reached through a block that is only ever tail-called") {
    val input =
      """ def main = { () => reset { (){p: Prompt[Int @ {}]} => shift (p : Prompt[Int @ {}] @ {p}) { {k: Resume[Int @ {p}, Int @ {}]} => def w = { () => resume (k : Resume[Int @ {p}, Int @ {}] @ {}) { return 1 } } (w : () => Int @ {})() } } }
        |""".stripMargin

    val expected =
      """ def main = { () => reset { (){p: Prompt[Int @ {}]} => def w = { () => return 1 } (w : () => Int @ {p})() } }
        |""".stripMargin

    removeTailResumptions(input, expected)
  }

  test("a function whose shift is removed captures what the stack below the prompt provides") {
    val input =
      """ def main = { (){b: () => Int} => reset { (){p @ pc: Prompt[Int @ {b}]} => def f = { () => shift (p : Prompt[Int @ {b}] @ {pc}) { {k: Resume[Int @ {pc}, Int @ {b}]} => val x = (b : () => Int @ {b})(); resume (k : Resume[Int @ {pc}, Int @ {b}] @ {b}) { return x:Int } } } (f : () => Int @ {pc})() } }
        |""".stripMargin

    val expected =
      """ def main = { (){b: () => Int} => reset { (){p @ pc: Prompt[Int @ {b}]} => def f = { () => val x = (b : () => Int @ {b})(); return x:Int } (f : () => Int @ {pc, b})() } }
        |""".stripMargin

    removeTailResumptions(input, expected)
  }

  test("a function that resumes captures what it resumes with, once the shift is removed") {
    val input =
      """ def main = { (){b: () => Int} => reset { (){p @ pc: Prompt[Int @ {}]} => val y = shift (p : Prompt[Int @ {}] @ {pc}) { {k: Resume[Int @ {pc, b}, Int @ {}]} => def w = { () => resume (k : Resume[Int @ {pc, b}, Int @ {}] @ {}) { (b : () => Int @ {b})() } } (w : () => Int @ {})() }; return y:Int } }
        |""".stripMargin

    val expected =
      """ def main = { (){b: () => Int} => reset { (){p @ pc: Prompt[Int @ {}]} => val y = { def w = { () => (b : () => Int @ {b})() } (w : () => Int @ {pc, b})() }; return y:Int } }
        |""".stripMargin

    removeTailResumptions(input, expected)
  }

  test("nothing captures a prompt that was removed") {
    val input =
      """ def main = { (){b: () => Int} => reset { (){p @ pc: Prompt[Int @ {b}]} => def f = { () => (b : () => Int @ {b})() } (f : () => Int @ {pc, b})() } }
        |""".stripMargin

    val expected =
      """ def main = { (){b: () => Int} => def f = { () => (b : () => Int @ {b})() } (f : () => Int @ {b})() }
        |""".stripMargin

    removeUnused(input, expected)
  }

  test("an abort behind a joinpoint in a tail-called worker is still in tail position") {
    val input =
      """ def main = { (b: Bool) => reset { (){p: Prompt[Int @ {}]} => def go = { (i: Int) => def k = { (x: Int) => (go : (Int) => Int @ {})(x: Int) } if (b: Bool) { shift (p : Prompt[Int @ {}] @ {p}) { {r: Resume[Int @ {p}, Int @ {}]} => return 2 } } else { (k : (Int) => Int @ {})(i: Int) } } (go : (Int) => Int @ {})(1) } }
        |""".stripMargin

    val expected =
      """ def main = { (b: Bool) => reset { (){p: Prompt[Int @ {}]} => def go = { (i: Int) => def k = { (x: Int) => (go : (Int) => Int @ {})(x: Int) } if (b: Bool) { return 2 } else { (k : (Int) => Int @ {})(i: Int) } } (go : (Int) => Int @ {})(1) } }
        |""".stripMargin

    removeTailResumptions(input, expected)
  }

  test("a shift at its delimiter is erased although one of its exits returns") {
    val input =
      """ def main = { (b: Bool) => reset { (){p: Prompt[Int @ {}]} => shift (p : Prompt[Int @ {}] @ {p}) { {k: Resume[Int @ {p}, Int @ {}]} => if (b: Bool) { resume (k : Resume[Int @ {p}, Int @ {}] @ {}) { return 1 } } else { return 2 } } } }
        |""".stripMargin

    val expected =
      """ def main = { (b: Bool) => reset { (){p: Prompt[Int @ {}]} => if (b: Bool) { return 1 } else { return 2 } } }
        |""".stripMargin

    removeTailResumptions(input, expected)
  }

  test("a resumption handed to a tail-called block is not a tail resumption") {
    val input =
      """ def main = { () => reset { (){p: Prompt[Int @ {}]} => shift (p : Prompt[Int @ {}] @ {p}) { {k: Resume[Int @ {p}, Int @ {}]} => def w = { (){r: Resume[Int @ {p}, Int @ {}]} => return 1 } (w : (){r: Resume[Int @ {p}, Int @ {}]} => Int @ {})(){ (k : Resume[Int @ {p}, Int @ {}] @ {}) } } } }
        |""".stripMargin

    removeTailResumptions(input, input)
  }

  test("a resumption under a nested prompt nobody resumes into is erased at the delimiter") {
    val input =
      """ def main = { () => reset { (){p: Prompt[Int @ {}]} => shift (p : Prompt[Int @ {}] @ {p}) { {k: Resume[Int @ {p}, Int @ {}]} => reset { (){q: Prompt[Int @ {}]} => def f = { () => shift (q : Prompt[Int @ {}] @ {q}) { {j: Resume[Int @ {q}, Int @ {}]} => return 0 } } val a = (f : () => Int @ {q})(); resume (k : Resume[Int @ {p}, Int @ {}] @ {}) { return a:Int } } } } }
        |""".stripMargin

    val expected =
      """ def main = { () => reset { (){p: Prompt[Int @ {}]} => reset { (){q: Prompt[Int @ {}]} => def f = { () => shift (q : Prompt[Int @ {}] @ {q}) { {j: Resume[Int @ {q}, Int @ {}]} => return 0 } } val a = (f : () => Int @ {q})(); return a:Int } } }
        |""".stripMargin

    removeTailResumptions(input, expected)
  }

  test("a block that closed over the prompt must not be called in the rebuilt frames either") {
    val input =
      """ def main = { () => reset { (){p: Prompt[Int @ {}]} => def f = { () => shift (p : Prompt[Int @ {}] @ {p}) { {i: Resume[Int @ {p}, Int @ {}]} => return 0 } } val x = shift (p : Prompt[Int @ {}] @ {p}) { {k: Resume[Int @ {p}, Int @ {}]} => val a = resume (k : Resume[Int @ {p}, Int @ {}] @ {}) { return 1 }; return 7 }; val z = (f : () => Int @ {p})(); return z:Int } }
        |""".stripMargin

    removeTailResumptions(input, input)
  }

  test("a var between the delimiter and the shift cannot be copied, so a resumption that is not tail is kept") {
    val input =
      """ def main = { () => reset { (){p: Prompt[Int @ {}]} => var r @ c = 1; val x = shift (p : Prompt[Int @ {}] @ {p}) { {k: Resume[Int @ {p}, Int @ {}]} => val a = resume (k : Resume[Int @ {p}, Int @ {}] @ {}) { return 1 }; return a:Int }; return x:Int } }
        |""".stripMargin

    removeTailResumptions(input, input)
  }

  test("a block that closed over the prompt must not run inside the join point, so the shift is kept") {
    val input =
      """ def main = { () => reset { (){p: Prompt[Int @ {}]} => def f = { () => shift (p : Prompt[Int @ {}] @ {p}) { {i: Resume[Int @ {p}, Int @ {}]} => return 0 } } val x = shift (p : Prompt[Int @ {}] @ {p}) { {k: Resume[Int @ {p}, Int @ {}]} => val a = resume (k : Resume[Int @ {p}, Int @ {}] @ {}) { (f : () => Int @ {p})() }; return a:Int }; return x:Int } }
        |""".stripMargin

    removeTailResumptions(input, input)
  }

  test("a block that closed over the prompt through its capture must not run inside the join point") {
    val input =
      """ def main = { () => reset { (){p @ pc: Prompt[Int @ {}]} => def f = { () => shift (p : Prompt[Int @ {}] @ {pc}) { {i: Resume[Int @ {pc}, Int @ {}]} => return 0 } } val x = shift (p : Prompt[Int @ {}] @ {pc}) { {k: Resume[Int @ {pc}, Int @ {}]} => val a = resume (k : Resume[Int @ {pc}, Int @ {}] @ {}) { (f : () => Int @ {pc})() }; return 7 }; return x:Int } }
        |""".stripMargin

    removeTailResumptions(input, input)
  }

  test("a call carrying a capability to a prompt we are inside of is inlined past the normal budget") {
    val input =
      """ interface Exc { raise: () => Int }
        | def foo = { (){e: Exc} => (e : Exc @ {e}).raise : () => Int () }
        | def main = { () => reset { (){p: Prompt[Int @ {}]} => def e = new Exc { def raise() = shift (p : Prompt[Int @ {}] @ {p}) { {k: Resume[Int @ {p}, Int @ {}]} => return 1 } } (foo : (){e : Exc} => Int @ {})(){ (e : Exc @ {e}) } } }
        |""".stripMargin

    // `foo` is inlined although it is over the "normal" budget (but inside the carryingLimit)
    val expected =
      """ def main = { () => reset { (){p: Prompt[Int @ {}]} => def raise = { () => shift (p : Prompt[Int @ {}] @ {p}) { {k: Resume[Int @ {p}, Int @ {}]} => return 1 } } (raise : () => Int @ {p})() } }
        |""".stripMargin

    normalizeWith(Default(threshold = 0, onceLimit = Some(0), carryingLimit = 100))(input, expected)
  }

  test("a call carrying a capability to a prompt we are inside of is kept when the carrying budget does not reach it") {
    val input =
      """ interface Exc { raise: () => Int }
        | def foo = { (){e: Exc} => (e : Exc @ {e}).raise : () => Int () }
        | def main = { () => reset { (){p: Prompt[Int @ {}]} => def e = new Exc { def raise() = shift (p : Prompt[Int @ {}] @ {p}) { {k: Resume[Int @ {p}, Int @ {}]} => return 1 } } (foo : (){e : Exc} => Int @ {})(){ (e : Exc @ {e}) } } }
        |""".stripMargin

    normalizeWith(Default(threshold = 0, onceLimit = Some(0), carryingLimit = 0))(input, input)
  }

  // only the Normalizer, no Deadcode
  def normalizeOnly(input: String, expected: String)(using munit.Location) =
    assertTransformsTo(input, expected) { tree =>
      Normalizer.normalize(Set(mainSymbol), BindSubexpressions.transform(tree), Unique(threshold = 50))
    }

  test("a match without clauses is its default") {
    val input =
      """ type Data { A() B() }
        | def main = { (x: Data) => x:Data match [Int] {} else { return 1 } }
        |""".stripMargin

    val expected =
      """ type Data { A() B() }
        | def main = { (x: Data) => return 1 }
        |""".stripMargin

    normalizeOnly(input, expected)
  }

  test("a match whose clauses cover every constructor loses its default") {
    val input =
      """ type Data { A() B() }
        | def main = { (x: Data) => x:Data match [Int] { A: { () => return 1 } B: { () => return 2 } } else { return 3 } }
        |""".stripMargin

    val expected =
      """ type Data { A() B() }
        | def main = { (x: Data) => x:Data match [Int] { A: { () => return 1 } B: { () => return 2 } } }
        |""".stripMargin

    normalizeOnly(input, expected)
  }

  test("a match whose clauses miss a constructor keeps its default") {
    val input =
      """ type Data { A() B() }
        | def main = { (x: Data) => x:Data match [Int] { A: { () => return 1 } } else { return 3 } }
        |""".stripMargin

    normalizeOnly(input, input)
  }

  test("a clause for a constructor that is never made is removed, the default is kept") {
    val input =
      """ type Data { A() B() }
        | def main = { () => make Data A() match [Int] { A: { () => return 1 } B: { () => return 2 } } else { return 3 } }
        |""".stripMargin

    val expected =
      """ type Data { A() }
        | def main = { () => make Data A() match [Int] { A: { () => return 1 } } else { return 3 } }
        |""".stripMargin

    removeUnused(input, expected)
  }

  test("a match that loses all of its clauses is its default") {
    val input =
      """ type Data { A() B() }
        | def main = { () => make Data A() match [Int] { B: { () => return 1 } } else { return 2 } }
        |""".stripMargin

    val expected =
      """ type Data { A() }
        | def main = { () => return 2 }
        |""".stripMargin

    removeUnused(input, expected)
  }

  def dropBindings(input: String, expected: String)(using munit.Location) =
    assertTransformsTo(input, expected) { tree => DropBindings(Set(mainSymbol), tree) }

  test("a value used once is dropped into its use") {
    val input =
      """ def main = { (x: Int) =>
        |   let y = (add : (Int, Int) => Int @ {})(x: Int, 1)
        |   return y:Int
        | }
        |""".stripMargin

    val expected =
      """ def main = { (x: Int) => return (add : (Int, Int) => Int @ {})(x: Int, 1) }
        |""".stripMargin

    dropBindings(input, expected)
  }

  test("a value used once inside a function is kept, since the function may run many times") {
    val input =
      """ def main = { (x: Int) =>
        |   let n = (add : (Int, Int) => Int @ {})(x: Int, 1)
        |   def go = { (i: Int) => return n:Int }
        |   (go : (Int) => Int @ {})(0)
        | }
        |""".stripMargin

    dropBindings(input, input)
  }

  test("a value used once inside a reset is dropped, since its body runs in place") {
    val input =
      """ def main = { (x: Int) =>
        |   let n = (add : (Int, Int) => Int @ {})(x: Int, 1)
        |   reset { (){p: Prompt[Int @ {}]} => return n:Int }
        | }
        |""".stripMargin

    val expected =
      """ def main = { (x: Int) =>
        |   reset { (){p: Prompt[Int @ {}]} => return (add : (Int, Int) => Int @ {})(x: Int, 1) }
        | }
        |""".stripMargin

    dropBindings(input, expected)
  }

  test("a value used once inside a region is dropped, since its body runs in place") {
    val input =
      """ def main = { (x: Int) =>
        |   let n = (add : (Int, Int) => Int @ {})(x: Int, 1)
        |   region { (){r: Region} => return n:Int }
        | }
        |""".stripMargin

    val expected =
      """ def main = { (x: Int) =>
        |   region { (){r: Region} => return (add : (Int, Int) => Int @ {})(x: Int, 1) }
        | }
        |""".stripMargin

    dropBindings(input, expected)
  }

  test("a value used once inside an applied literal is dropped, since it runs in place") {
    val input =
      """ def main = { (x: Int) =>
        |   let n = (add : (Int, Int) => Int @ {})(x: Int, 1)
        |   ({ (y: Int) => return n:Int })(1)
        | }
        |""".stripMargin

    val expected =
      """ def main = { (x: Int) =>
        |   ({ (y: Int) => return (add : (Int, Int) => Int @ {})(x: Int, 1) })(1)
        | }
        |""".stripMargin

    dropBindings(input, expected)
  }

  test("a value used once inside a block argument is kept") {
    val input =
      """ def main = { (x: Int) =>
        |   let n = (add : (Int, Int) => Int @ {})(x: Int, 1)
        |   (each : (){f: () => Int} => Int @ {})(){ () => return n:Int }
        | }
        |""".stripMargin

    dropBindings(input, input)
  }

  test("a value used once inside an operation is kept") {
    val input =
      """ interface Foo { op: () => Int }
        | def main = { (x: Int) =>
        |   let n = (add : (Int, Int) => Int @ {})(x: Int, 1)
        |   def f = new Foo { def op() = return n:Int }
        |   (f : Foo @ {}).op : () => Int ()
        | }
        |""".stripMargin

    dropBindings(input, input)
  }

  test("a value used once in a match clause is dropped, since the clause runs at most once") {
    val input =
      """ type Data { A() B() }
        | def main = { (d: Data, x: Int) =>
        |   let y = (add : (Int, Int) => Int @ {})(x: Int, 1)
        |   d:Data match [Int] { A: { () => return y:Int } B: { () => return 2 } }
        | }
        |""".stripMargin

    val expected =
      """ type Data { A() B() }
        | def main = { (d: Data, x: Int) =>
        |   d:Data match [Int] { A: { () => return (add : (Int, Int) => Int @ {})(x: Int, 1) } B: { () => return 2 } }
        | }
        |""".stripMargin

    dropBindings(input, expected)
  }
}
