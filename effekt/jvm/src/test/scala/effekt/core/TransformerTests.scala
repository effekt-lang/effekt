package effekt.core

import effekt.*
import effekt.PhaseResult.CoreTransformed
import effekt.context.{Context, IOModuleDB}
import effekt.util.PlainMessaging
import kiama.util.StringSource

class TransformerTests extends CoreTests {

  object messaging extends PlainMessaging

  object context extends Context with IOModuleDB {
    val messaging = TransformerTests.this.messaging

    object frontend extends CompileToCore

    override lazy val compiler = frontend.asInstanceOf
  }

  def compile(program: String)(using munit.Location): ModuleDecl = {
    val config = new EffektConfig(Seq("--Koutput", "string"))
    config.verify()
    context.setup(config)

    context.frontend.Core(StringSource(program, "input.effekt"))(using context) match {
      case Some(CoreTransformed(_, _, _, core)) => core
      case None => fail(messaging.formatMessages(context.messaging.buffer))
    }
  }

  test("handler capabilities use the captures of their local binding") {
    val core = compile(
      """effect tick(): Unit
        |
        |def main() =
        |  try { do tick() } with tick { resume(()); println("tick") }
        |""".stripMargin)

    val (handler, receiver) = core.definitions.collectFirst {
      case Toplevel.Def(_, BlockLit(_, _, _, _,
            Reset(BlockLit(_, _, _, _,
              Def(capability, handler @ New(_),
                Invoke(receiver @ BlockVar(id, _, _), _, _, _, _, _))))))
          if capability == id => (handler, receiver)
    }.getOrElse(fail("Expected a handled capability invocation in main"))

    assertEquals(receiver.capt, handler.capt)
  }

  test("prompts and continuations track what is available when they run") {
    val core = compile(
      """interface Choose { def choose { f: () => Int }: Int }
        |
        |def main() = {
        |  val x = try { do choose { 1 } } with Choose {
        |    def choose() = { println("choose"); resume { {f} => f() } }
        |  }
        |  println(x)
        |}
        |""".stripMargin)

    val io: Id = symbols.builtins.IOCapability.capture

    val (prompt, handler, op) = core.definitions.collectFirst {
      case Toplevel.Def(_, BlockLit(_, _, _, _, Val(_,
            Reset(BlockLit(_, _, _, List(prompt), Def(_, handler @ New(Implementation(_, List(op))), _))), _))) => (prompt, handler, op)
    }.getOrElse(fail("Expected a handler in main"))

    // the clause prints
    val below = prompt.tpe match {
      case BlockType.Prompt(_, below) => below
      case other => fail(s"Expected a prompt, but got ${other}")
    }
    assertEquals(below, Set(io))

    // what `resume` is given can use the prompt and `f`, too
    op.body match {
      case Shift(_, BlockParam(_, BlockType.Resume(_, used, _, answerCapt), capt), _) =>
        assertEquals(used, below ++ prompt.capt ++ op.cparams)
        assertEquals(answerCapt, below)
        assertEquals(capt, below)
      case other => fail("Expected a shift")
    }
    assertEquals(handler.capt, below ++ prompt.capt)
  }

  test("resume is only a function if it is used as one") {
    def functions(clause: String) = compile(
      s"""interface Choose { def choose { f: () => Int }: Int }
         |
         |def main() = {
         |  val x = try { do choose { 1 } } with Choose {
         |    def choose() = ${clause}
         |  }
         |  println(x)
         |}
         |""".stripMargin).definitions.map { definition =>
      object resumes extends Tree.Query[Unit, Int] {
        def empty = 0
        def combine = _ + _
        override def block(using Unit) = {
          case BlockLit(_, _, _, List(h), Stmt.Resume(_, _)) => 1
        }
      }
      resumes.query(definition)(using ())
    }.sum

    assertEquals(functions("resume { {f} => f() + f() }"), 0)
    assertEquals(functions("{ val again = box resume; again { {f} => f() } }"), 1)
    assertEquals(functions("{ def again = resume; again { {f} => f() } }"), 1)
  }

  test("boxes have the capture of their type") {
    val core = compile(
      """def main() = {
        |  val f: () => Unit at {io} = if (true) box { () } else box { println("message") }
        |  f()
        |}
        |""".stripMargin)

    val io: Id = symbols.builtins.IOCapability.capture

    object boxes extends Tree.Query[Unit, List[Captures]] {
      def empty = Nil
      def combine = _ ++ _
      override def pure(using Unit) = { case Expr.Box(_, capt) => List(capt) }
    }
    assertEquals(boxes.query(core)(using ()), List(Set(io), Set(io)))
  }

  test("allocations capture their region") {
    val core = compile(
      """def counter() = region r {
        |  var x in r = 1
        |  x = x + 1
        |  x
        |}
        |""".stripMargin)

    core.definitions match {
      case List(Toplevel.Def(_, counter @ BlockLit(_, _, _, _, Region(BlockLit(_, _, _, List(r),
        Let(_, _, _, Alloc(_, _, region, capt, _))))))) =>
        assertEquals(region, r.id)
        assertEquals(capt, r.capt)
        assertEquals(counter.capt, Set.empty)
      case other => fail(s"Expected a region, but got ${other}")
    }
  }
}
