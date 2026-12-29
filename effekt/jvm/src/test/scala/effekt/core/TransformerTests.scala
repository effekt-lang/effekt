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

  test("a handler captures the effects of its operations") {
    val core = compile(
      """effect tick(): Unit
        |
        |def main() =
        |  try { println("start"); do tick() } with tick { resume(()); println("tick") }
        |""".stripMargin)

    val (prompt, handler) = core.definitions.collectFirst {
      case Toplevel.Def(_, BlockLit(_, _, _, _,
            Reset(BlockLit(_, _, _, List(prompt), Def(_, handler @ New(_), _))))) => (prompt, handler)
    }.getOrElse(fail("Expected a handler in main"))

    // the program under the handler also captures `io`, but that must not hide the `println` in the operation
    val io = symbols.builtins.IOCapability.capture
    assertEquals(handler.capt, prompt.capt + io)
  }
}
