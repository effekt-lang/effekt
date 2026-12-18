package effekt.core

import java.io.File

import effekt.core.optimizer.cleanup

class SpecializeTests extends CoreTests {

  private def checked(transform: ModuleDecl => ModuleDecl)(input: ModuleDecl): ModuleDecl = {
    val result = transform(input)
    result.typecheck()
    result
  }

  registerCoreIRTests(
    new File("examples/core/specialize"),
    CoreIRAnalysis("MARKED", input => marked(names(input)).toList.map(_.name.name).sorted.mkString("\n")),
    CoreIRTransform("SPECIALIZE", checked { input =>
      val named = names(input)
      specialize(named, marked(named))
    }),
    CoreIRTransform("CLEANUP", checked(cleanup))
  )
}
