package effekt
package core
package optimizer

import effekt.PhaseResult.CoreTransformed
import effekt.context.Context
import effekt.util.debug

import kiama.util.Source

object Optimizer extends Phase[CoreTransformed, CoreTransformed] {

  val phaseName: String = "core-optimizer"

  def run(input: CoreTransformed)(using Context): Option[CoreTransformed] =
    input match {
      case CoreTransformed(source, tree, mod, core) =>
        val term = Context.ensureMainExists(mod)
        val optimized = Context.timed("optimize", source.name) { optimize(source, term, core) }
        debug { optimized.typecheck() }
        Some(CoreTransformed(source, tree, mod, optimized))
    }

  def optimize(source: Source, mainSymbol: symbols.Symbol, core: ModuleDecl)(using Context): ModuleDecl =

    var tree = core

    // (1) first thing we do is simply remove unused definitions (this speeds up all following analysis and rewrites)
    tree = Context.timed("deadcode-elimination", source.name) {
      Deadcode.remove(mainSymbol, tree)
    }

    if !Context.config.optimize() then return tree;

    // (2) lift static arguments
    tree = Context.timed("static-argument-transformation", source.name) {
      StaticArguments.transform(mainSymbol, tree)
    }

    // (3) contify before normalization copies the continuation that a definition returns to
    tree = Context.timed("contification", source.name) {
      contification(tree)
    }

    val onceLimit = Context.config.maxOnceInlineSize().toInt
    val policy = Default(
      threshold = Context.config.maxInlineSize().toInt,
      onceLimit = Option.when(onceLimit >= 0)(onceLimit), // negative means no limit
      carryingLimit = Context.config.maxCarryingInlineSize().toInt)

    def normalize(m: ModuleDecl) = {
      val anfed = BindSubexpressions.transform(m)
      val normalized = Normalizer.normalize(Set(mainSymbol), anfed, policy)
      val live = Deadcode.remove(mainSymbol, normalized)
      val parameterized = ReferencesToParameters.transform(live)
      val contified = contification(parameterized)
      val tailRemoved = StaticResumptions(contified)
      tailRemoved
    }

    // (4) normalize a few times (since tail resumptions might only surface after normalization and leave dead Resets)
    tree = Context.timed("normalize-1", source.name) { normalize(tree) }
    tree = Context.timed("normalize-2", source.name) { normalize(tree) }
    tree = Context.timed("normalize-3", source.name) { normalize(tree) }

    // `StaticResumptions` runs after `Deadcode` and frees stuff, so let's run `Deadcode` one more time
    tree = Context.timed("deadcode-elimination-final", source.name) {
      Deadcode.remove(mainSymbol, tree)
    }

    tree = Context.timed("references-to-parameters-final", source.name) {
      contification(ReferencesToParameters.transform(tree))
    }

    tree
}
