package effekt
package core

import effekt.context.Context
import effekt.PhaseResult.CoreTransformed
import effekt.core.optimizer.cleanup
import effekt.core.substitutions.{ Substitution, substitute }
import effekt.util.DB

import scala.collection.mutable

/**
 * Specializes every definition taking blocks to the blocks passed to it, like [[Mono]] does for types, in rounds:
 * [[names]] gives every block argument a name, [[marked]] finds the block parameters we do not substitute,
 * [[specialize]] makes one variant per definition called and definitions passed, and [[cleanup]] removes the local
 * definitions that are no longer used and inlines those called once.
 *
 * A round specializes the calls to definitions and turns the calls to the blocks it substitutes into calls to
 * definitions, which the next round specializes: the first round takes away the blocks passed to second-order
 * definitions and makes third-order definitions second-order.
 */
def specialization(m: ModuleDecl): ModuleDecl =
  (1 to 2).foldLeft(m) { (module, round) =>
    val named = names(module)
    cleanup(specialize(named, marked(named)))
  }

object Specialize extends Phase[CoreTransformed, CoreTransformed] {
  val phaseName: String = "specialize"

  def run(input: CoreTransformed)(using Context): Option[CoreTransformed] = input match {
    case input @ CoreTransformed(_, _, _, core) =>
      if Context.config.optimize() then Some(input.copy(core = specialization(core))) else Some(input)
  }
}


// Names
// -----

/**
 *   [[ f(…){ b } ]]  =  def g = [[ b ]]; f(…){ g }    for every block argument `b` that is not a variable
 *   [[ b.m(…){ c } ]]  =  def g = [[ b ]]; def h = [[ c ]]; g.m(…){ h }    likewise, and so for calls
 */
def names(m: ModuleDecl): ModuleDecl = {
  object naming extends Tree.Rewrite {
    def named(block: Block): (Option[(Id, Block)], Block) = block match {
      case variable: Block.BlockVar => (None, variable)
      case other =>
        val id = Id("b")
        (Some(id -> rewrite(other)), Block.BlockVar(id, other.tpe, other.capt))
    }
    def bind(definitions: List[Option[(Id, Block)]], body: Stmt): Stmt =
      definitions.flatten.foldRight(body) { case ((id, block), rest) => Stmt.Def(id, block, rest) }

    override def rewrite(s: Stmt): Stmt = s match {
      case Stmt.App(callee, targs, vargs, bargs) =>
        val (definition, variable) = named(callee)
        val arguments = bargs.map(named)
        bind(definition :: arguments.map(_._1), Stmt.App(variable, targs, vargs.map(rewrite), arguments.map(_._2)))
      case Stmt.Invoke(callee, method, methodTpe, targs, vargs, bargs) =>
        val (definition, variable) = named(callee)
        val arguments = bargs.map(named)
        bind(definition :: arguments.map(_._1), Stmt.Invoke(variable, method, methodTpe, targs, vargs.map(rewrite), arguments.map(_._2)))
      case other => super.rewrite(other)
    }
  }
  naming.rewrite(m)
}


/** The function called: a definition, or the operation of the object it defines. */
def implementation(block: Block, method: Option[Id]): Option[BlockLit] = (block, method) match {
  case (literal: BlockLit, None) => Some(literal)
  case (Block.New(Implementation(_, operations)), Some(name)) => operations.collectFirst {
    case Operation(operation, tparams, cparams, vparams, bparams, body) if operation == name =>
      BlockLit(tparams, cparams, vparams, bparams, body)
  }
  case _ => None
}

/** A call: the block called, the operation if it is an object, and the blocks passed. */
case class Call(callee: Id, method: Option[Id], arguments: List[Id])

// Marking
// -------

/**
 * The block parameters we do not substitute. For every call to a known definition, a parameter of the enclosing
 * definitions that is passed on gives a plain edge to the parameter it is passed for, and a definition that is passed
 * gives a wrapping edge from every parameter it mentions. A parameter on a cycle with a wrapping edge is marked: a
 * variant for it would contain a call that asks for a larger one. A parameter that is passed on for a marked one is
 * marked too, so that no variant has to make a block again in order to pass it.
 */
def marked(m: ModuleDecl): Set[Id] = {
  val toplevel = m.definitions.map(_.id).toSet
  val defined = mutable.Map.empty[Id, Block]
  val parameters = mutable.Set.empty[Id]
  val calls = mutable.ListBuffer.empty[Call]

  object collecting extends Tree.Query[Unit, Unit] {
    def empty = ()
    def combine = (_, _) => ()
    override def block(using Unit) = {
      case BlockLit(tparams, cparams, vparams, bparams, body) =>
        parameters ++= bparams.map(_.id)
        query(body)
      case Block.New(Implementation(interface, operations)) =>
        operations.foreach { operation =>
          parameters ++= operation.bparams.map(_.id)
          query(operation.body)
        }
    }
    override def stmt(using Unit) = {
      case Stmt.Def(id, block, rest) =>
        defined(id) = block
        query(block)
        query(rest)
      case Stmt.App(Block.BlockVar(callee, _, _), targs, vargs, bargs) =>
        calls += Call(callee, None, bargs.collect { case Block.BlockVar(argument, _, _) => argument })
        all(vargs, query)
        all(bargs, query)
      case Stmt.Invoke(Block.BlockVar(receiver, _, _), method, methodTpe, targs, vargs, bargs) =>
        calls += Call(receiver, Some(method), bargs.collect { case Block.BlockVar(argument, _, _) => argument })
        all(vargs, query)
        all(bargs, query)
    }
  }
  m.definitions.foreach {
    case Toplevel.Def(id, block) =>
      defined(id) = block
      collecting.query(block)(using ())
    case Toplevel.Val(id, binding) => collecting.query(binding)(using ())
  }

  def target(x: Id): Id = defined.get(x) match {
    case Some(Block.BlockVar(aliased, _, _)) => target(aliased)
    case other => x
  }

  def mentioned(definition: Id, visited: mutable.Set[Id]): Set[Id] =
    if toplevel.contains(definition) || !visited.add(definition) then Set.empty
    else defined(definition).free.blocks.keySet.toSet.map(target).flatMap { reference =>
      if parameters.contains(reference) then Set(reference)
      else if defined.contains(reference) then mentioned(reference, visited)
      else Set.empty[Id]
    }

  val plain = mutable.Set.empty[(Id, Id)]
  val wrapping = mutable.Set.empty[(Id, Id)]
  calls.foreach { case Call(callee, method, arguments) =>
    defined.get(target(callee)).flatMap { definition => implementation(definition, method) }.foreach { literal =>
      if literal.bparams.size == arguments.size then (literal.bparams zip arguments).foreach { case (param, argument) =>
        val passed = target(argument)
        if parameters.contains(passed) then plain += (passed -> param.id)
        else if defined.contains(passed) then mentioned(passed, mutable.Set.empty).foreach { captured => wrapping += (captured -> param.id) }
      }
    }
  }

  def reachable(from: Set[Id], edges: Map[Id, Set[Id]]): Set[Id] = {
    val visited = mutable.Set.empty[Id]
    def visit(slot: Id): Unit = if visited.add(slot) then edges.getOrElse(slot, Set.empty).foreach(visit)
    from.foreach(visit)
    visited.toSet
  }
  val forwards: Map[Id, Set[Id]] = (plain ++ wrapping).toSet.groupMap(_._1)(_._2)
  val backwards: Map[Id, Set[Id]] = (plain ++ wrapping).toSet.groupMap(_._2)(_._1)
  val passedOn: Map[Id, Set[Id]] = plain.toSet.groupMap(_._2)(_._1)

  val growing: Set[Id] = wrapping.toSet.flatMap { case (source, sink) =>
    reachable(Set(sink), forwards) intersect reachable(Set(source), backwards)
  }
  reachable(growing, passedOn)
}


// Specialize
// ----------

/**
 * What we know about a block: the definition it stems from, the values that definition has free and, for each block it
 * has free, again what we know. Or nothing but the block itself.
 */
enum Closure {
  case Known(definition: Id, values: List[Expr.ValueVar], blocks: List[Closure])
  case Unknown(block: Block.BlockVar)
}

def definitionsIn(closure: Closure): List[Id] = closure match {
  case Closure.Known(definition, values, blocks) => definition :: blocks.flatMap(definitionsIn)
  case Closure.Unknown(block) => Nil
}

def valuesIn(closure: Closure): List[Expr.ValueVar] = closure match {
  case Closure.Known(definition, values, blocks) => values ++ blocks.flatMap(valuesIn)
  case Closure.Unknown(block) => Nil
}

def blocksIn(closure: Closure): List[Block.BlockVar] = closure match {
  case Closure.Known(definition, values, blocks) => blocks.flatMap(blocksIn)
  case Closure.Unknown(block) => List(block)
}

/** A definition under a substitution of the blocks it has free by definitions, again under such a substitution. */
enum Shape {
  case Known(definition: Id, blocks: List[Shape])
  case Unknown
}

def shape(closure: Closure): Shape = closure match {
  case Closure.Known(definition, values, blocks) => Shape.Known(definition, blocks.map(shape))
  case Closure.Unknown(block) => Shape.Unknown
}

/** Which variant: the operation called if the callee is an object, the callee and the blocks passed. */
case class Key(method: Option[Id], callee: Shape, arguments: List[Shape])

/**
 * Replaces every call to a known definition that passes a known definition by a call to a variant at the top level:
 *
 *   [[ f(e){a} ]]  =  f[g ↦ a](e, x)        where `a` is a definition with `x` free
 *
 *   def f[g ↦ a](z, x)  =  [g ↦ a] t        for `def f(z){g} = t`
 *
 * The variables free in the definitions of a variant become its parameters under their own names, and each call
 * passes the variable of that name. Under the substitution a call to `g` is a call to `a`, which takes what it has
 * free. A call to `g` that passes blocks is not specialized further, and a block that is substituted is passed on as
 * a block that calls its definition. A marked parameter is not substituted, and neither are the blocks of a call
 * where one variable would stand for two.
 */
def specialize(m: ModuleDecl, marked: Set[Id]): ModuleDecl = {
  val toplevel: Set[Id] = m.definitions.map(_.id).toSet ++ m.externs.collect { case extern: Extern.Def => extern.id }

  val definitions = mutable.Map.empty[Id, Block]
  val enclosing = mutable.Map.empty[Id, Set[Id]]
  object collecting extends Tree.Query[Set[Id], Unit] {
    def empty = ()
    def combine = (_, _) => ()
    override def stmt(using around: Set[Id]) = {
      case Stmt.Def(id, block, rest) =>
        definitions(id) = block
        enclosing(id) = around
        query(block)(using around + id)
        query(rest)
    }
  }
  m.definitions.foreach {
    case Toplevel.Def(id, block) =>
      definitions(id) = block
      enclosing(id) = Set.empty
      collecting.query(block)(using Set(id))
    case Toplevel.Val(id, binding) => collecting.query(binding)(using Set.empty)
  }

  def freeValues(definition: Id): List[Expr.ValueVar] =
    definitions(definition).free.values.iterator.toList.sortBy { case (id, _) => id.id }.collect {
      case (id, tpe) if !toplevel.contains(id) => Expr.ValueVar(id, tpe)
    }
  def freeBlocks(definition: Id): List[Block.BlockVar] =
    definitions(definition).free.blocks.iterator.toList.sortBy { case (id, _) => id.id }.collect {
      case (id, (tpe, capt)) if id != definition && !toplevel.contains(id) => Block.BlockVar(id, tpe, capt)
    }

  /** The same block where every free variable goes by the name it has in its definition. */
  def original(closure: Closure.Known): Closure.Known = closure match {
    case Closure.Known(definition, values, blocks) =>
      Closure.Known(definition, freeValues(definition), (freeBlocks(definition) zip blocks).map {
        case (free, known: Closure.Known) => original(known)
        case (free, unknown: Closure.Unknown) => Closure.Unknown(free)
      })
  }

  val variants = mutable.Map.empty[Key, Block.BlockVar]
  val finished = mutable.ListBuffer.empty[Toplevel.Def]

  def variant(key: Key, callee: Closure.Known, arguments: List[Closure]): Block.BlockVar = variants.getOrElse(key, {
    val literal = implementation(definitions(callee.definition), key.method).get
    val originals: List[Closure.Known] = (callee :: arguments.collect { case known: Closure.Known => known }).map(original)
    val outside: Set[Id] = definitions(callee.definition).free.values.keySet.toSet ++ definitions(callee.definition).free.blocks.keySet.toSet
    val fresh: Map[Id, Id] = originals.flatMap(definitionsIn).filter { member => enclosing(member).contains(callee.definition) }.flatMap { member =>
      (freeValues(member).map(_.id) ++ freeBlocks(member).map(_.id)).filterNot(outside.contains)
    }.distinct.map { id => id -> Id(id) }.toMap
    def renamed(closure: Closure): Closure = closure match {
      case Closure.Known(definition, values, blocks) =>
        Closure.Known(definition, values.map { value => Expr.ValueVar(fresh.getOrElse(value.id, value.id), value.annotatedType) }, blocks.map(renamed))
      case Closure.Unknown(Block.BlockVar(id, tpe, capt)) if fresh.contains(id) => Closure.Unknown(Block.BlockVar(fresh(id), tpe, Set(fresh(id))))
      case unknown: Closure.Unknown => unknown
    }
    val substituted: List[Closure.Known] = originals.map { known =>
      Closure.Known(known.definition, known.values.map { value => Expr.ValueVar(fresh.getOrElse(value.id, value.id), value.annotatedType) }, known.blocks.map(renamed))
    }
    val vparams = substituted.flatMap(valuesIn).distinctBy(_.id).map { value => ValueParam(value.id, value.annotatedType) }
    val kept = (literal.bparams zip arguments).collect { case (param, unknown: Closure.Unknown) => param }
    val bparams = kept ++ substituted.flatMap(blocksIn).distinctBy(_.id).map { block => BlockParam(block.id, block.annotatedTpe, Set(block.id)) }
    val captures = substituted.flatMap(definitionsIn).flatMap { known =>
      definitions(known).capt -- freeBlocks(known).flatMap(_.annotatedCapt)
    }.toSet
    val tpe = BlockType.Function(literal.tparams, bparams.map(_.id), literal.vparams.map(_.tpe) ++ vparams.map(_.tpe), bparams.map(_.tpe), literal.body.tpe)
    val name = callee.definition.name.name :: key.method.map(_.name.name).toList ++ arguments.collect { case Closure.Known(argument, _, _) => argument.name.name }
    val variable: Block.BlockVar = Block.BlockVar(Id(name.mkString("_")), tpe, captures)
    variants(key) = variable
    val remaining = substituted.tail.iterator
    val passedIn: List[(Id, Closure.Known)] = (literal.bparams.map(_.id) zip arguments).flatMap {
      case (param, known: Closure.Known) => Some(param -> remaining.next())
      case (param, unknown: Closure.Unknown) => None
    }
    val known: List[(Id, Closure.Known)] =
      (callee.definition -> substituted.head) ::
        (freeBlocks(callee.definition).map(_.id) zip substituted.head.blocks).collect { case (free, known: Closure.Known) => free -> known } ++ passedIn
    val specializing = Specializing(bparams.map(_.id).toSet, known.toMap)
    finished += Toplevel.Def(variable.id, BlockLit(literal.tparams, bparams.map(_.id), literal.vparams ++ vparams, bparams, specializing.rewrite(literal.body)))
    variable
  })

  /** Whether every variable keeps one meaning when the definitions are put into a variant of the callee. */
  def unambiguous(callee: Closure.Known, arguments: List[Closure]): Boolean = {
    val substituted = callee :: arguments.collect { case known: Closure.Known => known }
    val members = substituted.flatMap(definitionsIn).toSet
    val values = (substituted.map(original).flatMap(valuesIn).map(_.id) zip substituted.flatMap(valuesIn).map(_.id)).distinct
    val blocks = (substituted.map(original).flatMap(blocksIn).map(_.id) zip substituted.flatMap(blocksIn).map(_.id)).distinct
    values.map(_._1).distinct.size == values.size && blocks.map(_._1).distinct.size == blocks.size
  }

  /**
   * Rewrites the body of a definition for a variant: `parameters` are the blocks the variant takes, and `substitution`
   * says which definition each substituted block is.
   */
  class Specializing(parameters: Set[Id], substitution: Map[Id, Closure.Known]) extends Tree.Rewrite {
    val renamed: Map[Id, Id] = substitution.collect {
      case (id, Closure.Known(global, _, _)) if toplevel.contains(global) => id -> global
    }
    val passed: Map[Id, Closure.Known] = substitution.collect {
      case (id, known @ Closure.Known(definition, _, _)) if !toplevel.contains(definition) => id -> known
    }
    val local = mutable.Map.empty[Id, Closure]

    override def rewrite(x: Id): Id = renamed.getOrElse(x, x)

    override def rewrite(b: Block.BlockVar): Block.BlockVar = b match {
      case Block.BlockVar(id, tpe, capt) if renamed.contains(id) =>
        val target = renamed(id)
        Block.BlockVar(target, tpe, definitions(target).capt)
      case Block.BlockVar(id, tpe, capt) if parameters.contains(id) => Block.BlockVar(id, tpe, Set(id))
      case other => super.rewrite(other)
    }

    def resolve(variable: Block.BlockVar): Closure =
      passed.get(variable.id).orElse(local.get(variable.id)).getOrElse {
        val global = rewrite(variable)
        if definitions.contains(global.id) && toplevel.contains(global.id) then Closure.Known(global.id, Nil, Nil)
        else Closure.Unknown(global)
      }

    def call(callee: Closure.Known, method: Option[Id], targs: List[ValueType], vargs: List[Expr], arguments: List[Closure]): Stmt = {
      val substituted = callee :: arguments.collect { case known: Closure.Known => known }
      val values = (substituted.map(original).flatMap(valuesIn) zip substituted.flatMap(valuesIn)).distinctBy(_._1.id).map(_._2)
      val blocks = (substituted.map(original).flatMap(blocksIn) zip substituted.flatMap(blocksIn)).distinctBy(_._1.id).map(_._2)
      val kept = arguments.collect { case Closure.Unknown(block) => block }
      Stmt.App(variant(Key(method, shape(callee), arguments.map(shape)), callee, arguments), targs, vargs ++ values, kept ++ blocks)
    }

    def unknown(variable: Block.BlockVar): (Option[(Id, Block)], Closure) = passed.get(variable.id) match {
      case Some(closure) =>
        val block = forwarding(closure)
        val id = Id(variable.id)
        (Some(id -> block), Closure.Unknown(Block.BlockVar(id, block.tpe, block.capt)))
      case None => (None, Closure.Unknown(rewrite(variable)))
    }

    def specialized(called: Block.BlockVar, method: Option[Id], targs: List[ValueType], vargs: List[Expr], bargs: List[Block]): Option[Stmt] = {
      val variables = bargs.collect { case variable: Block.BlockVar => variable }
      Some(resolve(called)).flatMap {
        case callee @ Closure.Known(definition, _, _) if variables.size == bargs.size =>
          implementation(definitions(definition), method).filter(_.bparams.size == bargs.size).flatMap { literal =>
            val attempted: List[(Option[(Id, Block)], Closure)] = (literal.bparams zip variables).map { case (param, variable) =>
              if passed.contains(called.id) || marked.contains(param.id) then unknown(variable) else (None, resolve(variable))
            }
            val known = attempted.exists { case (_, closure: Closure.Known) => true; case _ => false }
            val arguments =
              if known && !unambiguous(callee, attempted.map(_._2)) then variables.map(unknown)
              else attempted
            Option.when(passed.contains(called.id) || arguments.exists { case (_, closure: Closure.Known) => true; case _ => false }) {
              arguments.flatMap(_._1).foldRight(call(callee, method, targs.map(rewrite), vargs.map(rewrite), arguments.map(_._2))) {
                case ((id, block), rest) => Stmt.Def(id, block, rest)
              }
            }
          }
        case other => None
      }
    }

    def forwarding(closure: Closure.Known): Block = {
      def forward(literal: BlockLit, method: Option[Id]): BlockLit = {
        val vparams = literal.vparams.map { param => ValueParam(Id(param.id), param.tpe) }
        val bparams = literal.bparams.map { param =>
          val id = Id(param.id)
          BlockParam(id, param.tpe, Set(id))
        }
        BlockLit(literal.tparams, bparams.map(_.id), vparams, bparams, call(closure, method, literal.tparams.map(ValueType.Var.apply),
          vparams.map { param => Expr.ValueVar(param.id, param.tpe) },
          bparams.map { param => Closure.Unknown(Block.BlockVar(param.id, param.tpe, param.capt)) }))
      }
      definitions(closure.definition) match {
        case literal: BlockLit => forward(literal, None)
        case Block.New(Implementation(interface, operations)) =>
          Block.New(Implementation(interface, operations.map { case Operation(name, tparams, cparams, vparams, bparams, body) =>
            val BlockLit(tparams2, cparams2, vparams2, bparams2, body2) = forward(BlockLit(tparams, cparams, vparams, bparams, body), Some(name))
            Operation(name, tparams2, cparams2, vparams2, bparams2, body2)
          }))
        case other => other
      }
    }

    override def rewrite(b: Block): Block = b match {
      case Block.BlockVar(id, _, _) if passed.contains(id) => forwarding(passed(id))
      case other => super.rewrite(other)
    }

    override def rewrite(s: Stmt): Stmt = s match {
      case Stmt.Def(id, block, rest) =>
        block match {
          case variable: Block.BlockVar => local(id) = resolve(variable)
          case _: (BlockLit | Block.New) =>
            local(id) = Closure.Known(id, freeValues(id), freeBlocks(id).map(resolve))
          case _ => ()
        }
        Stmt.Def(id, rewrite(block), rewrite(rest))
      case Stmt.App(callee: Block.BlockVar, targs, vargs, bargs) =>
        specialized(callee, None, targs, vargs, bargs).getOrElse(super.rewrite(s))
      case Stmt.Invoke(receiver: Block.BlockVar, method, _, targs, vargs, bargs) =>
        specialized(receiver, Some(method), targs, vargs, bargs).getOrElse(super.rewrite(s))
      case other => super.rewrite(other)
    }
  }

  val rewritten = m.definitions.map {
    case Toplevel.Def(id, block) => Toplevel.Def(id, Specializing(Set.empty, Map.empty).rewrite(block))
    case Toplevel.Val(id, binding) => Toplevel.Val(id, Specializing(Set.empty, Map.empty).rewrite(binding))
  }
  Renamer()(m.copy(definitions = rewritten ++ finished))
}
