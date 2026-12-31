package effekt
package typer

import effekt.context.{Annotations, Context}
import effekt.symbols.*
import effekt.context.assertions.*
import effekt.source.{CallTarget, Def, ExprTarget, IdTarget, MatchGuard, MatchPattern, Span, Tree}
import effekt.source.Tree.Visit
import effekt.util.messages.{ ErrorMessageReifier, ErrorReporter }

/**
 * Lexical context used to check wellformedness of inferred types
 */
case class WFContext(typesInScope: Set[TypeVar], capturesInScope: Set[Capture])

def binding(types: Set[TypeVar] = Set.empty, captures: Set[Capture] = Set.empty)(prog: WFContext ?=> Unit)(using WF: WFContext, C: Context): Unit =
  prog(using WFContext(WF.typesInScope ++ types, WF.capturesInScope ++ captures))

/**
 * Performs additional wellformedness checks that are easier to do on already
 * inferred and annotated trees.
 *
 * Checks:
 * - exhaustivity of pattern matching
 * - escape of capabilities through types
 * - scope extrusion of type parameters (of existentials and higher-rank types)
 *
 * Note: Resources (like io and global) are not treated as being free (alternatively, we could also prepopulate the WFContext)
 */
object Wellformedness extends Phase[Typechecked, Typechecked], Visit[WFContext] {

  val phaseName = "wellformedness"

  def run(input: Typechecked)(using C: Context) =
    val Typechecked(source, tree, mod) = input
    C.timed(phaseName, source.name) { check(mod, tree) }

    if (Context.hasErrors) { None }
    else { Some(input) }

  def check(mod: Module, tree: source.ModuleDecl)(using Context): Unit =
    given WFContext = WFContext(Set.empty, Set.empty)
    query(tree)

  /**
   * Constructive evidence indicating the result of checking wellformedness
   */
  enum Wellformed {
    case Yes
    case No(captures: Set[Capture], types: Set[TypeVar])
  }

  def wellformed(o: Type)(using ctx: WFContext): Wellformed =
    val captures = freeCapture(o) -- ctx.capturesInScope
    val types = freeTypes(o) -- ctx.typesInScope
    if captures.isEmpty && types.isEmpty then Wellformed.Yes
    else Wellformed.No(captures, types)

  inline def wellformed(o: Type, tree: Tree)(msgCapture: Set[Capture] => String)(msgType: Set[TypeVar] => String)(using ctx: WFContext, E: ErrorReporter): Unit =
    wellformed(o) match {
      case Wellformed.No(captures, types) =>
        if captures.nonEmpty then E.at(tree) { E.abort(msgCapture(captures)) }
        if types.nonEmpty then E.at(tree) { E.abort(msgType(types)) }
      case _ => ()
    }

  inline def wellformed(tpe: Type, tree: Tree,
    inline locationDetail: => String,
    specificTypes: PartialFunction[Set[TypeVar], String] = PartialFunction.empty,
    specificCaptures: PartialFunction[Set[Capture], String] = PartialFunction.empty
  )(using ctx: WFContext, E: ErrorReporter): Unit =
    wellformed(tpe, tree) {
      case captures if specificCaptures.isDefinedAt(captures) => specificCaptures(captures)
      case captures if captures.size == 1 => pp"Capture ${captures.head} escapes through type ${tpe}${locationDetail}."
      case captures                       => pp"Captures ${showCaptures(captures)} escape through type ${tpe}${locationDetail}."
    } {
      case tpes if specificTypes.isDefinedAt(tpes) => specificTypes(tpes)
      case tpes if tpes.size == 1         => pp"Type ${tpes.head} escapes through type ${tpe}${locationDetail}."
      case tpes                           => pp"Types ${showTypes(tpes)} escape through type ${tpe}${locationDetail}."
    }

  def reportCaptures(wf: Wellformed)(msg: Set[Capture] => String)(using E: ErrorReporter): Unit =
    wf match {
      case Wellformed.No(captures, types) if captures.nonEmpty => E.error(msg(captures))
      case _ => ()
    }

  def showTypes(types: Set[TypeVar]): String = types.map(TypePrinter.show).mkString(", ")
  def showCaptures(captures: Set[Capture]): String = pp"${CaptureSet(captures)}"
  def showPosition(n: Int): String = n match {
    case 1 => "first"
    case 2 => "second"
    case 3 => "third"
    case 4 => "forth"
    case 5 => "fifth"
    case 6 => "sixth"
    case n if n % 10 == 3 => n.toString + "rd"
    case n => n.toString + "th"
  }

  /**
   * Values are not computed. They can have types that mention something that is not in scope, yet.
   */
  def isValue(s: source.Stmt)(using Context): Boolean = s match {
    case source.Return(e, _) => isValue(e)
    case source.BlockStmt(s, _) => isValue(s)
    case _ => false
  }
  def isValue(e: source.Term)(using Context): Boolean = e match {
    case _: (source.Literal | source.Var | source.Box | source.BlockLiteral | source.New) => true
    case source.Call(IdTarget(id), _, vargs, _, _) => id.symbol.isInstanceOf[Constructor] && vargs.unspan.forall { arg => isValue(arg.value) }
    case _ => false
  }

  override def stmt(using Context, WFContext) = {
    case stmt @ source.DefStmt(tree @ source.VarDef(id, annot, rhs, doc, span), rest, _) =>
      val capt = tree.symbol.capture

      // Like the value restriction in ML: the variable does not exist yet, when the initial value is computed.
      val varTpe = Context.inferredTypeOf(rhs)
      if (freeCapture(varTpe).contains(capt) && !isValue(rhs)) Context.at(rhs) {
        Context.abort(pretty"The type ${varTpe} of variable ${id} mentions the variable itself, so the initial value has to be a box or a constructor.")
      }

      binding(captures = Set(capt)) {
        query(rhs)
        query(rest)

        wellformed(varTpe, stmt, pp" inferred for mutable variable ${id}")
      }

      val tpe = Context.inferredTypeOf(rest)

      wellformed(tpe, stmt, " inferred as return type",
        specificCaptures = {
          case captures if captures.size == 1 && captures.contains(capt) =>
            pp"Local variable ${id} escapes through the returned value of type ${tpe}."
        })
  }

  override def expr(using Context, WFContext) = {

    /**
     * For handlers we check that the return type does not mention any bound capabilities
     */
    case tree @ source.TryHandle(prog, handlers, _) =>
      val bound = Context.annotation(Annotations.BoundCapabilities, tree).map(_.capture).toSet
      val usedEffects = Context.annotation(Annotations.InferredEffect, tree)
      val tpe = Context.inferredTypeOf(prog)

      val free = freeCapture(tpe)

      // first check prog and handlers (to report the "tightest" error)
      binding(captures = bound) { query(prog) }

      handlers foreach { query }

      // Now check the return type ...
      wellformed(tpe, prog, " inferred as return type of the handled statement",
        specificCaptures = {
          case captures if (captures intersect bound).nonEmpty =>
            pp"The return type ${tpe} of the handled statement is not allowed to refer to any of the bound capabilities, but mentions: ${showCaptures(captures)}."
        })

      // ... and the handled effects
      usedEffects.toList.foreach { tpe =>
        wellformed(tpe, prog, locationDetail = " as part of the inferred effect")
      }

    case tree @ source.Region(id, body, _) =>
      val reg = tree.symbol
      val tpe = Context.inferredTypeOf(body)

      binding(captures = Set(reg.capture)) { query(body) }

      wellformed(tpe, body, " inferred as return type of the region body",
        specificCaptures = {
          case captures if captures contains reg.capture =>
            pp"The return type ${tpe} of the region body is not allowed to refer to region ${reg.capture}."
        })

    case tree @ source.Match(scrutinees, clauses, default, _) => Context.at(tree) {
      // TODO copy annotations from default to synthesized defaultClause (in particular positions)
      val defaultPattern = scrutinees match {
        case List(_) => source.IgnorePattern(Span.missing)
        case scs => source.MultiPattern(List.fill(scs.length){source.IgnorePattern(Span.missing)}, Span.missing)
      }

      val defaultClause = default.toList.map(body => source.MatchClause(defaultPattern, Nil, body, Span.missing))
      ExhaustivityChecker.checkExhaustive(scrutinees, clauses ++ defaultClause)

      scrutinees foreach { query }
      clauses foreach { query }
      default foreach query

      val tpe = Context.inferredTypeOf(tree)
      wellformed(tpe, tree, " inferred as return type of the match")
    }

    case tree @ source.BlockLiteral(tps, vps, bps, body, _) =>
      val boundTypes = tps.map(_.symbol.asTypeParam).toSet[TypeVar]
      val capabilities = Context.annotation(Annotations.BoundCapabilities, tree).map(_.capture).toSet
      val blocks = bps.map(_.id.symbol.asBlockParam.capture).toSet
      binding(types = boundTypes, captures = capabilities ++ blocks) {
        query(body)

        val tpe = Context.inferredTypeOf(body)
        wellformed(tpe, tree, " inferred as return type")
      }

    case tree @ source.Call(target, targs, vargs, bargs, _) =>
      target match {
        case CallTarget.IdTarget(id) => ()
        case ExprTarget(e) => query(e)
      }
      val inferredTypeArgs = Context.typeArguments(tree)
      inferredTypeArgs.zipWithIndex.foreach { case (tpe, index) =>
        wellformed(tpe, tree, pp" inferred as ${showPosition(index + 1)} type argument")
      }
      vargs.foreach(query)
      bargs.foreach(query)

    case tree @ source.MethodCall(receiver, id, targs, vargs, bargs, _) =>
      query(receiver)

      val inferredTypeArgs = Context.typeArguments(tree)
      inferredTypeArgs.zipWithIndex.foreach { case (tpe, index) =>
        wellformed(tpe, tree, pp" inferred as ${showPosition(index + 1)} type argument")
      }
      vargs.foreach(query)
      bargs.foreach(query)

    case tree @ source.Do(id, targs, vargs, bargs, _) =>
      val inferredTypeArgs = Context.typeArguments(tree)
      inferredTypeArgs.zipWithIndex.foreach { case (tpe, index) =>
        wellformed(tpe, tree, pp" inferred as ${showPosition(index + 1)} type argument")
      }
      vargs.foreach(query)
      bargs.foreach(query)

    case tree @ source.If(guards, thn, els, _) =>
      var bound: Set[TypeVar] = Set.empty

      guards.foreach { g =>
        binding(types = bound) { bound = bound ++ queryGuardsExistentials(g) }
      }

      binding(types = bound) {
        query(thn)
        query(els)
      }

      val tpe = Context.inferredTypeOf(tree)
      wellformed(tpe, tree, " inferred for the result of the if statement")

    case tree @ source.While(guards, block, default, _) =>
      var bound: Set[TypeVar] = Set.empty

      guards.foreach { g =>
        binding(types = bound) { bound = bound ++ queryGuardsExistentials(g) }
      }

      binding(types = bound) {
        query(block)
        default.foreach(query)
      }

      val tpe = Context.inferredTypeOf(tree)
      wellformed(tpe, tree, " inferred for the result of the while statement")
  }

  override def query(c: source.MatchClause)(using Context, WFContext): Unit = c match {
    case source.MatchClause(pattern, guards, body, _) =>

      var bound: Set[TypeVar] = existentials(pattern)

      guards.foreach { g =>
        binding(types = bound) { bound = bound ++ queryGuardsExistentials(g) }
      }

      binding(types = bound) {
        query(body)
      }
  }

  override def query(op: source.OpClause)(using Context, WFContext): Unit = op match {
    case tree @ source.OpClause(id, tps, vps, bps, ret, body, resume, _) =>
      val boundTypes = tps.map(_.symbol.asTypeParam).toSet[TypeVar]
      // bound capabilities are ONLY available on New(Implementation(OpClause ... )))
      // but not TryHandle(Implementation(OpClause) since their they are bound by the resumption
      val capabilities = Context.annotationOption(Annotations.BoundCapabilities, tree) match {
        case Some(caps) => caps.map(_.capture).toSet
        case None => Set.empty
      }
      val blocks = bps.map(_.id.symbol.asBlockParam.capture).toSet
      binding(types = boundTypes, captures = capabilities ++ blocks) {
        query(body)

        val tpe = Context.inferredTypeOf(body)
        wellformed(tpe, body, pp" inferred as return type of operation ${id}")
      }
  }

  def queryGuardsExistentials(p: MatchGuard)(using Context, WFContext): Set[TypeVar] = p match {
    case MatchGuard.BooleanGuard(condition, _) =>
      query(condition);
      Set.empty
    case MatchGuard.PatternGuard(scrutinee, pattern, _) =>
      query(scrutinee);
      existentials(pattern)
  }

  def existentials(p: MatchPattern)(using Context): Set[TypeVar] = p match {
    case MatchPattern.TagPattern(id, tparams, patterns, _) =>
      tparams.map(_.symbol.asTypeParam).toSet[TypeVar] ++ patterns.flatMap(existentials)
    case _ => Set.empty
  }

  override def defn(using C: Context, WF: WFContext) = {
    case tree @ source.FunDef(id, tps, vps, bps, cpt, ret, body, doc, span) =>
      val boundTypes = tps.map(_.symbol.asTypeParam).toSet[TypeVar]
      val capabilities = Context.annotation(Annotations.BoundCapabilities, tree).map(_.capture).toSet
      val blocks = bps.map(_.id.symbol.asBlockParam.capture).toSet
      binding(types = boundTypes, captures = capabilities ++ blocks) {

        query(body)

        val tpe = Context.inferredTypeOf(body)
        wellformed(tpe, body, pp" inferred as return type of ${id}")
      }

    case tree @ source.ExternDef(id, tps, vps, bps, capture, ret, bodies, doc, span) =>
      val boundTypes = tps.map(_.symbol.asTypeParam).toSet[TypeVar]
      val boundCapts = bps.map(_.id.symbol.asBlockParam.capture).toSet
      binding(types = boundTypes, captures = boundCapts) { bodies.foreach(query) }

    case tree @ source.RegDef(id, annot, region, init, doc, span) =>
      wellformed(Context.typeOf(id.symbol), tree, pp" inferred as type of region-allocated variable")
      query(init)
  }

  // Can only compute free capture on concrete sets
  def freeCapture(o: Any): Set[Capture] = o match {
    // we do not treat resources as free
    case t: symbols.CaptureParam => Set(t)
    case t: symbols.LexicalRegion => Set(t)

    case f @ FunctionType(tparams, vparams, bparams, ret, eff) =>
      freeCapture(vparams) ++ freeCapture(bparams) ++ freeCapture(ret) ++ freeCapture(eff) -- f.cparams.toSet
    case CaptureSet(cs) => freeCapture(cs)
    case x: CaptUnificationVar => sys error s"Cannot compute free variables for unification variable ${x}"
    case x: UnificationVar => sys error s"Cannot compute free variables for unification variable ${x}"
    case _: Symbol | _: String => Set.empty // don't follow symbols
    case t: Iterable[t] =>
      t.foldLeft(Set.empty[Capture]) { case (r, t) => r ++ freeCapture(t) }
    case p: Product =>
      p.productIterator.foldLeft(Set.empty[Capture]) { case (r, t) => r ++ freeCapture(t) }
    case _ =>
      Set.empty
  }

  def freeTypes(o: Any): Set[TypeVar] = o match {
    case t: symbols.TypeVar => Set(t)
    case FunctionType(tps, vps, bps, ret, effs) =>
      freeTypes(vps) ++ freeTypes(bps) ++ freeTypes(ret) ++ freeTypes(effs) -- tps.toSet
    case e: Effects            => freeTypes(e.toList)
    case _: Symbol | _: String => Set.empty // don't follow symbols
    case t: Iterable[t] =>
      t.foldLeft(Set.empty[TypeVar]) { case (r, t) => r ++ freeTypes(t) }
    case p: Product =>
      p.productIterator.foldLeft(Set.empty[TypeVar]) { case (r, t) => r ++ freeTypes(t) }
    case _ =>
      Set.empty
  }

  def Context(implicit ctx: Context): Context = ctx
}
