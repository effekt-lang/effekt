package effekt
package source

import effekt.symbols.{builtins, cparams, BlockSymbol, BlockType, Name, ValueSymbol, ValueType}

import scala.util.DynamicVariable
import effekt.util.messages.{ErrorMessageReifier, Failure, Piece, StructuredMessage}
import effekt.context.Context
import effekt.context.Annotations
import effekt.context.Try

object GenerateImplicitArgs {

  // Stencils
  // ========

  sealed trait ImplicitStencil {
    def name: String
    def kind: String
    def explanation: List[StructuredMessage] = Nil
  }
  case class ImplicitBlockLiteral(name: String, callTarget: symbols.TermSymbol) extends ImplicitStencil {
    def kind = "block argument"
  }
  case class BoxedStencil(name: String, block: ImplicitStencil) extends ImplicitStencil {
    def kind = "value argument"
    override def explanation: List[StructuredMessage] =
      val boxing = "An implicit argument of a boxed type will be instantiated by boxing the block that an implicit block argument of the same name would be instantiated to"
      if (block.explanation.isEmpty) List(pretty"${boxing}.") else pretty"${boxing}:" :: block.explanation
  }
  case class ImplicitVar(kind: String, name: String, content: Option[symbols.Symbol]) extends ImplicitStencil
  case class SourcePosition(constructor: symbols.CallTarget) extends ImplicitStencil {
    def name = "sourcePosition"
    def kind = "value argument"
    override def explanation =
      List(pretty"Implicit sourcePosition will call ${Piece.Code("SourcePosition(file, start_line, start_col, end_line, end_col)")} with the respective values for the source position of the call.")
  }
  case class CallId() extends ImplicitStencil {
    def name = "callId"
    def kind = "value argument"
    override def explanation = List(pretty"Implicit callId will generate a unique Int for each call to this function in the source code.")
  }
  case class Error(underlying: ImplicitStencil,
                   index: Int, failure: Failure) extends ImplicitStencil {
    export underlying.{name, kind}
    override def explanation: List[StructuredMessage] = underlying.explanation
  }


  // Termination measure / type size
  // ===============================

  def typeSize(tpe: symbols.Type): Int = tpe match {
    case tpe: symbols.BlockType => typeSize(tpe)
    case tpe: symbols.ValueType => typeSize(tpe)
  }
  def typeSize(tpe: symbols.BlockType): Int = tpe match {
    case f @ BlockType.FunctionType(tparams, vparams, bparams, result, effects) =>
      tparams.length + f.cparams.length + vparams.map(typeSize).sum + bparams.map(b => typeSize(b.tpe)).sum + typeSize(result)
    case BlockType.InterfaceType(typeConstructor, args) =>
      1 + args.map(typeSize).sum
  }
  def typeSize(tpe: symbols.ValueType): Int = tpe match {
    case ValueType.BoxedType(tpe, capture) => 1 + typeSize(tpe)
    case ValueType.ValueTypeRef(tvar) => 5
    case ValueType.ValueTypeApp(constructor, args) => 1 + args.map(typeSize).sum
  }
  def typeSize(effs: Effects)(using Context): Int =
    effs.effs.map{ r => 1 + r.args.unspan.map { t =>
      Context.resolvedType(t) match {
        case v: ValueType => 1 + typeSize(v)
        case b: BlockType => 1 + typeSize(b)
      }
    }.sum }.sum

  private val recursionStack: DynamicVariable[Map[String, (Int, Int)]] = DynamicVariable(Map.empty)
  /** Depth bound of the implicit search we are in, if any */
  private val currentMaxRecurse: DynamicVariable[Option[Int]] = DynamicVariable(None)

  val maxRecurse = 10
  /**
   * Wrapper for recursive type-checking of generated implicits.
   * Should fail for infinite recursion.
   */
  def recursionGuard[R](stencil: ImplicitStencil, kind: String, index: Int, inst: source.Tree, tpe: symbols.Type)(body: => R)(using Context): R = {
    val instTpe = tpe match {
      case tpe: symbols.BlockType => Context.unification(tpe)
      case tpe: symbols.ValueType => Context.unification(tpe)
    }
    val tpeSize = typeSize(instTpe)
    val newValue = inst match {
      case source.BlockLiteral(_, _, _, source.Return(source.Call(source.IdTarget(id), _, _, _, _), _), _) =>
        val (depth, lastSize) = recursionStack.value.getOrElse((id.name), (0, tpeSize))
        currentMaxRecurse.value.foreach { max =>
          if (tpeSize >= lastSize && depth > max) {
            Context.abort(util.messages.ImplicitMaxRecursion(s"Aborted recursive generation of implicit parameter ${id.name} after ${max} levels with non-decreasing types at the same name."))
          }
        }
        recursionStack.value.updated((id.name), (if tpeSize >= lastSize then depth + 1 else depth, tpeSize))
      case _ => recursionStack.value
    }
    def check(): R = recursionStack.withValue(newValue) {
      Try {
        body
      } match {
        case Left(failure) =>
          // Note: Recursion
          Context.at(inst) {
            Context.abort(util.messages.ImplicitInstantiation(
              Error(stencil, index, failure), tpe))
          }
        case Right(r) => r
      }
    }

    currentMaxRecurse.value match {
      case Some(_) => check()
      case None =>
        typer.Typer.iterativeDeepening(1, maxRecurse) { d => 
          currentMaxRecurse.withValue(Some(d)) { check() } 
        } {
          _.reason.undecidedBy.exists { case _: util.messages.ImplicitMaxRecursion => true; case _ => false }
        }
    }
  }

  // Initial generation
  // ==================

  def resolveImplicitValue(vparam: symbols.ValueParam, index: Int, scope: Option[symbols.scopes.Scope], span: source.Span = source.Span.missing)(using Context): Option[ImplicitStencil] = {
    if (vparam.isImplicit && scope.isDefined) {
      Some(generateImplicitValueArg(vparam, index, symbols.scopes.Scoping(Nil, scope.get), span))
    } else None
  }
  def resolveImplicitBlock(bparam: symbols.BlockParam, index: Int, scope: Option[symbols.scopes.Scope], span: source.Span = source.Span.missing)(using Context): Option[ImplicitStencil] = {
    if (bparam.isImplicit && scope.isDefined) {
      Some(generateImplicitBlockArg(bparam, index, symbols.scopes.Scoping(Nil, scope.get), span))
    } else None
  }

  /**
   * Generate source for the given implicit value parameter, matching on the name.
   *
   * Will usually return a source.Var with the same name, but can act differently for special cases.
   * Special cases so far:
   * - sourcePosition inserts a call to SourcePosition with the components of the current source position
   */
  def generateImplicitValueArg(p: symbols.ValueParam, index: Int, scope: symbols.scopes.Scoping, span: source.Span = source.Span.missing)(using Context): ImplicitStencil = {
    (p.name.name, p.tpe) match {
      case ("sourcePosition", _) =>
        // This generates a dummy source to be name-resolved (the actual arguments will be generated later)
        Try {
          val candidates = scope.lookupOverloaded(IdRef(Nil, "SourcePosition", span.synthesized), term => !term.isInstanceOf[Operation])
            .map { scope => scope.collect { case b: symbols.BlockSymbol => b } }
          SourcePosition(symbols.CallTarget(candidates, Some(scope.scope)))
        } match {
          case Left(failure) => Error(SourcePosition(symbols.CallTarget(Nil, Some(scope.scope))), index, failure)
          case Right(r) => r
        }
      case ("callId", _) => CallId()
      case (name, Some(symbols.BoxedType(t, capt))) =>
        // try filling boxed types by instantiating a block argument and boxing it
        generateImplicitBlockArg(symbols.BlockParam(p.name, Some(t), symbols.Capture.CaptureParam(p.name), true, NoSource), index, scope, span) match {
          case Error(u, i, failure) => Error(BoxedStencil(name, u), i, failure)
          case b => BoxedStencil(name, b)
        }
      case _ =>
        Try {
          val sym = scope.lookupFirstTerm(IdRef(Nil, p.name.name, span.synthesized))
          ImplicitVar("value argument", p.name.name, Some(sym))
        } match {
          case Left(failure) => Error(ImplicitVar("value argument", p.name.name, None), index, failure)
          case Right(r) => r
        }
    }
  }

  /**
   * Generate source for the given implicit block parameter, matching on the name.
   *
   * Will usually return an eta-expanded (based on annotated type) call to a function with the same name.
   */
  def generateImplicitBlockArg(p: symbols.BlockParam, index: Int, scope: symbols.scopes.Scoping, span: source.Span = source.Span.missing)(using Context): ImplicitStencil =
    p.tpe.get match {
      case BlockType.FunctionType(tparams, vparams, bparams, result, effects) =>
        val gtparams = tparams.map { p => IdDef(p.name.name, span.synthesized) }
        val gvparams: List[ValueParam] =
          vparams.zipWithIndex.map { (p, i) =>
            ValueParam(IdDef(s"arg${i}", span.synthesized), Some(source.ValueTypeTree(p, span.synthesized)), isImplicit = false, isBorrowed = false, span.synthesized)
          }
        val gbparams: List[BlockParam] =
          bparams.zipWithIndex.map { (p, i) =>
            BlockParam(IdDef(s"block_arg${i}", span.synthesized), Some(source.BlockTypeTree(p.tpe, span.synthesized)), false, span.synthesized)
          }
        Try {
          val id = IdRef(Nil, p.name.name, span.synthesized)
          // like for `f(...)`: a value in the innermost scope shadows the blocks
          val sym = Context.resolveFunctionCalltarget(id, scope.lookupOverloaded(id, term => !term.isInstanceOf[Operation])) match {
            case Left(value) => value
            case Right(blocks) => symbols.CallTarget(blocks, Some(scope.scope))
          }
          ImplicitBlockLiteral(p.name.name, sym)
        } match {
          case Left(failure) => Error(ImplicitBlockLiteral(p.name.name, symbols.CallTarget(Nil, Some(scope.scope))), index, failure)
          case Right(r) => r
        }
      case BlockType.InterfaceType(typeConstructor, args) =>
        Try {
          val sym = scope.lookupFirstTerm(IdRef(Nil, p.name.name, span.synthesized))
          ImplicitVar("block argument", p.name.name, Some(sym))
        } match {
          case Left(failure) => Error(ImplicitVar("block argument", p.name.name, None), index, failure)
          case Right(r) => r
        }
    }

  // Instantiation (during typer)
  // ============================

  /**
   * Counter for integer ids for calls in the source code, to be passed as callId.
   */
  private var nextCallId: Long = 0

  private def generateResolvedId(sym: symbols.Symbol, span: source.Span = source.Span.missing)(using Context): (source.IdDef, source.IdRef) = {
    val d = source.IdDef(sym.name.name, span.synthesized)
    val u = source.IdRef(Nil, sym.name.name, span.synthesized)
    Context.annotate(Annotations.Symbol, d, sym)
    Context.annotate(Annotations.Symbol, u, sym)
    (d, u)
  }

  /**
   * Called from [[Typer]] to get a fresh instance of the given implicit block argument.
   *
   * Also annotates all symbols for the returned code correctly where necessary.
   */
  def instantiateImplicitBlock(b: ImplicitStencil, tpe: symbols.BlockType, span: source.Span = source.Span.missing)(using Context): source.Term = {
    if(!Context.hasErrors) {
      (b, tpe) match {
        case (e @ Error(s, i, failure), _) =>
          Context.abort(util.messages.ImplicitInstantiation(e, tpe))

        case (ImplicitBlockLiteral(name, sym),
          symbols.BlockType.FunctionType(tps, vps, bps, res, effs)) =>
              // We need to refresh the whole binding structure, so we don't have duplicate stuff in the tree.
              // Doing this in a very specialized way here.
              // It annotates the correct concrete types for *this* invocation.
              val (ftpsyms, ftparams, ftargs) = tps.map { x =>
                val sym = symbols.TypeParam(x.name, x.decl)
                val (p, a) = generateResolvedId(sym, span)
                (sym, p,
                  source.TypeRef(a, Many(Nil, span.synthesized), span.synthesized))
              }.unzip3
              val (fvpsyms, fvparams, fvargs) = vps.zipWithIndex.map { (t, i) =>
                val sym = symbols.ValueParam(Name.local(s"value_arg${i}"), Some(t), false, NoSource)
                val (p, a) = generateResolvedId(sym, span)
                (sym,
                  source.ValueParam(p, Some(source.ValueTypeTree(sym.tpe.get, span.synthesized)), isImplicit = false, isBorrowed = false, span.synthesized): source.ValueParam,
                  source.ValueArg(None, source.Var(a, span.synthesized), span.synthesized))
              }.unzip3
              val (fbsyms, fbparams, fbargs) = bps.zipWithIndex.map { (t, i) =>
                val name = Name.local(s"block_arg${i}")
                val sym = symbols.BlockParam(name, Some(t.tpe), symbols.Capture.CaptureParam(name), false, NoSource)
                val (p, a) = generateResolvedId(sym, span)
                (sym,
                  source.BlockParam(p, Some(source.BlockTypeTree(sym.tpe.get, span.synthesized)), false, span.synthesized): source.BlockParam,
                  source.Var(a, span.synthesized))
              }.unzip3
              val target: source.IdTarget = source.IdTarget(source.IdRef(Nil, name, span.synthesized))
              Context.assignSymbol(target.id, sym)
              val unboxedTarget: CallTarget = sym match {
                case sym: (ValueSymbol | symbols.RefBinder) => ExprTarget(typer.UnboxInference.unboxCallee(target))
                case _ => target
              }
              source.BlockLiteral(ftparams, fvparams, fbparams,
                source.Return(source.Call(unboxedTarget, ftargs, Many(fvargs, span.synthesized), Many(fbargs, span.synthesized),
                  span.synthesized), span.synthesized), span.synthesized)

        case (ImplicitVar(kind, name, Some(sym)), _) =>
          val v = Var(IdRef(Nil, name, span.synthesized), span.synthesized)
          Context.assignSymbol(v.id, sym)
          v

        case _ =>
          Context.panic("Unexpected type for implicit stencil for a block argument.")
      }
    } else {
      Context.abort("Not instantiating implicit block argument since there are errors.")
    }
  }

  /**
   * Called from [[Typer]] to get a fresh instance of the given implicit value argument.
   *
   * Also annotates all symbols for the returned code correctly where necessary.
   */
  def instantiateImplicitValue(v: ImplicitStencil, tpe: symbols.ValueType, span: source.Span = source.Span.missing)(using Context): source.ValueArg = {
    def intArg(v: Long, name: Option[String] = None): source.ValueArg =
      ValueArg(name, Literal(v, builtins.TInt, span.synthesized), span.synthesized)

    v match {
      case e @ Error(s, i, failure) =>
        Context.abort(util.messages.ImplicitInstantiation(e, tpe))

      case ImplicitVar(kind, name, Some(sym)) =>
        val content = Var(IdRef(Nil, name, span.synthesized), span.synthesized)
        Context.assignSymbol(content.id, sym)
        source.ValueArg(Some(name), content, span.synthesized) // TODO Is it a problem if this is used more than once?

      case SourcePosition(sym) =>
        // this generates the version with the correct current positions,
        val pos = Context.focus.span.synthesized
        val from = pos.source.offsetToPosition(pos.from)
        val to = pos.source.offsetToPosition(pos.to)
        val target = IdTarget(IdRef(Nil, "SourcePosition", span.synthesized))
        val content: Call = Call(target, Nil, Many(List(
          ValueArg(None, Literal(pos.source.name, builtins.TString, span.synthesized), span.synthesized),
          intArg(from.line), intArg(from.column), intArg(to.line), intArg(to.column)), span.synthesized), Many.empty(span.synthesized), span.synthesized)

        // copying over the annotations generated by Namer.
        Context.assignSymbol(target.id, sym)

        // and returns the result
        source.ValueArg(Some(v.name), content, span.synthesized)

      case CallId() =>
        val id = nextCallId
        nextCallId = nextCallId + 1
        intArg(id, Some(v.name))

      case BoxedStencil(name, block) =>
        val symbols.BoxedType(btpe, _) = tpe: @unchecked
        source.ValueArg(Some(v.name),
          source.Box(Maybe.None(span.synthesized),
            instantiateImplicitBlock(block, btpe, span.synthesized), span),
          span.synthesized)

      case ImplicitBlockLiteral(_, _) => Context.panic("Cannot instantiate block literal as an implicit value argument.")

      case _ => Context.panic(s"Cannot instantiate implicit value ${v.name}.")
    }
  }

}
