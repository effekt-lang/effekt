package effekt
package typer

/**
 * In this file we fully qualify source types, but use symbols directly
 */
import effekt.context.{Annotation, Annotations, Context, ContextOps}
import effekt.context.assertions.*
import effekt.source.{AnyPattern, Def, Effectful, IgnorePattern, Many, MatchGuard, MatchPattern, Maybe, ModuleDecl, NoSource, OpClause, Stmt, TagPattern, Term, Tree, resolve, resolveBlockRef, resolveBlockType, resolveValueType, symbol}
import effekt.symbols.*
import effekt.symbols.builtins.*
import effekt.symbols.kinds.*
import effekt.util.messages.*
import effekt.context.Try

import scala.language.implicitConversions
import scala.collection.mutable
import scala.annotation.tailrec

/**
 * Typechecking
 * ============
 *
 * Preconditions:
 * --------------
 * Typer assumes that all dependencies already have been type checked.
 * In particular, it assumes that all definitions / symbols (functions, parameters etc.)
 * have been annotated with a type: this models a (global) typing context.
 *
 * Postconditions:
 * ---------------
 * All trees will be annotated with intermediate types (and effects). This is useful for
 * IDE support.
 * Also, after type checking, all definitions of the file will be annotated with their type.
 * If a toplevel definition fails, only its annotations produced before the failure are guaranteed to be available.
 *
 * Invariants:
 * -----------
 * The effects inferred by Typer are the capabilities their "contextual" requests resolved to (see [[InferredEffects]]).
 */
case class Result[+T](tpe: T, effects: InferredEffects)

/**
 * The type something is checked against and why (see [[ErrorContext.Because]])
 * Statements pass their expectation on to where their value comes from, newly synthetized expectations have no reason.
 */
case class Expectation(tpe: ValueType, because: Option[ErrorContext.Because] = None)

/**
 * Coercion as inferred by Typer
 */
enum Coercion {
  case ToAny(from: ValueType)
  case FromNothing(to: ValueType)
}

object Typer extends Phase[NameResolved, Typechecked] {

  val phaseName = "typer"

  def run(input: NameResolved)(using Context) = Context.using(module = input.mod, focus = input.tree) {
    val NameResolved(source, tree, mod) = input
    Context.initTyperstate()

    try {
      try {
        Context.timed(phaseName, source.name) {
          Context in {
            Context.withUnificationScope {
              flowingInto(builtins.toplevelCaptures) {
                // We split the type-checking of definitions into "pre-check" and "check"
                // to allow mutually recursive defs
                tree.toplevel.foreach { d => Context.recovering(d) { precheckDef(d) } }
                tree.toplevel.foreach { d =>
                  Context.recovering(d) {
                    val Result(_, effs) = synthDef(d)
                    val unhandled = effs.toEffects
                    if (unhandled.nonEmpty)
                      Context.at(d) {
                        Context.error(pretty"Unhandled effects ${unhandled}")
                      }
                  }
                }
              }
            }
          }
        }
      } finally {
        // Candidate searches restore their speculative state before unwinding here.
        // Commit the surviving annotations even when type checking aborts.
        Context.commitTypeAnnotations()
      }
      checkMain(mod)
    } catch {
      // Recover only after overload resolution has finished backtracking.
      case FatalPhaseError(msg) => Context.report(msg)
    }

    Some(Typechecked(source, tree, mod))
  }

  /**
   * Ensures there are <= 1 main functions, that the potential main function has no unhandled effects and returns Unit.
   */
  def checkMain(mod: Module)(using C: Context) = {
    val mains = Context.findMain(mod)
    if (mains.size > 1) {
      val names = mains.toList.map(sym => pp"${sym.name}").mkString(", ")
      C.abort(pp"Multiple main functions defined: ${names}")
    }
    mains.headOption.foreach { main =>
      val mainFn = main.asUserFunction
      Context.at(mainFn.decl) {
        // If type checking failed before reaching main, there is no type
        C.functionTypeOption(mainFn).foreach {
          case FunctionType(tparams, vparams, bparams, result, effects) =>
            if (vparams.nonEmpty || bparams.nonEmpty) {
              C.abort("Main does not take arguments")
            }

            if (effects.nonEmpty) {
              C.abort(pp"Main cannot have effects, but includes effects: ${effects}")
            }

            result match {
              case symbols.builtins.TInt =>
                C.abort(pp"Main must return Unit, please use `exit(n)` to return an error code.")
              case symbols.builtins.TUnit =>
                ()
              case tpe =>
                matchExpected(tpe, symbols.builtins.TUnit, None)
            }
        }
      }
    }
  }

  //<editor-fold desc="expressions">

  def checkExpr(expr: Term, expected: Option[Expectation])(using Context, Captures): Result[ValueType] =
    checkAgainst(expr, expected) {
      case source.Literal(_, tpe, _) => Result(tpe, Pure)

      case source.If(guards, thn, els, _) =>
        val Result((), guardEffs) = checkGuards(guards)
        val Result(thnTpe, thnEffs) = checkStmt(thn, expected)
        val Result(elsTpe, elsEffs) = checkStmt(els, expected)

        Result(join(expected, List(thnTpe -> ErrorContext.Arm.IfBranch(thn), elsTpe -> ErrorContext.Arm.IfBranch(els))), guardEffs ++ thnEffs ++ elsEffs)

      case source.While(guards, body, default, _) =>
        val Result((), guardEffs) = checkGuards(guards)
        val expectedType = if default.isDefined then expected else Some(Expectation(TUnit))
        val Result(bodyTpe, bodyEffs) = checkStmt(body, expectedType)
        val Result(defaultTpe, defaultEffs) = default.map { s =>
          checkStmt(s, expectedType)
        }.getOrElse(Result(TUnit, InferredEffects.empty))

        Result(join(expected, List(bodyTpe -> ErrorContext.Arm.WhileBranch(Some(body)), defaultTpe -> ErrorContext.Arm.WhileBranch(default))), defaultEffs ++ bodyEffs ++ guardEffs)

      case source.Var(id, _) => id.symbol match {
        case x: RefBinder => Context.lookup(x) match {
          case (btpe, capt) =>
            val vtpe = TState.extractType(btpe)
            usingCapture(capt)
            Result(vtpe, Pure)
        }
        case b: BlockSymbol => Context.abort("Expected an expression, but got a block.")
        case x: ValueSymbol => Result(Context.lookup(x), Pure)
      }

      case e @ source.Assign(id, expr, _) => e.definition match {
        case x: RefBinder =>
          val stTpe = Context.lookup(x) match {
            case (btpe, capt) =>
              usingCapture(capt)
              TState.extractType(btpe)
          }
          val Result(_, eff) = expr `checkAgainst` stTpe
          Result(TUnit, eff)
      }

      case l @ source.Box(annotatedCapture, block, _) =>

        val expectedTpe = expected.map(e => Context.unification(e.tpe)).collect { case BoxedType(tpe, cap) => tpe }
        val inferredCap: Captures = annotatedCapture.map { _.resolve }.getOrElse {
          Context.freshCaptVar(CaptUnificationVar.InferredBox(l))
        }

        flowingInto(inferredCap) {
          val Result(inferredTpe, inferredEff) = checkExprAsBlock(block, expectedTpe)
          val tpe = Context.unification(BoxedType(inferredTpe, inferredCap))
          expected.map(e => Context.unification(e.tpe)) foreach { matchExpected(tpe, _, None) }
          Result(tpe, inferredEff)
        }

      case source.Unbox(_, _) =>
        Context.abort("Expected an expression, but got an unbox (which is a block).")

      case source.Select(receiver, field, _) =>
        Context.panic("Cannot happen: Select is only introduced later")

      case c @ source.Do(op, targs, vargs, bargs, _) =>
        // (1) first check the call
        val Result(tpe, effs) = checkOverloadedFunctionCall(c, op, targs map { _.resolveValueType }, vargs, bargs, expected)
        // (2) now we need to find a capability as the receiver of this effect operation
        // (2a) compute substitution for inferred type arguments
        val typeArgs = Context.annotatedTypeArgs(c)
        val operation = c.definition
        val subst = Substitutions.types(operation.tparams, typeArgs)

        // (2b) substitute into effect type of operation
        val effect = subst.substitute(operation.appliedInterface)
        // (2c) search capability
        val capability = Context.capabilityReceiver(c, effect)
        // (2d) register capability as being used
        usingCapture(CaptureSet(capability.capture))

        // (3) add effect to used effects
        Result(tpe, effs ++ InferredEffects(List(capability)))

      case c @ source.Call(t: source.IdTarget, targs, vargs, bargs, _) =>
        checkOverloadedFunctionCall(c, t.id, targs map { _.resolveValueType }, vargs, bargs, expected)

      case c @ source.Call(source.ExprTarget(e), targs, vargs, bargs, _) =>
        checkCallOfExpr(c, e, targs map { _.resolveValueType }, vargs, bargs, expected)

      case c @ source.MethodCall(receiver, id, targs, vargs, bargs, _) =>
        checkReceiverCall(c, receiver, id, targs map { _.resolveValueType }, vargs, bargs, expected)

      case tree @ source.Region(name, body, _) =>
        val reg = tree.symbol
        Context.bind(reg)

        val inferredCapture = Context.freshCaptVar(CaptUnificationVar.RegionRegion(tree))
        usingCapture(inferredCapture)

        flowingInto(Context.without(inferredCapture, List(reg.capture))) {
          checkStmt(body, expected)
        }

      case tree @ source.TryHandle(prog, handlers, _) =>

        // (1) extract all handled effects and capabilities
        val providedCapabilities: List[symbols.BlockParam] = handlers map Context.withFocus { h =>
          val effect: InterfaceType = h.effect.resolveBlockRef
          val capability = h.capability.map { _.symbol }.getOrElse { Context.freshCapabilityFor(effect) }
          val tpe = capability.tpe.getOrElse { INTERNAL_ERROR("Block type annotation required") }
          Context.bind(capability, tpe, CaptureSet(capability.capture))
          capability
        }

        // Create a fresh capture variable for the continuations ?Ck
        val continuationCapt = Context.freshCaptVar(CaptUnificationVar.HandlerRegion(tree))

        // All used captures flow into the continuation capture, except the ones handled by this handler.
        val continuationCaptHandled = Context.without(continuationCapt, providedCapabilities.map(_.capture))

        // (2) Check the handled program
        val Result(ret, effs) = Context.bindingCapabilities(tree, providedCapabilities) {
          flowingInto(continuationCaptHandled) {
            checkStmt(prog, expected)
          }
        }

        // (3) Check the handlers
        // Also all capabilities used by the handler flow into the capture of the continuation

        var handlerEffs: InferredEffects = Pure

        handlers foreach Context.withFocus { h =>
          flowingInto(continuationCaptHandled) {
            val Result(_, usedEffects) = checkImplementation(h.impl, Some((ret, continuationCapt, prog)))
            handlerEffs = handlerEffs ++ usedEffects
          }
        }

        // (4) Wellformedness checks
        val handlerFor = providedCapabilities.map { cap => (Context.capabilityType(cap), cap) }

        // Helper definitions:
        // - capabilities that are bound explicitly by the user
        val explicitCapabilities = handlers.flatMap { _.capability.map(_.symbol) }.toSet
        // - capabilities grouped by effect, in the order of the handlers
        val capabilityGroups = distinctTypes(handlerFor.map(_._1)).map { effect =>
          effect -> handlerFor.collect { case (e, c) if sameType(e, effect) => c }
        }

        // Compute groups of capabilities that handle the same effects, then
        //  1) check whether all are bound explicitly (which would be fine)
        //  2) it is only a singleton set (which is fine)
        capabilityGroups.foreach {
          case (effect, capabilities) if capabilities.size > 1 =>
            val allExplicit = capabilities.forall { c => explicitCapabilities contains c }

            if (!allExplicit)
              Context.warning(pretty"There are multiple handlers for effect ${effect}; this might not be intended.") {
                help(pretty"Maybe bind capabilities explicitly (e.g. `try { ... } with c: MyEffect { ... }`)?")
              }
          case _ => ()
        }
        capabilityGroups.foreach {
          case (effect, capabilities) =>
            val allImplicit = capabilities.forall { c => !(explicitCapabilities contains c) }
            val used = capabilities.exists(effs.capabilities.contains)

            if (allImplicit && !used)
              Context.warning(pp"Handling effect ${effect}, which seems not to be used by the program.")
        }

        // The captures of the handler continue flowing into the outer scope
        usingCapture(continuationCapt)

        Result(ret, (effs -- providedCapabilities) ++ handlerEffs)

      case tree @ source.Match(scs, clauses, default, _) =>

        // (1) Check scrutinees
        // for example. tpe = List[Int]
        val results = scs.map{ sc => checkExpr(sc, None) }

        var resEff = InferredEffects.union(results.map { case Result(tpe, effs) => effs })

        // check that number of patterns matches number of scrutinees
        val arity = scs.length
        clauses.foreach {
          case cls @ source.MatchClause(source.MultiPattern(patterns, _), guards, body, _) =>
            if (patterns.length != arity) {
              Context.at(cls){
                Context.error(pp"Number of patterns (${patterns.length}) does not match number of parameters / scrutinees (${arity}).")
              }
            }
          case cls @ source.MatchClause(pattern, guards, body, _) =>
            if (arity != 1) {
              Context.at(cls) {
                Context.error(pp"Number of patterns (1) does not match number of parameters / scrutinees (${arity}).")
              }
            }
        }

        val arms = clauses.map {
          case source.MatchClause(p, guards, body, _) =>
            // (3) infer types for pattern(s)
            p match {
              case source.MultiPattern(ps, _) =>
                (results zip ps).foreach { case (Result(tpe, effs), p) =>
                  Context.bind(checkPattern(tpe, p))
                }
              case p =>
                val Result(tpe, effs) = results.head
                Context.bind(checkPattern(tpe, p))
            }
            // infer types for guards
            val Result((), guardEffs) = checkGuards(guards)
            // check body of the clause
            val Result(clTpe, clEff) = Context in { checkStmt(body, expected) }

            resEff = resEff ++ clEff ++ guardEffs
            clTpe -> ErrorContext.Arm.MatchClause(body)
        } ++ default.map { body =>
          val Result(defaultTpe, defaultEff) = Context in { checkStmt(body, expected) }
          resEff = resEff ++ defaultEff
          defaultTpe -> ErrorContext.Arm.MatchClause(body)
        }

        // Clauses could in general be empty if there are no constructors
        // In that case the scrutinee couldn't have been constructed and
        // we can unify with everything.
        Result(join(expected, arms), resEff)

      case source.Hole(id, Template(strings, args), span) =>
        val h = id.symbol.asHole
        val tpes = args.map(stmt =>
          val Result(tpe, effs) = checkStmt(stmt, None)
          Some(tpe)
        )
        h.expectedType = expected.map(_.tpe)
        h.argTypes = tpes

        Result(expected.map(_.tpe).getOrElse(TBottom), Pure)

      case tree : source.New => Context.abort("Expected an expression, but got an object implementation (which is a block).")
      case tree : source.BlockLiteral => Context.abort("Expected an expression, but got a block literal.")
    }

  // Sideeffect: binds names in the current scope
  def checkGuards(guards: List[MatchGuard])(using Context, Captures): Result[Unit] =
    var effs = InferredEffects.empty
    guards foreach { g =>
      val Result(bindings, guardEffs) = checkGuard(g)
      Context.bind(bindings)
      effs = effs ++ guardEffs
    }
    Result((), effs)


  /**
   * The [[continuationDetails]] are only provided, if a continuation is captured (that is for implementations as part of effect handlers).
   */
  def checkImplementation(impl: source.Implementation, continuationDetails: Option[(ValueType, CaptUnificationVar, source.Stmt)])(using Context, Captures): Result[InterfaceType] = Context.focusing(impl) {
    case source.Implementation(sig, clauses, _) =>

      var handlerEffects: InferredEffects = Pure

      // Extract interface and type arguments from annotated effect
      val tpe @ InterfaceType(constructor, targs) = sig.resolveBlockRef
      val interface = constructor.asInterface // can only implement concrete interfaces

      // (3) check all operations are covered
      val covered = clauses.map { _.definition }
      val notCovered = interface.operations.toSet -- covered.toSet

      if (notCovered.nonEmpty) {
        val explanation = notCovered.map { op => pp"${op.name} of interface ${op.interface.name}" }.mkString(", ")
        Context.error(pretty"Missing definitions for operations: ${explanation}")
      }

      if (covered.size > covered.distinct.size)
        Context.error("Duplicate definitions of operations")

      clauses foreach Context.withFocus {
        case d @ source.OpClause(op, tparams, vparams, bparams, retAnnotation, body, resume, _) =>

          retAnnotation.foreach {
            case Effectful(otherTpe, otherEffs2, span) =>
              // if there is a return type annotation from the user, report an error
              // see PR #148 for more details
              // TODO: Can we somehow use the return type provided by the user?
              Context.abort(pretty"Unexpected type annotation on operation ${op}.")
          }

          val declaredOperation = interface.operations.find(o => o.name.name == op.name).getOrElse {
            Context.abort(pretty"Operation ${op.name} not defined in ${interface.name}.")
          }
          val declared = Context.lookupFunctionType(d.definition)

          def assertArity(kind: String, got: Int, expected: Int): Unit =
            if (got != expected)
              Context.abort(pretty"Number of ${kind} (${got}) does not match declaration of '${op.name}', which expects ${expected}.")

          // if we have zero given type parameters, we synthesize them -- no need to check then
          if (tparams.nonEmpty) assertArity("type parameters", tparams.size, declared.tparams.size - targs.size)
          assertArity("value parameters", vparams.size, declared.vparams.size)

          //     effect E[A, B, ...] { def op[C, D, ...]() = ... }  !--> op[A, B, ..., C, D, ...]
          // The parameters C, D, ... are existentials
          val existentialParams: List[TypeVar] = if (tparams.size == declared.tparams.size - targs.size) {
            tparams.map { tparam => tparam.symbol.asTypeParam }
          } else {
            val missing = declared.tparams.drop(targs.size).map(t => util.show(t)).mkString("[", ", ", "]")
            Context.abort(pretty"Operation ${op} requires additional parameters: ${missing}")
          }
          val existentials = existentialParams.map(ValueTypeRef.apply)

          // the captures of this clause's capabilities, in the order the declared effects are passed
          def freshCparamsForEffects() = declared.effects.toList.map { tpe => CaptureParam(tpe.name) }

          // distinguish between handler operation or object operation (which does not capture a cont.)
          val Result(_, effs) = continuationDetails match {
            // normal object: no continuation there
            case None =>
              // block parameters are to be bound by the definition itself instead of by resume when using handlers
              assertArity("block parameters", bparams.size, declared.bparams.size)

              val cparamsForBlocks = bparams.map { p => p.symbol.capture }
              val cparamsForEffects = freshCparamsForEffects()
              val cparams = cparamsForBlocks ++ cparamsForEffects

              // substitute actual type parameter and capture parameters for declared ones
              val (vps, bps, tpe, effs) =
                Context.instantiate(declared, targs ++ existentials, cparams.map(cap => CaptureSet(cap))) : @unchecked

              (vparams zip vps).foreach {
                case (param, declaredType) =>
                  val sym = param.symbol
                  val annotatedType = sym.tpe
                  annotatedType.foreach(matchDeclared(_, declaredType, param))
                  Context.bind(sym, annotatedType.getOrElse(declaredType))
              }

              (bparams zip bps zip cparamsForBlocks).foreach {
                case ((param, declaredType), capture) =>
                  val sym = param.symbol
                  val annotatedType = sym.tpe
                  annotatedType.foreach { matchDeclared(_, declaredType, param) }
                  Context.bind(sym, annotatedType.getOrElse(declaredType), CaptureSet(capture))
              }

              // these capabilities are later introduced as parameters in capability passing
              val capabilities = (effs zip cparamsForEffects).map {
                case (tpe, capt) => Context.freshCapabilityFor(tpe, capt)
              }

              val bodyRegion = Context.freshCaptVar(CaptUnificationVar.OpClause(d))

              val Result(bodyType, bodyEffs) = Context.bindingCapabilities(d, capabilities) {
                flowingInto(bodyRegion) {
                  body `checkAgainst` tpe
                }
              }

              usingCaptureWithout(bodyRegion) {
                cparams
              }

              Result(bodyType, bodyEffs -- capabilities)

            // handler implementation: we have a continuation
            case Some(ret, continuationCapt, handled) =>

              if (bparams.nonEmpty)
                Context.error("Block parameters are bound by resume and not the effect operation itself")

              def isBidirectional = declared.effects.nonEmpty || declared.bparams.nonEmpty

              val cparamsForBlocks = declaredOperation.bparams.map { p => CaptureParam(p.name) } // use the original name
              val cparamsForEffects = freshCparamsForEffects()
              val cparams = cparamsForBlocks ++ cparamsForEffects

              val (vps, bps, tpe, effs) =
                Context.instantiate(declared, targs ++ existentials, cparams.map(cap => CaptureSet(cap))) : @unchecked

              (vparams zip vps).foreach {
                case (param, declaredType) =>
                  val sym = param.symbol
                  val annotatedType = sym.tpe
                  annotatedType.foreach(matchDeclared(_, declaredType, param))
                  Context.bind(sym, annotatedType.getOrElse(declaredType))
              }

              // (4) synthesize type of continuation
              val resumeType: FunctionType = if (isBidirectional) {
                // resume { {f} => e }
                val resumeType = FunctionType(Nil, Nil, (cparamsForBlocks zip bps).map(Tracked.apply),
                  tpe, Effects((cparamsForEffects zip effs).map(Tracked.apply)))
                val resumeCapt = CaptureParam(Name.local("resumeBlock"))
                FunctionType(Nil, Nil, List(Tracked(resumeCapt, resumeType)), ret, Effects.Pure)
              } else {
                // resume(v)
                FunctionType(Nil, List(tpe), Nil, ret, Effects.Pure)
              }
              Context.bind(Context.symbolOf(resume).asBlockSymbol, resumeType, continuationCapt)

              checkStmt(body, Some(Expectation(ret, Some(ErrorContext.Because.HandlerClauseResult(resumeType, handled)))))
          }

          handlerEffects = handlerEffects ++ effs
      }

      // The implementation has the annotated block type
      Context.annotateInferredType(impl, tpe)

      Result(tpe, handlerEffects)
  }



  /**
   * We defer checking whether something is first-class or second-class to Typer now.
   */
  def checkExprAsBlock(expr: Term, expected: Option[BlockType],
                       expectedCallHint: Option[(Int, ValueType)] = None)(using Context, Captures): Result[BlockType] =
    checkWellformedness(expr) {
      case u @ source.Unbox(expr, _) => {
        // Use `expected` to guide inference of the boxed type
        val expectedTpe = expected map { tpe =>
          val captVar = Context.freshCaptVar(CaptUnificationVar.InferredUnbox(u))
          BoxedType(tpe, captVar)
        }
        val Result(vtpe, eff1) = checkExpr(expr, expectedTpe.map(Expectation(_)))
        // TODO here we also need unification variables for block types!
        // C.unify(tpe, BoxedType())
        Context.unification(vtpe) match {
          case BoxedType(btpe, capt2) =>
            usingCapture(capt2)
            Result(btpe, eff1)
          case unresolved =>
            // `expected` wasn't enough to resolve the type (e.g. unconstrained type variable ?B).
            // Now we *lazily* construct a partial function type to avoid polluting
            // the unification state in the normal case where the first branch succeeds.
            // We only do this when the callee type appears to be unconstrained.
            (expectedCallHint, unresolved) match {
              case (Some(arity, retTpe), ValueTypeRef(_: UnificationVar)) =>
                val freshVps = List.fill(arity) {
                  ValueTypeRef(Context.freshTypeVar(TypeParam(Name.local("_"), NoSource), u))
                }
                val partialFn = FunctionType(Nil, freshVps, Nil, retTpe, Effects.empty)
                val captVar = Context.freshCaptVar(CaptUnificationVar.InferredUnbox(u))
                matchExpected(vtpe, BoxedType(partialFn, captVar), None)
                usingCapture(captVar)
                Result(partialFn, eff1)
              case _ =>
                Context.annotationOption(Annotations.UnboxParent, u) match {
                  case Some(source.DefDef(id, captures, annot, block, doc, span)) =>
                    // Since this `unbox` was synthesized by the compiler from `def foo = E`,
                    // it's possible that the user simply doesn't know that they should have used the `val` keyword to specify a value
                    // instead of using `def`; see [issue #130](https://github.com/effekt-lang/effekt/issues/130) for more details
                    Context.abort(pretty"Expected the right-hand side of a `def` binding to be a block, but got a value of type $vtpe.") {
                      help(pretty"Maybe try `val` if you're defining a value.")
                    }
                  case Some(source.IdTarget(id)) =>
                    // Since this `unbox` was synthesized by the compiler when trying to call a value as if it was a function (e.g., `myArray(0)`),
                    // we provide a more helpful error message; see [issue #737](https://github.com/effekt-lang/effekt/issues/737)
                    Context.abort(pretty"Expected $id to be a function, but got a value of type $vtpe instead, which cannot be called as a function.")
                  case _ =>
                    Context.abort(pretty"Unbox requires a boxed type, but got $vtpe.")
                }
            }
        }
      }

      case source.Var(id, _) => id.symbol match {
        case b: BlockSymbol =>
          val (tpe, capt) = Context.lookup(b)
          expected.foreach(exp => matchExpected(tpe, exp))
          usingCapture(capt)
          Result(tpe, Pure)
        case e: ValueSymbol =>
          Context.abort(pretty"Expected a block variable, but ${id} is a value.") {
            help(pretty"Maybe use explicit syntax: { () => ${id} }")
          }
      }

      case source.New(impl, _) =>
        val r @ Result(got, eff) = checkImplementation(impl, None)
        expected foreach { matchExpected(got, _) }
        r

      case s : source.MethodCall => sys error "Nested capability selection not yet supported"

      case arg: source.BlockLiteral => expected match {
        case Some(tpe: FunctionType) => checkFunctionArgument(arg, tpe)
        case Some(tpe) => Context.abort(pretty"Block literal has a function type, but expected type is: ${tpe}")
        case None => inferFunctionArgument(arg)
      }

      case other => Context.abort("Expected block, but got an expression.")
    }

  //</editor-fold>

  //<editor-fold desc="pattern matching">
  def checkPattern(sc: ValueType, pattern: MatchPattern)(using Context, Captures): Map[Symbol, ValueType] = Context.focusing(pattern) {
    case source.IgnorePattern(_)    => Map.empty
    case p @ source.AnyPattern(id, _) => Map(p.symbol -> sc)
    case p @ source.LiteralPattern(lit, _) =>
      Context.requireSubtype(sc, lit.tpe, ErrorContext.PatternMatch(sc, lit.tpe, p))
      Map.empty
    case p @ source.TagPattern(id, tparams, patterns, _) =>

      // symbol of the constructor we match against
      val sym: Constructor = p.definition

      val universals   = sym.tparams.take(sym.tpe.tparams.size)
      val existentials = sym.tparams.drop(sym.tpe.tparams.size)

      // create fresh unification variables
      val freshUniversals   = universals.map { t => Context.freshTypeVar(t, pattern) }

      if (tparams.size != existentials.size) {
        if (existentials.isEmpty)
          Context.abort(pretty"Constructor ${sym.name} does not have existential type parameters, but the pattern binds ${tparams.size}.")
        else {
          val expected = existentials.map(t => util.show(t)).mkString("[", ", ", "]")
          Context.abort(pretty"Pattern needs to bind the existential type parameters ${expected} of constructor ${sym.name}, but it binds ${tparams.size}.")
        }
      }

      // the existentials are **bound** by the pattern
      val boundExistentials = tparams.map { tparam => tparam.symbol.asTypeParam }

      val targs = (freshUniversals ++ boundExistentials).map { t => ValueTypeRef(t) }

      // (4) Compute blocktype of this constructor with rigid type vars
      // i.e. Cons : `(?t1, List[?t1]) => List[?t1]`
      val (vps, _, ret, _) = Context.instantiate(sym.toType, targs, Nil)

      // (5) given a scrutinee of `List[Int]`, we learn `?t1 -> Int`
      matchPattern(sc, ret, p)

      // (6) check nested patterns
      var bindings = Map.empty[Symbol, ValueType]

      if (patterns.size != vps.size)
          Context.abort(s"Wrong number of pattern arguments, given ${patterns.size}, expected ${vps.size}.")

      (patterns zip vps) foreach {
        case (pat, par: ValueType) =>
          bindings ++= checkPattern(par, pat)
      }

      bindings
    case source.MultiPattern(patterns, _) =>
      Context.panic("Multi-pattern should have been split at the match and not occur nested.")
  } match { case res => Context.annotateInferredType(pattern, sc); res }

  def checkGuard(guard: MatchGuard)(using Context, Captures): Result[Map[Symbol, ValueType]] = guard match {
    case MatchGuard.BooleanGuard(condition, _) =>
      val Result(tpe, effs) = checkExpr(condition, Some(Expectation(TBoolean)))
      Result(Map.empty, effs)
    case MatchGuard.PatternGuard(scrutinee, pattern, _) =>
      val Result(tpe, effs) = checkExpr(scrutinee, None)
      Result(checkPattern(tpe, pattern), effs)
  }

  //</editor-fold>

  //<editor-fold desc="statements and definitions">

  def checkStmt(stmt: Stmt, expected: Option[Expectation])(using Context, Captures): Result[ValueType] =
    checkAgainst(stmt, expected) {
      // local mutable state
      case source.DefStmt(d @ source.VarDef(id, annot, binding, doc, span), rest, _) =>
        val sym = d.symbol
        val stCapt = CaptureSet(sym.capture)

        val Result(tpeBind, effBind) = d.symbol.tpe match {
          case Some(t) => binding `checkAgainst` t
          case None    => checkStmt(binding, None)
        }
        val stTpe = TState(tpeBind)

        Context in {
          Context.bind(sym, stTpe, stCapt)
          val inferredCapture = Context.freshCaptVar(CaptUnificationVar.VarRegion(d))
          usingCapture(inferredCapture)

          flowingInto(Context.without(inferredCapture, List(sym.capture))) {
            val Result(res, eff) = checkStmt(rest, expected)
            Result(res, eff ++ effBind)
          }
        }

      case source.DefStmt(b, rest, span) =>
        val Result(t, effBinding) = Context in { precheckDef(b); synthDef(b) }
        val Result(r, effStmt) = checkStmt(rest, expected)
        Result(r, effBinding ++ effStmt)

      // <expr> ; <stmt>
      case source.ExprStmt(e, rest, span) =>
        val Result(_, eff1) = checkExpr(e, None)
        val Result(r, eff2) = checkStmt(rest, expected)
        Result(r, eff1 ++ eff2)

      case source.Return(e, span)        => checkExpr(e, expected)

      case source.BlockStmt(stmts, span) => Context in { checkStmt(stmts, expected) }
    }

  // not really checking, only if defs are fully annotated, we add them to the typeDB
  // this is necessary for mutually recursive definitions
  def precheckDef(d: Def)(using Context): Unit = Context.focusing(d) {
    case d @ source.FunDef(id, tps, vps, bps, cpt, ret, body, doc, span) =>
      val fun = d.symbol

      // (1) make up a fresh capture unification variable or use the annotated captures and annotate on function symbol
      val cap = fun.annotatedCaptures.getOrElse(Context.freshCaptVar(CaptUnificationVar.FunctionRegion(d)))
      Context.bind(fun, cap)

      // (2) Store the annotated type (important for (mutually) recursive and out-of-order definitions)
      fun.annotatedType.foreach { tpe => Context.bind(fun, tpe) }

    case d @ source.DefDef(id, cpt, annot, body, doc, span) =>
      val obj = d.symbol

      // (1) make up a fresh capture unification variable or use the annotated captures
      val cap = obj.caps.getOrElse(Context.freshCaptVar(CaptUnificationVar.BlockRegion(d)))

      // (2) annotate capture variable (and type)
      body match {
        case source.New(source.Implementation(tpe, _, _), _) =>
          Context.bind(obj, Context.resolvedType(tpe).asInterfaceType, cap)
        case _ =>
          Context.bind(obj, cap)
      }

    case d @ source.ExternDef(cap, id, tps, vps, _, bps, tpe, body, doc, span) =>
      val fun = d.symbol

      Context.bind(fun, fun.toType, fun.capture)
      if (fun.effects.nonEmpty) {
        Context.abort("Unhandled control effects on extern defs not allowed")
      }

    case d @ source.ExternResource(id, tpe, doc, span) =>
      Context.bind(d.symbol)

    case d @ source.InterfaceDef(id, tparams, ops, doc, span) =>
      d.symbol.operations.foreach { op =>
        if (op.effects.toList contains op.appliedInterface) {
          Context.error("Bidirectional effects that mention the same effect recursively are not (yet) supported.")
        }

        val tpe = op.toType
        wellformed(tpe)
        Context.bind(op, tpe)
      }

    case source.DataDef(id, tparams, ctors, doc, span) =>
      ctors.foreach { c =>
        val constructor = c.symbol
        Context.bind(constructor, constructor.toType, CaptureSet())
        constructor.fields.foreach { field =>
          val tpe = field.toType
          wellformed(tpe)
        }
      }

    case d @ source.RecordDef(id, tparams, fields, doc, span) =>
      val constructor = d.symbol.constructor
      Context.bind(constructor, constructor.toType, CaptureSet())
      constructor.fields.foreach { field =>
        val tpe = field.toType
        wellformed(tpe)
        Context.bind(field, tpe, CaptureSet())
      }

    case d: source.TypeDef => wellformed(d.symbol.tpe)
    case d: source.EffectDef => d.symbol.effs.foreach { wellformed }

    case _ => ()
  }

  def synthDef(d: Def)(using Context, Captures): Result[Unit] = Context.at(d) {
    d match {
      case d @ source.FunDef(id, tps, vps, bps, cpt, ret, body, doc, span) =>
        val sym = d.symbol
        // was assigned by precheck
        val functionCapture = Context.lookupCapture(sym)

        // We can also try to solve for the function capture, after checking the function.
        // Hence we provide it to `withUnificationScope`.
        val captVars = functionCapture match {
          case x: CaptUnificationVar => List(x)
          case _ => Nil
        }
        val Result(funTpe, unhandledEffects) = Context.withUnificationScope(captVars) {

          sym.vparams foreach Context.bind
          sym.bparams foreach Context.bind

          // to subtract the capabilities, which are only inferred bottom up, we need a **second** unification variable
          val inferredCapture = Context.freshCaptVar(CaptUnificationVar.FunctionRegion(d))

          flowingInto(inferredCapture) {

            (sym.annotatedType: @unchecked) match {
              case Some(annotated) =>
                // the declared effects are considered as bound
                val capabilities = annotated.effects.effects.map { e => Context.freshCapabilityFor(e.tpe, e.capture) }

                // block parameters and capabilities for effects are assumed bound
                val Result(tpe, effs) = Context.bindingCapabilities(d, capabilities) {
                   Context in { body `checkAgainst` annotated.result }
                }
                Context.annotateInferredType(d, tpe)
                Context.annotateInferredEffects(d, effs.toEffects)

                // TODO also annotate the capabilities
                flowsIntoWithout(inferredCapture, functionCapture) {
                  annotated.cparams
                }

                Result(annotated, effs -- capabilities)

              case None =>
                // `main` cannot have effects, so let's checked it as if it were declared with `Unit / {}`
                val Result(tpe, effs) = if (Context.isMain(sym))
                  Context.bindingCapabilities(d, Nil) { Context in { checkStmt(body, None) } }
                // all effects are handled by the function itself (since they are inferred)
                else Context.bindingAllCapabilities(d) {
                  Context in { checkStmt(body, None) }
                }

                // We do no longer use the order annotated on the function, but always the canonical ordering.
                val capabilities = effs.canonical

                Context.bindCapabilities(d, capabilities)
                Context.annotateInferredType(d, tpe)
                Context.annotateInferredEffects(d, effs.toEffects)

                // we subtract all capabilities introduced by this function to compute its capture
                flowsIntoWithout(inferredCapture, functionCapture) {
                  (sym.bparams ++ capabilities).map(_.capture)
                }

                val funType = sym.toType(tpe, Effects(capabilities.map { c => Tracked(c.capture, Context.capabilityType(c)) }))
                Result(funType, Pure)
            }
          }
        }
        // we bind the function type outside of the unification scope to solve for variables.
        val substituted = Context.unification(funTpe)
        assertConcreteFunction(id, substituted)
        Context.bind(sym, substituted)

        Result((), unhandledEffects)

      case d @ source.ValDef(id, annot, binding, doc, span) =>
        val Result(t, effBinding) = d.symbol.tpe match {
          case Some(t) =>
            val Result(_, eff) = binding `checkAgainst` t
            // use annotated, not inferred type
            Result(t, eff)
          case None => checkStmt(binding, None)
        }

        Context.bind(d.symbol, t)

        Result((), effBinding)

      // regions
      case d @ source.RegDef(id, annot, reg, binding, doc, span) =>
        val sym = d.symbol
        // we use the current region as an approximation for the state
        val stCapt = Context.symbolOf(reg) match {
          case b: BlockSymbol =>
            Context.lookup(b) match {
              case (TRegion, capt) => capt
              case _               => Context.at(reg) { Context.abort("Expected a region.") }
            }
          case _ => Context.at(reg) { Context.abort("Expected a region.") }
        }

        // bind region as capture for the variable
        Context.bind(sym, stCapt)

        val Result(tpeBind, effBind) = d.symbol.tpe match {
          case Some(t) => binding `checkAgainst` t
          case None    => checkStmt(binding, None)
        }
        val stTpe = TState(tpeBind)

        // to allocate into the region, it needs to be live...
        usingCapture(stCapt)

        Context.bind(sym, stTpe, stCapt)

        Result((), effBind)

      case d @ source.DefDef(id, captures, annot, binding, doc, span) =>
        // this can either be the annotated captures or a fresh capture unification variable
        val symbolCaptures = Context.lookupCapture(d.symbol)
        val captVars = symbolCaptures match {
          case x: CaptUnificationVar => List(x)
          case _ => Nil
        }

        // we require the potential capture variable to be solved after checking this block.
        Context.withUnificationScope(captVars) {
          flowingInto(symbolCaptures) {
            val Result(t, effBinding) = checkExprAsBlock(binding, d.symbol.tpe)
            Context.bind(d.symbol, t, symbolCaptures)
            Result((), effBinding)
          }
        }

      case d @ source.ExternDef(captures, id, tps, vps, _, bps, tpe, bodies, doc, span) => Context.withUnificationScope {
        val sym = d.symbol
        sym.vparams foreach Context.bind
        sym.bparams foreach Context.bind

        val functionCapture = Context.lookupCapture(sym)
        val inferredCapture = Context.freshCaptVar(CaptUnificationVar.ExternDefRegion(d))


        flowsIntoWithout(inferredCapture, functionCapture) {
          sym.bparams.map(_.capture)
        }
        flowingInto(inferredCapture) {

          // Note: Externs are always annotated with a type
          val expectedReturnType = d.symbol.annotatedType.get.result
          bodies.foreach {
            case source.ExternBody.StringExternBody(ff, body, span) =>
              body.args.foreach {
                case source.ExternSplice.Value(arg) => checkExpr(arg, None)
                case source.ExternSplice.TypeArg(_) => ()
              }
            case source.ExternBody.EffektExternBody(ff, body, span) =>
              checkStmt(body, Some(Expectation(expectedReturnType)))
            case u: source.ExternBody.Unsupported => u
          }
        }

        Result((), Pure)
      }

      // all other definitions have already been prechecked
      case d =>
        Result((), Pure)
    }
  }

  //</editor-fold>

  //<editor-fold desc="Function calls, arguments, and parameters">

  // Example.
  //   BlockParam: def foo { f: Int => String / Print }
  //   BlockArg: foo { n => println("hello" + n) }
  //     or
  //   BlockArg: foo { (n: Int) => println("hello" + n) }
  //
  // TODO For now we assume that handled effects can not show up in the return type of the block argument.
  def checkFunctionArgument(arg: source.BlockLiteral, expected: FunctionType)(using Context, Captures): Result[BlockType] = Context.focusing(arg) {

    case decl @ source.BlockLiteral(tparams, vparams, bparams, body, _) =>

      // (1) Apply what we already know.
      val bt @ FunctionType(tps, vps, bps, tpe1, effs) = expected

      // (2) Check wellformedness (that type, value, block params and args align)
      assertArgsParamsAlign(name = None, Aligned(tparams, tps), Aligned(vparams, vps), Aligned(bparams, bps.map(_.tpe)))

      if (tparams.isEmpty && tps.nonEmpty) {
        val missing = tps.map(t => util.show(t)).mkString("[", ", ", "]")
        Context.abort(pretty"Block argument needs to bind the type parameters ${missing}.")
      }

      // (3) Substitute type parameters
      val typeParams = tparams.map { p => p.symbol.asTypeParam }
      val typeSubst = Substitutions.types(tps, typeParams.map { p => ValueTypeRef(p) })

      // (4) Check type annotations against declaration
      val valueTypes = (vparams zip vps) map {
        case (param, expected) =>
          val adjusted = typeSubst `substitute` expected
          // check given matches the expected, if given at all
          val tpe = param.symbol.tpe.map { got =>
            matchDeclared(got, adjusted, param);
            got
          } getOrElse { adjusted }
          // bind types to check body
          Context.bind(param.symbol, tpe)
          tpe
      }

      val blockTypes = (bparams zip bps.map(_.tpe)) map {
        case (param, expTpe) =>
          val adjusted = typeSubst `substitute` expTpe
          val sym = param.symbol
          // check given matches the expected, if given at all
          val got = sym.tpe.map { got =>
            matchDeclared(got, adjusted, param)
            got
          } getOrElse { adjusted }
          // bind types to check body
          Context.bind(param.symbol, got, CaptureSet(sym.capture))
          got
      }

      // (4) Bind capabilities for all effects "handled" by this function, in the order they are passed
      val capabilities = effs.toList.map { tpe => Context.freshCapabilityFor(Context.unification(typeSubst `substitute` tpe)) }

      // (5) Substitute capture params
      val captParams = (bparams.map(_.symbol) ++ capabilities).map { p => p.capture }
      val captSubst = Substitutions.captures(bt.cparams, captParams.map { p => CaptureSet(p) })

      // (6) Substitute both types and captures into expected return type
      val subst = typeSubst ++ captSubst

      val expectedReturn = subst `substitute` tpe1

      // (7) Check function body
      val bodyRegion = Context.freshCaptVar(CaptUnificationVar.AnonymousFunctionRegion(arg))

      val Result(bodyType, bodyEffs) = Context.bindingCapabilities(decl, capabilities) {
         flowingInto(bodyRegion) { body `checkAgainst` expectedReturn }
      }

      usingCaptureWithout(bodyRegion) { captParams }

      val tpe = FunctionType(typeParams, valueTypes, (bparams zip blockTypes).map { (p, t) => Tracked(p.symbol.capture, t) }, bodyType,
        Effects(capabilities.map { c => Tracked(c.capture, Context.capabilityType(c)) }))

      Result(tpe, bodyEffs -- capabilities)
  }

  def inferFunctionArgument(arg: source.BlockLiteral)(using Context, Captures): Result[BlockType] = Context.focusing(arg) {
    case arg @ source.BlockLiteral(tparams, vparams, bparams, body, _) => Context in {
      val tps = tparams.map { p => p.symbol.asTypeParam }
      val vps = vparams.map { p =>
        val param = p.symbol
        val tpe = p.symbol.tpe.getOrElse {
          Context.at(p.id) {
            Context.abort(pretty"Value parameter ${p.id} of a block literal is ambiguous, please provide a type annotation.")
          }
        }
        Context.bind(param, tpe)
        tpe
      }
      val bps = bparams.map { p =>
        val param = p.symbol
        val tpe = param.tpe.getOrElse {
          Context.at(p.id) {
            Context.abort(pretty"Block parameter ${p.id} of a block literal is ambiguous, please provide a type annotation.")
          }
        }
        Context.bind(param, tpe)
        tpe
      }

      // like with non-annotated function definitions, we need to use a separate unification variable to
      // subtract bound (but inferred) capabilities later.
      val inferredCapture = Context.freshCaptVar(CaptUnificationVar.AnonymousFunctionRegion(arg))
      val Result(tpe, effs) = Context.bindingAllCapabilities(arg) {
        flowingInto(inferredCapture) {
          Context in { checkStmt(body, None) }
        }
      }

      // The order of effects annotated to the function is the canonical ordering for capabilities
      val capabilities = effs.canonical
      Context.bindCapabilities(arg, capabilities)

      val funType = FunctionType(tps, vps, (bparams zip bps).map { (p, t) => Tracked(p.symbol.capture, t) }, tpe,
        Effects(capabilities.map { c => Tracked(c.capture, Context.capabilityType(c)) }))

      // Like with functions, bound parameters and capabilities are not closed over
      usingCaptureWithout(inferredCapture) {
        (bparams.map(_.symbol) ++ capabilities).map(_.capture)
      }

      Result(funType, Pure)
    }
  }

  def findFunctionTypeFor(sym: BlockSymbol)(using Context): (FunctionType, Captures) = sym match {
    // capture of effect operations is dealt with by type checking Do or MethodCall
    case b: Operation => (Context.lookupFunctionType(b), CaptureSet.empty)
    case b: BlockSymbol => (Context.lookupFunctionType(b), Context.lookupCapture(b))
  }

  def checkCallOfExpr(
    call: source.CallLike,
    callee: source.Term,
    targs: List[ValueType],
    vargs: Many[source.ValueArg],
    bargs: Many[source.Term],
    expected: Option[Expectation]
  )(using Context, Captures): Result[ValueType] = {
    // Construct a hint: expected arity + return type
    // Fresh vars are created inside checkExprAsBlock only if the callee type is unresolved.
    // Note that block args are excluded, their types would require block type unification. [!]
    val hint: Option[(Int, ValueType)] =
      if bargs.isEmpty then expected.map(e => (vargs.length, e.tpe))
      else None

    val Result(tpe, funEffs) = checkExprAsBlock(callee, None, hint) match {
      case Result(b: FunctionType, capt) => Result(b, capt)
      case _ => Context.abort("Cannot infer function type for callee.")
    }

    val Result(t, eff) = checkCallTo(call, "function", Nil, Nil, tpe, targs, vargs, bargs, expected, None)
    Result(t, eff ++ funEffs)
  }

  def checkReceiverCall(
    call: source.MethodCall,
    receiver: source.Term,
    id: source.IdRef,
    targs: List[ValueType],
    vargs: Many[source.ValueArg],
    bargs: Many[source.Term],
    expected: Option[Expectation]
  )(using Context, Captures): Result[ValueType] = {
    val (scopes, iscope) = id.symbol match {
      // an overloaded call target
      case CallTarget(syms, iscope) => (syms, iscope)
      // already resolved by a previous attempt to typecheck
      case sym: TermSymbol => (List(Set(sym)), None)
      case s => Context.panic(s"Not a valid call target: ${s}")
    }

    def checkCandidate(expected: Option[Expectation])(sym: TermSymbol) =
      checkReceiverCallTo(call, receiver, sym, targs, vargs, bargs, expected, iscope)

    // without the expected type: the suggestion must not depend on an enclosing choice
    resolveOverloadedCall(id, scopes, explainMissingMethod(id, iscope)(checkCandidate(None)))(checkCandidate(expected))
  }

  def checkReceiverCallTo(
    call: source.MethodCall,
    receiver: source.Term,
    sym: TermSymbol,
    targs: List[ValueType],
    vargs: Many[source.ValueArg],
    bargs: Many[source.Term],
    expected: Option[Expectation],
    scope: Option[scopes.Scope]
  )(using Context, Captures): Result[ValueType] = sym match {
    case op: Operation =>
      checkMethodCall(call, UnboxInference.asBlock(receiver), op, targs, vargs, bargs, expected, scope)
    case _ if UnboxInference.isBlockLike(receiver) =>
      checkCallToCandidate(call, sym, targs, vargs, Many(receiver :: bargs.unspan, bargs.span), expected, scope)
    case _ =>
      checkCallToCandidate(call, sym, targs, Many(source.ValueArg.Unnamed(receiver) :: vargs.unspan, vargs.span), bargs, expected, scope)
  }

  def checkMethodCall(
    call: source.CallLike,
    receiver: source.Term,
    op: Operation,
    targs: List[ValueType],
    vargs: Many[source.ValueArg],
    bargs: Many[source.Term],
    expected: Option[Expectation],
    scope: Option[scopes.Scope]
  )(using Context, Captures): Result[ValueType] = {
    val Result(recvTpe, recvEffs) = checkExprAsBlock(receiver, None)

    val interface = recvTpe.asInterfaceType
    if (op.interface != interface.typeConstructor) Context.abort(TypeMismatch(op.appliedInterface, interface))

    val (funTpe, capture) = findFunctionTypeFor(op)

    // 1) check arity of explicitly provided type arguments

    if (targs.nonEmpty && targs.size != funTpe.tparams.size)
      Context.abort(s"Wrong number of type arguments, given ${targs.size} but expected ${funTpe.tparams.size}")

    // 2)
    // args present: check prefix against receiver
    (targs zip interface.args).foreach { case (manual, inferred) =>
      matchExpected(inferred, manual, None)
    }

    // args missing: synthesize args from receiver and unification variables (e.g. [Int, String, ?A, ?B])
    def fillInTypeArguments(tparams: List[TypeParam], interfaceArgs: List[ValueType]): List[ValueType] =
      (tparams, interfaceArgs) match {
        // we have an argument, provided by the interface: use it
        case (param :: params, arg :: args) => arg :: fillInTypeArguments(params, args)
        // we don't have an argument, create fresh unification variable
        case (param :: params, Nil) => ValueTypeRef(Context.freshTypeVar(param, call)) :: fillInTypeArguments(params, Nil)
        case (Nil, _) => Nil
      }

    val synthTargs = if targs.nonEmpty then targs else fillInTypeArguments(funTpe.tparams, interface.args)

    // TODO maybe type checking all calls should have a similar structure like above:
    //   1. make up and annotate unification variables, if no type arguments are there
    //   2. type check call with either existing or made up type arguments

    checkCallTo(call, op.name.name, op.vparams, op.bparams, funTpe, synthTargs, vargs, bargs, expected, scope)
  }

  // sorted by the name we report them by, then by where they are declared, so that their order does not depend on hashing
  private def inReportedOrder[S <: TermSymbol](candidates: Iterable[S]): List[S] =
    candidates.toList.sortBy { s => (fullname(s.name), s.decl.span.from) }

  /**
   * Attempts to check a potentially overladed call, not reporting any errors but returning them instead.
   *
   * This is necessary for overload resolution by trying all alternatives.
   *   - if there is multiple without errors: Report ambiguity
   *   - if there is no without errors: report all possible solutions with corresponding errors
   */
  def checkOverloadedFunctionCall(
    call: source.CallLike,
    id: source.IdRef,
    targs: List[ValueType],
    vargs: Many[source.ValueArg],
    bargs: Many[source.Term],
    expected: Option[Expectation]
  )(using Context, Captures): Result[ValueType] = {

    val (scopes, iscope) = id.symbol match {
      // an overloaded call target
      case CallTarget(syms, iscope) => (syms, iscope)
      // already resolved by a previous attempt to typecheck
      case sym: BlockSymbol => (List(Set[TermSymbol](sym)), None)
      case id: ValueSymbol => Context.abort(pp"Cannot call value ${id}")
    }

    // TODO right now unhandled effects (via capability search) influences overload resolution.
    //  examples/neg/see existential_effect_leaks.effekt
    //
    //  We should establish proper shadowing here!
    //
    // Potential Design
    // ----------------
    // We can get rid of the complexity of backtracking by
    // 1) filter out overloads that do not match arity / kind wise
    // 2) check whether there are multiple functions that overlap on their value arguments (raise ambiguity if that is the case)
    // 3) infer the value arguments *once* without expected type.
    //
    // For each (non-empty) scope,
    //   For each candidate in that scope (might require backtracking on the unifier!):
    //   + see whether the value arguments *could* unify with the expected value parameter types
    // - If there are multiple possible candidates -> Ambiguity Error
    // - If there is none: proceed to outer scope
    // - If there is exactly one match, fully typecheck the call with this.
    resolveOverloadedCall(id, scopes) { receiver =>
      checkCallToCandidate(call, receiver, targs, vargs, bargs, expected, iscope)
    }
  }

  def checkCallToCandidate(
    call: source.CallLike,
    receiver: TermSymbol,
    targs: List[ValueType],
    vargs: Many[source.ValueArg],
    bargs: Many[source.Term],
    expected: Option[Expectation],
    scope: Option[scopes.Scope]
  )(using Context, Captures): Result[ValueType] = receiver match {
    // a value is called as `f(…)` calls it
    case value: (ValueSymbol | RefBinder) =>
      val target = new source.IdTarget(source.IdRef(Nil, value.name.name, call.span.synthesized))
      Context.annotateSymbol(target.id, value)
      checkCallOfExpr(call, UnboxInference.unboxCallee(target), targs, vargs, bargs, expected)
    case block: BlockSymbol => checkCallToBlock(call, block, targs, vargs, bargs, expected, scope)
  }

  def checkCallToBlock(
    call: source.CallLike,
    receiver: BlockSymbol,
    targs: List[ValueType],
    vargs: Many[source.ValueArg],
    bargs: Many[source.Term],
    expected: Option[Expectation],
    scope: Option[scopes.Scope]
  )(using Context, Captures): Result[ValueType] = {
    val (funTpe, capture) = findFunctionTypeFor(receiver)
    val (vps, bps) = receiver match {
      case c: Callable  => (c.vparams, c.bparams)
      case _ => (Nil, Nil)
    }
    val Result(tpe, effs) = checkCallTo(call, receiver.name.name, vps, bps, funTpe, targs, vargs, bargs, expected, scope)
    // This is different, compared to method calls:
    usingCapture(capture)
    Result(tpe, effs)
  }

  private def explainMissingMethod(id: source.IdRef, scope: Option[scopes.Scope])(checkCandidate: TermSymbol => Result[ValueType])(using Context, Subdiagnostics): Unit =
    scope.flatMap { s => scopes.endedTerm(id, s) } match {
      case Some(binder) => scopes.noteEnded(binder)
      case None => didYouMeanMethod(id, scope)(checkCandidate)
    }

  /** Helps with `x.f(…)` when nothing named `f` exists: the closest names with a candidate that accepts the call */
  private def didYouMeanMethod(id: source.IdRef, scope: Option[scopes.Scope])(checkCandidate: TermSymbol => Result[ValueType])(using Context, Subdiagnostics): Unit = {
    // some candidate could accept the call: ambiguous and undecided count too, not whether the call resolves
    def accepts(syms: Set[TermSymbol]): Boolean = resolveOverloaded(Iterator(syms.toList))(sym => tryCandidate(checkCandidate(sym))) match {
      case _: Outcome.Failed[?, ?] => false
      case _ => true
    }

    val candidates = scope.toList.flatMap { s => scopes.visibleTerms(Nil, s) }
    val closest = effekt.util.CloseMatches(id.name, candidates) { case (name, _) => name }.filter { case (_, syms) => accepts(syms) }.closest
    suggestion(closest.map { case (name, _) => name }).foreach(help)
  }

  private def candidateType(sym: TermSymbol)(using Context): Type = sym match {
    case x: ValueSymbol => Context.lookup(x)
    case x: RefBinder => TState.extractType(Context.lookup(x)._1)
    case b: BlockSymbol => findFunctionTypeFor(b)._1
  }

  private def resolveOverloadedCall(
    id: source.IdRef,
    scopes: List[Set[? <: TermSymbol]],
    explainMissing: Subdiagnostics ?=> Unit = () // explain a call when no candidate found
  )(check: TermSymbol => Result[ValueType])(using Context): Result[ValueType] = {

    def candidate(sym: TermSymbol, failure: Option[Failure]) =
      Candidate(sym, Try { candidateType(sym) }.toOption, failure, Context.definitionTreeOption(sym))

    resolveOverloaded(scopes.iterator.map(inReportedOrder))(sym => tryCandidate(check(sym))) match {
      case Outcome.Resolved(sym, (tpe, st)) =>
        // use the typer state after this checking pass
        Context.restoreTyperstate(st)
        // reassign symbol of fun to resolved calltarget symbol
        Context.annotateSymbol(id, sym)
        tpe

      case Outcome.Ambiguous(fits) =>
        Context.abort(Context.diagnostic(OverloadResolution(fits.map { sym => candidate(sym, None) }), Severity.Error, Context.spanOf(id)))

      // A candidate whose implicit search was cut off could have worked, so it competes with the successes of its scope
      case Outcome.Undecided(List((sym, Some(failure)))) => Context.abortWith(failure) // specializing for single failure
      case Outcome.Undecided(competitors) => Context.abortWith(OverloadResolution(competitors.map(candidate)))

      case Outcome.Failed(Nil) =>
        Context.abort(pretty"Cannot typecheck call to ${id}. Does a function/method with that name exist?") { explainMissing }

      // exactly one error
      case Outcome.Failed(List((sym, failure))) =>
        Context.abortWith(failure)

      case Outcome.Failed(failed) =>
        // reraise all and abort
        Context.abortWith(OverloadResolution(failed.map { case (sym, failure) => candidate(sym, Some(failure)) }))
    }
  }

  /** Result of trying to align 'got' and 'expected' with matched pairs and mismatches */
  case class Aligned[+A, +B](
    matched: List[(A, B)],  /// got and expected paired up
    extra: List[A],         /// got but not expected
    missing: List[B]        /// expected but not got
  ) {
    def isAligned: Boolean = extra.isEmpty && missing.isEmpty

    def gotCount: Int = matched.size + extra.size
    def expectedCount: Int = matched.size + missing.size
    def delta: Int = extra.size - missing.size // > 0 => too many

  }

  object Aligned {
    extension[A,B](self: Aligned[A, B])
      def fillImplicit[R <: A, C](use: List[C])(by: (Int, C) => Option[R]): (Aligned[A,B], List[R]) = {
        val useActually = use.drop(self.matched.length)
        val definitelyMissing = self.missing.drop(useActually.length)
        val (remaining, impl) = self.missing.zip(useActually).zipWithIndex.partitionMap{ case ((a,c), i) => by(i, c).map((_, a)).toRight(a) }
        (Aligned(self.matched ++ impl, self.extra, remaining ++ definitelyMissing), impl.map { (x, _) => x })
      }
    def apply[A, B](got: List[A], expected: List[B]): Aligned[A, B] = {
      @scala.annotation.tailrec
      def loop(got: List[A], expected: List[B], matched: List[(A, B)]): Aligned[A, B] =
        (got, expected) match {
          case (Nil, Nil) => Aligned(matched.reverse, Nil, Nil)
          case (extra, Nil) => Aligned(matched.reverse, extra, Nil)
          case (Nil, missing) => Aligned(matched.reverse, Nil, missing)
          case (g :: gs, e :: es) => loop(gs, es, (g, e) :: matched)
        }

      loop(got, expected, Nil)
    }
  }

  /**
   * Asserts that number of {type, value, block} arguments is the same as
   *          the number of {type, value, block} parameters.
   * If not, aborts the context with a nice error message.
   * Also tries to add 'did you mean' context for the user on common errors.
   *
   * @param name None if it's a block literal, otherwise the expected name
   */
  private def assertArgsParamsAlign(
     name: Option[String],
     types: Aligned[source.Id | ValueType | source.GenerateImplicitArgs.ImplicitStencil, TypeParam],
     values: Aligned[source.ValueParam | source.ValueArg | source.GenerateImplicitArgs.ImplicitStencil, ValueType],
     blocks: Aligned[source.BlockParam | source.Term | source.GenerateImplicitArgs.ImplicitStencil, BlockType]
   )(using Context): Unit = {

    // Type args are OK iff nothing provided or perfectly aligned
    val typesOk = types.gotCount == 0 || types.isAligned

    def hints(using Subdiagnostics): Unit = {
      // Hint: Tuple vs arg-list confusion (also covers lambda case)
      if (!values.isAligned) {
        // 1. User wrote `case (x, y) => ...` but function expects multiple arguments
        // => Did we match exactly 1 value param with `__arg... ` name, and have multiple args missing
        // HACK: Hardcoded '__arg' to recognize lambda case
        (values.matched, values.extra, values.missing) match {
          case (List((param: source.ValueParam, _)), Nil, _ :: _)
            if param.id.name.startsWith("__arg") =>
            help(pretty"Did you mean to use `(x, y) => ...` instead of `case (x, y) => ...`?")
          case _ => ()
        }

        // 2a. User wrote `(x, y) => ... ` but function expects a single tuple
        // 2b. User wrote `foo(x, y)` but the function expects a single tuple
        // => Multiple extra value args, exactly 1 missing that's a tuple matching the count
        // HACK: Hardcoded "tuple is a type whose name starts with 'Tuple'"
        (values.matched, values.extra, values.missing) match {
          case (List((_, tupleTpe @ ValueTypeApp(TypeConstructor.Record(tupleName, _, _, _), args))), extras, Nil)
            if tupleName.name.startsWith("Tuple") && args.size == 1 + extras.size =>
            name match {
              case None            => help(pretty"Did you mean to use `case (x, y) => ...` to pattern match on the tuple ${tupleTpe}?")
              case Some(givenName) => help(pretty"Did you mean to call ${givenName} with a single tuple argument instead of separate arguments?")
            }
          case _ => ()
        }

        // 3. User wrote `foo((x, y))` (tuple literal) but function expects multiple arguments
        // => Single matched arg that's a Call to a Tuple constructor, with some missing params
        // HACK: Hardcoded "tuple constructor is IdRef to TupleN in effekt namespace"
        (values.matched, values.extra, values.missing) match {
          case (List((arg: source.ValueArg, _)), Nil, missing@(_ :: _)) =>
            (arg.value, name) match {
              case (source.Call(source.IdTarget(source.IdRef(List("effekt"), tupleName, _)), _, tupleArgs, _, _), Some(givenName))
                if tupleName.startsWith("Tuple") && tupleArgs.size == 1 + missing.size =>
                help(pretty"Did you mean to call ${givenName} with ${tupleArgs.size} separate arguments instead of a tuple?")
              case _ => ()
            }
          case _ => ()
        }
      }

      // Hint: Value vs block argument confusion
      if (!values.isAligned && !blocks.isAligned && values.delta + blocks.delta == 0) {
        // If total counts match, but individual do not, it's likely a value vs computation issue
        if (blocks.delta > 0) {
          help(pretty"Did you mean to pass ${pluralized(blocks.delta, "block argument")} as a value? e.g. box it using `box { ... }`")
        } else if (values.delta > 0) {
          help(pretty"Did you mean to pass ${pluralized(values.delta, "value argument")} as a block (computation)?")
        }
      }
    }

    if (!typesOk || !values.isAligned || !blocks.isAligned) {
      def formatArgs(types: Option[Int], values: Option[Int], blocks: Option[Int]): String = {
        val parts = List(
          types.map { pluralized(_, "type argument") },
          values.map { pluralized(_, "value argument") },
          blocks.map { pluralized(_, "block argument") }
        ).flatten

        if (parts.isEmpty) "no arguments" else enumerated(parts, "and")
      }

      val expected = formatArgs(
        Option.when(!typesOk) { types.expectedCount },
        Option.when(!values.isAligned) { values.expectedCount },
        Option.when(!blocks.isAligned) { blocks.expectedCount }
      )
      val got = formatArgs(
        Option.when(!typesOk) { types.gotCount },
        Option.when(!values.isAligned) { values.gotCount },
        Option.when(!blocks.isAligned) { blocks.gotCount }
      )

      Context.abort(pretty"Wrong number of arguments to ${name getOrElse "function"}: expected ${expected}, but got ${got}") { hints }
    }
  }

  def checkCallTo(
    call: source.CallLike,
    name: String,
    knownVParams: List[ValueParam],
    knownBParams: List[BlockParam],
    funTpe: FunctionType,
    targs: List[ValueType],
    vargs: Many[source.ValueArg],
    bargs: Many[source.Term],
    expected: Option[Expectation],
    scope: Option[scopes.Scope]
  )(using Context, Captures): Result[ValueType] = {
    val callsite = currentCapture

    // (0) Check that arg & param counts align
    // implicit arguments are placed in the argument list they extend
    val atargs = Aligned(targs, funTpe.tparams)
    val (avargs, implicitVargs) = Aligned(vargs.unspan, funTpe.vparams)
      .fillImplicit(knownVParams) { (i, p) => source.GenerateImplicitArgs.resolveImplicitValue(p, i, scope, vargs.span) }
    val (abargs, implicitBargs) = Aligned(bargs.unspan, funTpe.bparams.map(_.tpe))
      .fillImplicit(knownBParams) { (i, p) => source.GenerateImplicitArgs.resolveImplicitBlock(p, i, scope, bargs.span) }
    assertArgsParamsAlign(name = Some(name), atargs, avargs, abargs)

    // (1) Instantiate blocktype
    // e.g. `[A, B] (A, A) => B` becomes `(?A, ?A) => ?B`
    val (typeArgs, captArgs, (vps, bps, ret, retEffs)) = Context.instantiateFresh(funTpe)

    // provided type arguments flow into the fresh unification variables (i.e., Int <: ?A)
    if (targs.nonEmpty) (targs zip typeArgs).foreach { case (targ, tvar) => matchExpected(tvar, targ, None) }

    // (2) check return type
    expected.foreach { expected => matchExpected(ret, expected, Some(call)) }

    // Here the effects still can refer to unification variables (e.g., Scan[?T])
    // Keeping them unknown until the call to `provideCapabilities` enables the latter
    // to disambiguate based on the capabilities in scope.
    var effs: InferredEffects = Pure

    val vpnames = knownVParams.map { p => p.name.name }
    (vpnames.map(Some.apply).zipAll(vargs.unspan, None, source.ValueArg.Unnamed(source.UnitLit(source.Span.missing)))) foreach {
      case (Some(expName), source.ValueArg(Some(gotName), _, _)) if expName != gotName =>
        if (vpnames.contains(gotName)) {
          Context.error(s"Unexpected name in named argument: got ${gotName}, but expected ${expName} in this position. " ++
            s"Named arguments must still be in the correct position.")
        } else {
          Context.error(s"Unexpected name in named argument: got ${gotName}, but expected ${expName}.")
        }
      case (None, source.ValueArg(Some(gotName), _, _)) =>
        Context.error(s"Unexpected named argument: got ${gotName}, but function call is not to a known function.")
      case _ => ()
    }

    val instImplicitVargs: mutable.ListBuffer[source.ValueArg] = mutable.ListBuffer.empty
    val instImplicitBargs: mutable.ListBuffer[source.Term] = mutable.ListBuffer.empty
    val (explicitVps, implicitVps) = vps.splitAt(vargs.length)

    (explicitVps zip vargs.unspan) foreach { case (tpe, expr) =>
      val Result(t, eff) = checkExpr(expr.value, Some(Expectation(tpe)))
      effs = effs ++ eff
    }

    // implicit arguments work like normal ones, except that we first have to instantiate them,
    // and later annotate them to be inserted
    (implicitVps zip implicitVargs).zipWithIndex foreach { case ((tpe, expr), ii) =>
      val inst = source.GenerateImplicitArgs.instantiateImplicitValue(expr, tpe, vargs.span)
      instImplicitVargs.append(inst)
      val Result(t, eff) = source.GenerateImplicitArgs.recursionGuard(expr, "value argument", vargs.length + ii, inst, tpe) {
        checkExpr(inst.value, Some(Expectation(tpe)))
      }
      effs = effs ++ eff
    }

    val (explicitBps, implicitBps) = bps.splitAt(bargs.length)
    val (explicitCaptArgs, implicitCaptArgs) = captArgs.splitAt(bargs.length)

    (explicitBps zip (bargs.unspan zip explicitCaptArgs)) foreach { case (tpe, (expr, capt)) =>
      flowsInto(capt, callsite)
      // capture of block <: ?C
      flowingInto(capt) {
        val Result(t, eff) = checkExprAsBlock(expr, Some(tpe))
        effs = effs ++ eff
      }
    }

    // implicit arguments work like normal ones, except that we first have to instantiate them,
    // and...
    (implicitBps zip (implicitBargs zip implicitCaptArgs)).zipWithIndex foreach { case ((tpe, (expr, capt)), ii) =>
      flowsInto(capt, callsite)
      // capture of block <: ?C
      flowingInto(capt) {
        val inst = source.GenerateImplicitArgs.instantiateImplicitBlock(expr, tpe, bargs.span)
        instImplicitBargs.append(inst)
        val Result(t, eff) = source.GenerateImplicitArgs.recursionGuard(expr, "block argument", bargs.length + ii, inst, tpe){
          checkExprAsBlock(inst, Some(tpe))
        }
        effs = effs ++ eff
      }
    }

    // ... annotate them to be inserted by [[ExplicitCapabilites]]
    Context.annotateImplicits(call, instImplicitVargs.toList, instImplicitBargs.toList)

    // annotate call node with inferred type arguments
    Context.annotateTypeArgs(call, typeArgs)

    // Annotate the call target tree with the additional capabilities
    // The canonical ordering of capabilities is defined by the ordering of the definition site,
    // not the callsite, so we need to be careful to not use `distinct` on `retEffs`
    // since this might conflate State[A] and State[B] after A -> Int, B -> Int.
    val capabilities = Context.provideCapabilities(call, retEffs.map(Context.unification.apply))

    val captParams = captArgs.drop(bargs.size + implicitBargs.size)
    (captParams zip capabilities) foreach { case (param, cap) =>
      flowsInto(CaptureSet(cap.capture), param)
    }
    usingCapture(CaptureSet(capabilities.map(_.capture)))

    Result(ret, effs ++ InferredEffects(capabilities))
  }

  // the result of `f` and the typer state after it; the state before is restored either way
  def tryCandidate[R](f: => R)(using Context): Either[Failure, (R, TyperState)] = {
    val stateBefore = Context.backupTyperstate()
    try {
      Try {
        val result = f
        val state = Context.backupTyperstate()
        (result, state)
      }
    } finally { Context.restoreTyperstate(stateBefore) }
  }

  def iterativeDeepening[R](start: Int, max: Int)(f: Int => R)(shouldDeepen: util.messages.Diagnostic => Boolean)(using Context): R = {
    @tailrec
    def go(d: Int): R = {
      val oldTyperstate = Context.backupTyperstate()
      try {
        f(d)
      } catch {
        case e: util.messages.FatalPhaseError if shouldDeepen(e.message) && d < max =>
          Context.restoreTyperstate(oldTyperstate)
          go(d + 1)
      }
    }
    go(start)
  }



  //</editor-fold>

  //<editor-fold desc="Helpers to register subcapturing constraints">

  /**
   * The current capture / region / scope for which we collect constraints.
   *
   * Functions [[usingCapture]] and [[usingCaptureWithout]] implicitly look
   * up this scope and have their arguments flow into the current Capture.
   *
   * Function [[flowingInto]] sets the current capture.
   *
   * Example illustrating the interaction:
   *
   * {{{
   *   val inferredCapture: Captures = ???
   *   flowingInto(inferredCapture) {
   *     // inferredCapture is now the current capture
   *     assert(currentCapture == inferredCapture)
   *
   *     // other flows into inferredCapture (i.e. other <: inferredCapture)
   *     usingCapture(other)
   *   }
   * }}}
   */
  def currentCapture(using current: Captures): Captures = current

  /**
   * Sets the [[currentCapture]] in a given scope.
   */
  def flowingInto[T](c: Captures)(prog: Captures ?=> T): T = prog(using c)

  /**
   * Requires that [[c]] is included in the [[currentCapture]] (i.e. [[c]] <: [[currentCapture]])
   */
  def usingCapture(c: Captures)(using C: Context, current: Captures): Unit =
    C.requireSubregion(c, current)

  /**
   * Requires that [[c]] - [[filter]] is included in the [[currentCapture]] (i.e. ([[c]] - [[filter]]) <: [[currentCapture]])
   */
  def usingCaptureWithout(c: Captures)(filter: List[Capture])(using C: Context, current: Captures): Unit =
    flowsIntoWithout(c, current)(filter)

  /**
   * Requires that [[from]] is included in [[to]] (i.e. [[from]] <: [[to]])
   */
  def flowsInto(from: Captures, to: Captures)(using C: Context): Unit =
    C.requireSubregion(from, to)

  /**
   * Requires that [[from]] - [[filter]] is included in the [[to]] (i.e. ([[from]] - [[filter]]) <: [[to]])
   */
  def flowsIntoWithout(from: Captures, to: Captures)(filter: List[Capture])(using C: Context): Unit =
    C.requireSubregionWithout(from, to, filter)

  //</editor-fold>

  //<editor-fold desc="Other helpers and Extension Methods">
  def matchDeclared(got: BlockType, declared: BlockType, param: source.Param)(using Context): Unit =
    Context.at(param) {
      Context.requireSubtype(got, declared,
        ErrorContext.Declaration(param, Context.unification(declared), Context.unification(got)))
    }
  def matchDeclared(got: ValueType, declared: ValueType, param: source.Param)(using Context): Unit =
    Context.at(param) {
      Context.requireSubtype(got, declared,
        ErrorContext.Declaration(param, Context.unification(declared), Context.unification(got)))
    }

  def matchPattern(scrutinee: ValueType, patternTpe: ValueType, pattern: source.MatchPattern)(using Context): Unit =
    Context.requireSubtype(scrutinee, patternTpe, ErrorContext.PatternMatch(scrutinee, patternTpe, pattern))

  def matchExpected(got: ValueType, expected: ValueType, coercible: Option[source.Tree])(using Context): Unit =
    matchExpected(got, Expectation(expected), coercible)

  def matchExpected(got: ValueType, expected: Expectation, coercible: Option[source.Tree])(using Context): Unit =
    val (gotNow, expectedNow) = (Context.unification(got), Context.unification(expected.tpe))
    val coerce = coercible.map(t => c => Context.coerce(t, c))
    val because = expected.because.map { // substitute into the reason if there is one
      case ErrorContext.Because.HandlerClauseResult(resume, handled) => ErrorContext.Because.HandlerClauseResult(Context.unification(resume), handled)
    }
    Context.requireSubtype(got, expected.tpe, ErrorContext.Expected(gotNow, expectedNow, Context.focus, coerce, because))

  /**
   * Computes the join of all types, only called to merge the different arms of if and match
   */
  def join(expected: Option[Expectation], arms: List[(ValueType, ErrorContext.Arm)])(using Context): ValueType =
    val result = arms match {
      case Nil => expected.map(_.tpe).getOrElse(TBottom) // TODO actually this type is arbitrary, not bottom!
      case first :: rest =>
        // the arm named for the types merged so far is the first one that is not `Nothing`
        val (merged, _) = rest.foldLeft[(ValueType, ErrorContext.Arm)](first) { case ((t1, arm1), (t2, arm2)) =>
          val t = Context.mergeValueTypes(t1, t2, ErrorContext.MergeTypes(Context.unification(t1), Context.unification(t2), arm1, arm2))
          (t, if (t1 == TBottom) arm2 else arm1)
        }
        merged
    }
    // check again to insert coercions
    // TODO this duplicates errors
    arms.foreach { case (tpe, arm) =>
      Context.requireSubtype(tpe, result, ErrorContext.Expected(tpe, result, arm.tree.getOrElse(Context.focus),
        arm.tree.map { t => c => Context.coerce(t, c) }))
    }
    result

  def matchExpected(got: BlockType, expected: BlockType)(using Context): Unit =
    Context.requireSubtype(got, expected,
      ErrorContext.Expected(Context.unification(got), Context.unification(expected), Context.focus, None))

  extension (expr: Term) {
    def checkAgainst(tpe: ValueType)(using Context, Captures): Result[ValueType] =
      checkExpr(expr, Some(Expectation(tpe)))
  }

  extension (stmt: Stmt) {
    def checkAgainst(tpe: ValueType)(using Context, Captures): Result[ValueType] =
      checkStmt(stmt, Some(Expectation(tpe)))
  }

  /**
   * Combinators that also store the computed type for a tree in the TypesDB
   */
  def checkAgainst[T <: Tree](t: T, expected: Option[Expectation])(f: T => Result[ValueType])(using Context, Captures): Result[ValueType] =
    Context.at(t) {
      val Result(got, effs) = f(t)
      wellformed(got)
      wellformed(effs.toEffects)
      expected foreach { matchExpected(got, _, Some(t)) }
      Context.annotateInferredType(t, got)
      Context.annotateInferredEffects(t, effs.toEffects)
      Result(got, effs)
    }

  def checkWellformedness[T <: Tree](t: T)(f: T => Result[BlockType])(using Context, Captures): Result[BlockType] =
    Context.at(t) {
      val Result(got, effs) = f(t)
      wellformed(got)
      wellformed(effs.toEffects)
      Context.annotateInferredType(t, got)
      Context.annotateInferredEffects(t, effs.toEffects)
      Result(got, effs)
    }
  //</editor-fold>

}

/**
 * Instances of this class represent an immutable backup of the typer state
 */
private[typer] case class TyperState(annotations: Annotations, unification: UnificationState, capabilityScope: CapabilityScope)

trait TyperOps extends ContextOps { self: Context =>


  /**
   * Local annotations database, only used by Typer
   *
   * It is used to (1) model the typing context, (2) collect information
   * used for elaboration (i.e., capabilities), and (3) gather inferred
   * types for LSP support.
   *
   * (1) "Typing Context"
   * --------------------
   * Since symbols are unique, we can use mutable state instead of reader.
   * Typer uses local annotations that are immutable and can be backtracked.
   *
   * The "Typing Context" consists of:
   * - typing context for value types [[Annotations.ValueType]]
   * - typing context for block types [[Annotations.BlockType]]
   * - modalities on typing context for block symbol [[Annotations.Captures]]
   *
   * (2) Elaboration Info
   * --------------------
   * - [[Annotations.CapabilityReceiver]]
   * - [[Annotations.CapabilityArguments]]
   * - [[Annotations.BoundCapabilities]]
   * - [[Annotations.TypeArguments]]
   * - [[Annotations.ShouldCoerce]]
   *
   * (3) Inferred Information for LSP
   * --------------------------------
   * We first store the inferred types here, before substituting and committing to the
   * global DB, later.
   * - [[Annotations.InferredValueType]]
   * - [[Annotations.InferredBlockType]]
   * - [[Annotations.InferredEffect]]
   */
  private [typer] var annotations: Annotations = Annotations.empty

  //<editor-fold desc="(0) Recovery">

  // the toplevel definitions that failed so far
  private var failed: Set[Symbol] = Set.empty

  /**
   * Checks a toplevel definition on its own, so that the others can still be checked if it fails.
   *
   * What was inferred before the failure is only kept for the IDE: the others start from the typer state before.
   */
  private[typer] def recovering(d: source.Def)(check: => Unit): Unit = {
    val before = backupTyperstate()
    try { check } catch {
      case FatalPhaseError(msg) =>
        if (!msg.reason.isCascade) report(msg)
        commitTypeAnnotations()
        restoreTyperstate(before)
        symbolOption(d.id).foreach { sym =>
          failed += sym
          solveCapture(sym)
        }
    }
  }

  // usually solved when leaving the scope of the definition, but checking a failed one does not get there
  private def solveCapture(s: Symbol): Unit = s match {
    case s: BlockSymbol => annotations.get(Annotations.Captures, s) match {
      case Some(capt: CaptUnificationVar) => forceSolve(List(capt))
      case _ => ()
    }
    case _ => ()
  }

  private def noTypeFor(s: Symbol)(otherwise: => Nothing): Nothing =
    if (failed contains s) abort(UnavailableType(s)) else otherwise

  //</editor-fold>

  //<editor-fold desc="(1) Unification">

  /**
   * The unification engine, keeping track of constraints and the current unification scope
   *
   * Contains mutable variables. The methods [[unification.backup()]] and [[unification.restore()]]
   * allow to save a copy of the current state.
   */

  // opens a fresh unification scope
  private[typer] def withUnificationScope[T](additional: List[CaptUnificationVar])(block: => T): T = {
    this.enterScope()
    val res = block
    this.leaveScope(additional)
    res
  }
  private[typer] def withUnificationScope[T](block: => T): T = withUnificationScope(Nil)(block)

  //</editor-fold>

  //<editor-fold desc="(2) Capability Passing">

  private [typer] var capabilityScope: CapabilityScope = GlobalCapabilityScope

  private [typer] def bindingCapabilities[R](binder: source.Tree, caps: List[symbols.BlockParam])(f: => R): R = {
    bindCapabilities(binder, caps)
    capabilityScope = BindSome(binder, caps, capabilityScope)
    val result = f
    capabilityScope = capabilityScope.parent
    result
  }

  private [typer] def isMain(sym: TermSymbol): Boolean = findMain(module).contains(sym)

  private [typer] def bindCapabilities[R](binder: source.Tree, caps: List[symbols.BlockParam]): Unit =
    annotations.update(Annotations.BoundCapabilities, binder, caps)

  private [typer] def bindingAllCapabilities[R](binder: source.Tree)(f: => R): R = {
    capabilityScope = BindAll(binder, Nil, capabilityScope)
    val result = f
    capabilityScope = capabilityScope.parent
    result
  }

  /**
   * Has the potential side-effect of creating a fresh capability. Also see [[CapabilityScope.capabilityFor]]
   */
  private [typer] def capabilityFor(tpe: InterfaceType): symbols.BlockParam =
    val cap = capabilityScope.capabilityFor(tpe)
    annotations.update(Annotations.Captures, cap, CaptureSet(cap.capture))
    cap

  // the type of a capability as it is known right now
  private [typer] def capabilityType(cap: symbols.BlockParam): InterfaceType =
    unification(cap.tpe.getOrElse { INTERNAL_ERROR("Capability type needs to be known.") }.asInterfaceType)

  // why `tpe` cannot be the type of `cap`, if it cannot (uses overloading via `Try`)
  private [typer] def tryCapability(tpe: InterfaceType, cap: symbols.BlockParam): Option[util.messages.Failure] =
    val before = backupUnification()
    try { Try { unifyCapability(tpe, cap) }.left.toOption } finally { restoreUnification(before) }

  private [typer] def unifyCapability(tpe: InterfaceType, cap: symbols.BlockParam): Unit =
    requireSubtype(tpe, capabilityType(cap), ErrorContext.Expected(unification(tpe), capabilityType(cap), focus, None))

  def requireConcrete(eff: InterfaceType, ctx: ErrorContext): Unit =
    assertConcreteEffect(unification(eff))

  private [typer] def freshCapabilityFor(tpe: InterfaceType): symbols.BlockParam =
    freshCapabilityFor(tpe, CaptureParam(tpe.name))

  private [typer] def freshCapabilityFor(tpe: InterfaceType, capt: Capture): symbols.BlockParam =
    val param: BlockParam = BlockParam(tpe.name, Some(tpe), capt, isImplicit = false, NoSource)
    // TODO FIXME -- generated capabilities need to be ignored in LSP!
      //     {
      //      override def synthetic = true
      //    }
    bind(param, tpe)
    bind(param, CaptureSet(capt))
    param

  private [typer] def provideCapabilities(call: source.CallLike, effs: List[InterfaceType]): List[BlockParam] =
    val caps = effs.map(capabilityFor)
    annotations.update(Annotations.CapabilityArguments, call, caps)
    caps

  private [typer] def capabilityReceiver(call: source.Do, eff: InterfaceType): BlockParam =
    val cap = capabilityFor(eff)
    annotations.update(Annotations.CapabilityReceiver, call, cap)
    cap

  //</editor-fold>

  //<editor-fold desc="(3) Typing Context">

  // first tries to find the type in the local typing context
  // if not found, it tries the global DB, since it might be a symbol of an already checked dependency
  private[typer] def lookup(s: ValueSymbol) =
    annotations.get(Annotations.ValueType, s).orElse(valueTypeOption(s)).getOrElse {
      noTypeFor(s) { panic(pretty"Cannot find value type for ${s}") }
    }

  private[typer] def lookup(s: BlockSymbol) = (lookupBlockType(s), lookupCapture(s))

  private[typer] def lookupFunctionType(s: BlockSymbol): FunctionType =
    annotations.get(Annotations.BlockType, s)
     .map {
       case f: FunctionType => unification(f) // here we apply the substitutions known so far.
       case tpe => abort(pretty"Expected function type, but got ${tpe}.")
     }
     .orElse(functionTypeOption(s))
     .getOrElse {
       if (s.name.name == "resume")
        abort(pretty"Cannot find `resume`.") {
          help(pretty"Maybe you are trying to resume inside of an object literal and not as part of `try { ... } with ...`?")
        }
       else noTypeFor(s) {
        abort(pretty"Cannot find type for ${s.name} -- forward uses and recursive functions need annotated return types.")
       }
     }

  private[typer] def lookupBlockType(s: BlockSymbol): BlockType =
    annotations.get(Annotations.BlockType, s).orElse(blockTypeOption(s)).getOrElse {
      noTypeFor(s) { abort(pretty"Cannot find type for ${s.name}.") }
    }

  private[typer] def lookupCapture(s: BlockSymbol) =
    annotations.get(Annotations.Captures, s).orElse(captureOfOption(s)).getOrElse {
      s match {
        case b: TrackedParam => CaptureSet(b.capture)
        case _ => noTypeFor(s) { panic(pretty"Shouldn't happen: we do not have a capture for ${s}, yet.") }
      }
    }

  private[typer] def annotateSymbol(id: source.IdRef, sym: symbols.Symbol) =
    annotations.update(Annotations.Symbol, id, sym)

  override def symbolOption(id: source.Id): Option[Symbol] =
    Context.annotations.get(Annotations.Symbol, id).orElse { super.symbolOption(id) }

  private[typer] def bind(s: ValueSymbol, tpe: ValueType): Unit =
    annotations.update(Annotations.ValueType, s, tpe)

  private[typer] def bind(s: BlockSymbol, tpe: BlockType, capt: Captures): Unit = { bind(s, tpe); bind(s, capt) }

  private[typer] def bind(s: BlockSymbol, tpe: BlockType): Unit =
    annotations.update(Annotations.BlockType, s, tpe)

  private[typer] def bind(s: BlockSymbol, capt: Captures): Unit =
    annotations.update(Annotations.Captures, s, capt)

  private[typer] def bind(bs: Map[Symbol, ValueType]): Unit =
    bs foreach {
      case (v: ValueSymbol, t: ValueType) => bind(v, t)
      case (sym, other) => panic(pretty"Internal Error: wrong combination of symbols and types: ${sym}:${other}")
    }

  private[typer] def bind(p: ValueParam): Unit = p match {
    case s @ ValueParam(name, Some(tpe), isImplicit, _) => bind(s, tpe)
    case s => panic(pretty"Internal Error: Cannot add $s to typing context.")
  }

  private[typer] def bind(p: TrackedParam): Unit = p match {
    case s @ BlockParam(name, tpe, capt, isImplicit, _) => bind(s, tpe.get, CaptureSet(capt))
    case s @ ExternResource(name, tpe, capt, _) => bind(s, tpe, CaptureSet(capt))
    case s @ VarBinder(name, tpe, capt, _) => bind(s, CaptureSet(capt))
  }

  //</editor-fold>

  //<editor-fold desc="(4) Coercions">

  private[typer] def coerce(t: Tree, coercion: Coercion): Unit =
    annotations.update(Annotations.ShouldCoerce, t, coercion)

  //</editor-fold>


  //<editor-fold desc="(5) Inferred Information for LSP">

  private[typer] def annotateInferredType(t: Tree, e: ValueType) =
    annotations.update(Annotations.InferredValueType, t, e)

  private[typer] def annotateInferredType(t: Tree, e: BlockType) =
    annotations.update(Annotations.InferredBlockType, t, e)

  private[typer] def annotateInferredEffects(t: Tree, e: Effects) =
    annotations.update(Annotations.InferredEffect, t, e)

  private[typer] def annotateTypeArgs(call: source.CallLike, targs: List[symbols.ValueType]): Unit = {
    // apply what we know before saving
    annotations.update(Annotations.TypeArguments, call, targs map this.unification)
  }

  private[typer] def annotateImplicits(call: source.CallLike,
                                       vargs: List[source.ValueArg],
                                       bargs: List[source.Term]): Unit = {
    annotations.update(Annotations.ImplicitValueArguments, call, vargs)
    annotations.update(Annotations.ImplicitBlockArguments, call, bargs)
  }


  private[typer] def annotatedTypeArgs(call: source.CallLike): List[symbols.ValueType] = {
    annotations.apply(Annotations.TypeArguments, call)
  }

  //</editor-fold>

  //<editor-fold desc="(6) Managing Typer State">

  private[typer] def initTyperstate(): Unit = {
    annotations = Annotations.empty
    capabilityScope = GlobalCapabilityScope
    failed = Set.empty
    this.init()
  }

  private[typer] def backupTyperstate(): TyperState =
    TyperState(annotations.copy, this.backupUnification(), capabilityScope.copy)

  private[typer] def restoreTyperstate(st: TyperState): Unit = {
    annotations = st.annotations.copy
    this.restoreUnification(st.unification)
    capabilityScope = st.capabilityScope.copy
  }

  private[typer] def commitTypeAnnotations(): Unit = {
    val subst = this.substitution

    // Since (in comparison to System C) we now have type directed overload resolution again,
    // we need to make sure the typing context and all the annotations are backtrackable.
    // This can be achieved by going back to local `annotations` which are easily backtrackable.
    // In the end, we need to postprocess the annotations; see draft below...
    annotations.updateAndCommit(Annotations.ValueType) { case (t, tpe) => subst.substitute(tpe) }
    annotations.updateAndCommit(Annotations.BlockType) { case (t, tpe) => subst.substitute(tpe) }
    annotations.updateAndCommit(Annotations.Captures) { case (t, capt) => subst.substitute(capt) }
    annotations.updateAndCommit(Annotations.ShouldCoerce) { case (t, coercion) => coercion }

    // Update and write out all inferred types and captures for LSP support
    // This info is currently also used by Transformer!
    annotations.updateAndCommit(Annotations.InferredValueType) { case (t, tpe) => subst.substitute(tpe) }
    annotations.updateAndCommit(Annotations.InferredBlockType) { case (t, tpe) => subst.substitute(tpe) }
    annotations.updateAndCommit(Annotations.InferredEffect) { case (t, effs) => subst.substitute(effs) }

    annotations.updateAndCommit(Annotations.TypeArguments) { case (t, targs) => targs map subst.substitute }
    annotations.updateAndCommit(Annotations.ImplicitValueArguments) { case (t, ivargs) => ivargs }
    annotations.updateAndCommit(Annotations.ImplicitBlockArguments) { case (t, ibargs) => ibargs }

    annotations.updateAndCommit(Annotations.BoundCapabilities) { case (t, caps) => caps }
    annotations.updateAndCommit(Annotations.CapabilityArguments) { case (t, caps) => caps }
    annotations.updateAndCommit(Annotations.CapabilityReceiver) { case (t, caps) => caps }

    annotations.updateAndCommit(Annotations.Symbol) { case (t, sym) => sym }
  }

  //</editor-fold>
}
