package effekt
package generator
package js

import effekt.context.Context
import effekt.context.assertions.*
import effekt.cps.*
import effekt.core.{Declaration, DeclarationContext, Id}
import effekt.cps.Variables.{all, free}
import effekt.cps.substitutions.Substitution
import effekt.util.UByte

import scala.collection.mutable

object TransformerCps extends Transformer {

  // Defined in effekt_runtime.js
  // ---------------------------
  val RUN_TOPLEVEL = Variable(JSName("RUN_TOPLEVEL"))
  val RESET = Variable(JSName("RESET"))
  val SHIFT = Variable(JSName("SHIFT"))
  val RESUME = Variable(JSName("RESUME"))
  val THUNK = Variable(JSName("THUNK"))
  val DEALLOC = Variable(JSName("DEALLOC"))
  val TRAMPOLINE = Variable(JSName("TRAMPOLINE"))
  val VAR = Variable(JSName("VAR"))
  val REGION = Variable(JSName("REGION"))

  class RecursiveUsage(var jumped: Boolean)
  case class RecursiveDefInfo(id: Id, label: Id, vparams: List[Id], bparams: List[Id], ks: Id, k: Id, used: RecursiveUsage)
  case class ContinuationInfo(k: Id, vparams: List[Id], ks: Id)

  case class TransformerContext(
    requiresThunk: Boolean,
    // definitions of externs (used to inline them)
    externs: Map[Id, cps.Extern.Def],
    // the innermost (in direct style) enclosing functions (used to rewrite a definition to a loop)
    recursive: Option[RecursiveDefInfo],
    // the direct-style continuation, if available (used in case cps.Stmt.LetCont)
    directStyle: Option[ContinuationInfo],
    // keep track of the function scope we are in to correctly backup function parameters which are used in nested definitions
    // see `Stmt.Letdef` case
    scope: List[(Id, cps.Block)],
    // the current direct-style metacontinuation
    metacont: Option[Id],
    // the original declaration context (used to compile pattern matching)
    declarations: DeclarationContext,
    // the arities of resets in this module (used to generate their return continuations)
    resets: collection.mutable.Set[Int],
    // the usual compiler context
    errors: Context
  )
  implicit def autoContext(using C: TransformerContext): Context = C.errors


  /**
   * Entrypoint used by the compiler to compile whole programs
   */
  def compile(input: cps.ModuleDecl, coreModule: core.ModuleDecl, mainSymbol: symbols.TermSymbol)(using Context): js.Module =
    val exports = List(js.Export(JSName("main"), js.Lambda(Nil,
      js.Return(Call(RUN_TOPLEVEL, nameRef(mainSymbol))))))

    given DeclarationContext = new DeclarationContext(coreModule.declarations, coreModule.externs)
    toJS(input, exports)

  def toJS(module: cps.ModuleDecl, exports: List[js.Export])(using D: DeclarationContext, C: Context): js.Module =
    module match {
      case cps.ModuleDecl(path, includes, declarations, externs, definitions, _) =>
        given ctx: TransformerContext(
          false,
          externs.collect { case d: Extern.Def => (d.id, d) }.toMap,
          None,
          None,
          Nil,
          None,
          D, collection.mutable.Set.empty, C)

        val name      = JSName(jsModuleName(module.path))
        val jsExterns = module.externs.filterNot(canInline).map(toJS)
        val jsDecls   = module.declarations.flatMap(toJS)
        val stmts     = module.definitions.map(toJS)

        js.Module(name, Nil, exports, jsDecls ++ jsExterns ++ returns ++ stmts)
    }

  def compileLSP(input: cps.ModuleDecl, coreModule: core.ModuleDecl)(using C: Context): List[js.Stmt] =
    val D = new DeclarationContext(coreModule.declarations, coreModule.externs)
    given TransformerContext(
          false,
          input.externs.collect { case d: Extern.Def => (d.id, d) }.toMap,
          None,
          None,
          Nil,
          None,
          D, collection.mutable.Set.empty, C)

    val stmts = input.definitions.map(toJS)
    returns ++ stmts


  def toJS(d: cps.ToplevelDefinition)(using ctx: TransformerContext): js.Stmt = d match {
    case cps.ToplevelDefinition.Def(id, block) =>
      given TransformerContext = ctx.copy(scope = List(id -> block))
      js.Const(nameDef(id), requiringThunk { toJS(id, block) })
    case cps.ToplevelDefinition.Val(id, ks, k, binding) =>
      js.Const(nameDef(id), Call(RUN_TOPLEVEL, js.Lambda(List(nameDef(ks), nameDef(k)), toJS(binding).stmts)))
    case cps.ToplevelDefinition.Let(id, binding) =>
      js.Const(nameDef(id), toJS(binding))
  }

  def toJSParam(id: Id): JSName = nameDef(id)

  def toJS(e: cps.Extern)(using C: TransformerContext): js.Stmt = e match {
    case cps.Extern.Def(id, vps, bps, true, body) =>
      body match {
        case ExternBody.StringExternBody(_, contents) =>
          val ks = freshName("ks_")
          val k = freshName("k_")
          js.Function(nameDef(id), (vps ++ bps).map(toJSParam) ++ List(ks, k),
            List(js.Return(js.Call(toJS(contents), List(js.Variable(ks), js.Variable(k))))))
        case ExternBody.Unsupported(missing) =>
          missing.report(C.errors.compiler.supportedFeatureFlags)
          js.Function(nameDef(id), (vps ++ bps) map toJSParam, List(js.Return($effekt.call("unreachable"))))
      }


    case cps.Extern.Def(id, vps, bps, false, body) =>
      body match {
        case ExternBody.StringExternBody(_, contents) =>
          js.Function(nameDef(id), (vps ++ bps) map toJSParam, List(js.Return(toJS(contents))))
        case ExternBody.Unsupported(missing) =>
          missing.report(C.errors.compiler.supportedFeatureFlags)
          js.Function(nameDef(id), (vps ++ bps) map toJSParam, List(js.Return($effekt.call("unreachable"))))
      }

    case cps.Extern.Data(id, tps, ExternBody.StringExternBody(_, body)) =>
      val ttps = tps match {
        case Nil => ""
        case tps => tps.map { x => x.show }.mkString("[", ", ", "]")
      }
      js.RawStmt(s"// extern type ${id.show}${ttps} = ${body.fill(identity)}")

    case cps.Extern.Data(id, tps, ExternBody.Unsupported(missing)) =>
      js.RawStmt(s"// unsupported extern type ${id.show}: ${missing.explanation(C.errors.compiler.supportedFeatureFlags)}")

    case cps.Extern.Interface(id, tps, ExternBody.StringExternBody(_, body)) =>
      val ttps = tps match {
        case Nil => ""
        case tps => tps.map { x => x.show }.mkString("[", ", ", "]")
      }
      js.RawStmt(s"// extern interface ${id.show}${ttps} = ${body.fill(identity)}")

    case cps.Extern.Interface(id, tps, ExternBody.Unsupported(missing)) =>
      js.RawStmt(s"// unsupported extern interface ${id.show}: ${missing.explanation(C.errors.compiler.supportedFeatureFlags)}")

    case cps.Extern.Include(ff, contents) =>
      js.RawStmt(contents)
  }

  def toJS(t: Template[Expr])(using TransformerContext): js.Expr =
    js.RawExpr(t.strings, t.args.map(toJS))

  def toJS(d: core.Declaration): List[js.Stmt] = d match {
    case core.Data(did, tparams, ctors) =>
      ctors.zipWithIndex.flatMap { case (ctor, index) =>
        val cls = generateConstructor(ctor, index)
        if ctor.fields.isEmpty then List(cls, js.Const(instanceName(ctor.id), js.New(nameRef(ctor.id), Nil)))
        else List(cls)
      }

    // interfaces are structurally typed at the moment, no need to generate anything.
    case core.Interface(id, tparams, operations) =>
      Nil
  }

  def toJS(id: Id, b: cps.Block)(using TransformerContext): js.Expr = b match {
    case cps.Block.BlockLit(vparams, bparams, ks, k, body) => maybeToLoop(id, vparams, bparams, ks, k, body)
    case other => toJS(other)
  }

  def maybeToLoop(id: Id, vparams: List[Id], bparams: List[Id], ks: Id, k: Id, body: Stmt)(using TransformerContext) =
    val used = new RecursiveUsage(false)
    val label = Id(id)

    val translatedBody = toJS(body)(using recursive(id, vparams, bparams, ks, k, label, used)).stmts

    if used.jumped then
      js.Lambda(vparams.map(nameDef) ++ bparams.map(nameDef) ++ List(nameDef(ks), nameDef(k)),
        List(js.While(RawExpr("true"), translatedBody, Some(uniqueName(label)))))
    else
      js.Lambda(vparams.map(nameDef) ++ bparams.map(nameDef) ++ List(nameDef(ks), nameDef(k)),
        translatedBody)

  def toJS(b: cps.Block)(using TransformerContext): js.Expr = b match {
    case cps.BlockVar(v)  => nameRef(v)
    case cps.Unbox(e)     => toJS(e)
    case cps.New(handler) => toJS(handler)

    case cps.BlockLit(vps, bps, ks, k, body) =>
      js.Lambda(vps.map(nameDef) ++ bps.map(nameDef) ++ List(nameDef(ks), nameDef(k)), toJS(body).stmts)
  }

  def argumentToJS(b: cps.Block)(using TransformerContext): js.Expr = b match {
    case cps.BlockLit(vps, bps, ks, k, body) => toJS(b)(using nonrecursive(ks))
    case other => toJS(b)
  }

  def toJS(handler: cps.Implementation)(using TransformerContext): js.Expr = handler match {
    case cps.Implementation(interface, operations) =>
      js.Object(operations.map {
        case cps.Operation(id, vps, bps, ks, k, body) =>
          nameDef(id) -> js.Lambda(vps.map(nameDef) ++ bps.map(nameDef) ++ List(nameDef(ks), nameDef(k)), toJS(body)(using nonrecursive(ks)).stmts)
      })
  }

  def toJS(ks: cps.MetaCont)(using T: TransformerContext): js.Expr = nameRef(ks.id)

  def toJS(k: cps.Cont)(using T: TransformerContext): js.Expr = k match {
    case Cont.ContVar(id) =>
      nameRef(id)
    case Cont.ContLam(results, ks, body) =>
      js.Lambda(results.map(nameDef) :+ nameDef(ks), toJS(body)(using nonrecursive(ks)).stmts)
    case Cont.Abort => js.Undefined
  }

  def toJS(e: cps.Expr)(using D: TransformerContext): js.Expr = e match {
    case Expr.ValueVar(id)           => nameRef(id)
    case Expr.Literal((), core.Type.TUnit)            => $effekt.field("unit")
    case Expr.Literal(s: String, core.Type.TString)     => JsString(escape(s))
    case Expr.Literal(b: Byte, core.Type.TByte)       => js.RawExpr(UByte.unsafeFromByte(b).toHexString)
    case literal: Expr.Literal       => js.RawExpr(literal.value.toString) // TODO This should match on the type...
    case Expr.PureApp(id, vargs)     => inlineExtern(id, vargs)
    case Expr.Make(data, tag, Nil) => js.Variable(instanceName(tag))
    case Expr.Make(data, tag, vargs) => js.New(nameRef(tag), vargs map toJS)
    case Expr.Box(b)                 => argumentToJS(b)
  }

  def toJS(s: cps.Stmt)(using D: TransformerContext): Binding[List[js.Stmt]] = s match {

    case stmt if freeInBoxes(stmt).exists(isParameter) =>
      Binding { k =>
        val stmts = mutable.ListBuffer.empty[js.Stmt]
        val substStmt = substitutions.substitute(stmt)(using backupParameters(freeInBoxes(stmt), stmts))
        stmts.toList ++ toJS(substStmt).run(k)
      }

    case cps.Stmt.LetDef(id, block, body) =>
      Binding { k =>
        val stmts = mutable.ListBuffer.empty[js.Stmt]
        val substBlock = substitutions.substitute(block)(using backupParameters(Variables.free(block), stmts))
        val ctx = D.copy(scope = (id -> substBlock) :: D.scope)
        stmts.append(js.Const(nameDef(id), requiringThunk { toJS(id, substBlock)(using ctx) }))
        stmts.appendAll(toJS(body).run(k))
        stmts.toList
      }

    case cps.Stmt.If(cond, thn, els) =>
      pure(js.If(toJS(cond), toJS(thn).block, toJS(els).block) :: Nil)

    case cps.Stmt.LetExpr(id, binding, body) =>
      Binding { k =>
        js.Const(nameDef(id), toJS(binding)) :: toJS(body).run(k)
      }

    // [[ let k(x, ks) = ...; if (...) jump k(42, ks2) else jump k(10, ks3) ]] =
    //    let x; if (...) { x = 42; ks = ks2 } else { x = 10; ks = ks3 } ...
    case cps.Stmt.LetCont(id, Cont.ContLam(params, ks, body), body2) if canBeDirect(id, body2) &&
        D.directStyle.forall { case ContinuationInfo(k, ps, ks) => !free(body2).contains(k) } =>
      Binding { k =>
        params.map { p => js.Let(nameDef(p), js.Undefined)  } :::
          toJS(body2)(using markDirectStyle(id, params, ks)).stmts ++
          toJS(maintainDirectStyle(ks, body)).run(k)
      }

    case cps.Stmt.LetCont(id, binding @ Cont.ContLam(result2, ks2, body2), body) =>
      Binding { k =>
        val stmts = mutable.ListBuffer.empty[js.Stmt]
        val substBinding = substitutions.substitute(binding)(using backupParameters(Variables.free(binding), stmts))
        stmts.toList ++ (js.Const(nameDef(id), toJS(substBinding)(using nonrecursive(ks2))) :: requiringThunk { toJS(body) }.run(k))
      }

    case cps.Stmt.ImpureApp(id, callee, vargs, Nil, body) =>
      Binding { k =>
        js.Const(nameDef(id), inlineExtern(callee, vargs)) :: toJS(body).run(k)
      }

    case cps.Stmt.ImpureApp(id, callee, vargs, bargs, body) =>
      Binding { k =>
        js.Const(nameDef(id), js.Call(nameRef(callee), vargs.map(toJS) ++ bargs.map(argumentToJS))) :: toJS(body).run(k)
      }

    case cps.Stmt.Match(sc, Nil, None) =>
      pure(js.Return($effekt.call("unreachable")) :: Nil)

    case cps.Stmt.Match(sc, List((tag, clause)), None) =>
      val scrutinee = toJS(sc)
      val (_, stmts) = toJS(scrutinee, tag, clause)
      stmts

    // (function () { switch (sc.tag) {  case 0: return f17.apply(null, sc.data) }
    case cps.Stmt.Match(sc, clauses, default) =>
      val scrutinee = toJS(sc)

      pure(js.Switch(js.Member(scrutinee, `tag`),
        clauses.map { case (tag, clause) =>
          val (e, binding) = toJS(scrutinee, tag, clause);

          val stmts = binding.stmts

          stmts.lastOption match {
            case Some(terminator : (js.Stmt.Return | js.Stmt.Break | js.Stmt.Continue)) => (e, stmts)
            case other => (e, stmts :+ js.Break())
          }
        },
        default.map { s => toJS(s).stmts }) :: Nil)

    case cps.Stmt.Jump(k, vargs, ks) if D.directStyle.exists(c => c.k == k) => D.directStyle match {
      case Some(ContinuationInfo(k2, params2, ks2)) =>
        pure((params2 zip vargs).map { case (p, a) => js.Assign(nameRef(p), toJS(a)) })
      case None => sys error "Should not happen"
    }

    case cps.Stmt.Jump(k, vargs, ks) =>
      pure(js.Return(maybeThunking(js.Call(nameRef(k),
        vargs.map(toJS) ++  List(toJS(ks)))))  :: Nil)


    case cps.Stmt.App(Recursive(id, label, vparams, bparams, ks1, k1, used), vargs, bargs, MetaCont(ks), k) =>
      Binding { k2 =>
        val stmts = mutable.ListBuffer.empty[js.Stmt]
        stmts.append(js.RawStmt("/* prepare call */"))

        used.jumped = true

        // We need to create temporaries for all free variables that appear in arguments
        val freeInArgs = (vargs.flatMap(Variables.free) ++ bargs.flatMap(Variables.free)).toSet
        // Only compute free vars of continuation if it's not a ContVar
        val (isTailCall, freeInK) = k match {
          case Cont.ContVar(kid) => (kid == k1 && ks == ks1, Set.empty[Id])
          case _ => (false, Variables.free(k))
        }
        val allFreeVars = freeInArgs ++ freeInK
        val needsKsTmp = allFreeVars.contains(ks1)
        val overlapping = allFreeVars.intersect((vparams ++ bparams).toSet)

        // Create temporaries for parameters that are used in the arguments or continuation
        val paramTmps = overlapping.map { param =>
          val tmp = Id(s"tmp_${param}")
          stmts.append(js.Const(nameDef(tmp), nameRef(param)))
          param -> tmp
        }.toMap

        val tmp_ks = if (needsKsTmp) {
          val tmp = Id("tmp_ks")
          stmts.append(js.Const(nameDef(tmp), nameRef(ks1)))
          Some(tmp)
        } else None

        // For non-tail calls, we need a continuation temporary if it's not a simple variable rename
        val tmp_k = if (!isTailCall) k match {
          case Cont.ContVar(kid) if kid != k1 =>
            // simple continuation variable, no need for temp binding
            None
          case _ =>
            val tmp = Id("tmp_k")
            stmts.append(js.Const(nameDef(tmp), nameRef(k1)))
            Some(tmp)
        } else {
          // For tail calls, only create temporary if k1 appears in arguments
          if (freeInArgs.contains(k1)) {
            val tmp = Id("tmp_k")
            stmts.append(js.Const(nameDef(tmp), nameRef(k1)))
            Some(tmp)
          } else None
        }

        // Compute which blocks need to be substituted (those that capture overlapping variables)
        val valueSubst = paramTmps.map { case (p, t) => p -> Expr.ValueVar(t) }

        // Prepare the substitution
        val subst = Substitution(
          values = valueSubst,
          blocks = Map.empty,
          conts = tmp_k.map(t => k1 -> Cont.ContVar(t)).toMap,
          metaconts = tmp_ks.map(t => ks1 -> MetaCont(t)).toMap
        )

        // Update the continuation if this is not a tail call
        if (!isTailCall) k match {
          case Cont.ContVar(kid) if kid != k1 =>
            // simple variable rename
            stmts.append(js.Assign(nameRef(k1), nameRef(kid)))
          case _ =>
            stmts.append(js.Assign(nameRef(k1), toJS(substitutions.substitute(k)(using subst))))
        }

        // Assign the substituted arguments
        (vparams zip vargs).foreach { (param, arg) =>
          stmts.append(js.Assign(nameRef(param), toJS(substitutions.substitute(arg)(using subst))))
        }
        (bparams zip bargs).foreach { (param, arg) =>
          stmts.append(js.Assign(nameRef(param), argumentToJS(substitutions.substitute(arg)(using subst))))
        }

        // Restore metacont if needed
        if (needsKsTmp) stmts.append(js.Assign(nameRef(ks1), nameRef(tmp_ks.get)))

        val jump = js.Continue(Some(uniqueName(label)))
        stmts.appendAll(k2(jump :: Nil))
        stmts.toList
      }

    case cps.Stmt.App(callee @ cps.BlockVar(f), vargs, bargs, ks, k) if tailCallToEnclosing(f, k) =>
      pure(js.Return(maybeThunking(js.Call(toJS(callee), vargs.map(toJS) ++ bargs.map(argumentToJS) ++ List(toJS(ks),
        requiringThunk { toJS(k) })))) :: Nil)

    case cps.Stmt.App(callee, vargs, bargs, ks, k) =>
      pure(js.Return(js.Call(toJS(callee), vargs.map(toJS) ++ bargs.map(argumentToJS) ++ List(toJS(ks),
        requiringThunk { toJS(k) }))) :: Nil)

    case cps.Stmt.Invoke(callee, method, vargs, bargs, ks, k) =>
      val args = vargs.map(toJS) ++ bargs.map(argumentToJS) ++ List(toJS(ks), toJS(k))
      pure(js.Return(MethodCall(toJS(callee), memberNameRef(method), args*)) :: Nil)

    // const r = REGION(ks); body
    case cps.Stmt.Region(id, ks, body) =>
      Binding { k =>
        js.Const(nameDef(id), js.Call(REGION, List(toJS(ks)))) ::
          toJS(body).run(k)
      }

    // const x = r.fresh(init); body
    case cps.Stmt.Alloc(id, init, region, body) =>
      Binding { k =>
        js.Const(nameDef(id), js.MethodCall(nameRef(region), JSName("fresh"), toJS(init))) ::
          toJS(body).run(k)
      }

    // const x = VAR(1, ks); body
    case cps.Stmt.Var(id, init, ks, body) =>
      Binding { k =>
        js.Const(nameDef(id), js.Call(VAR, List(toJS(init), toJS(ks)))) ::
          toJS(body).run(k)
      }

    // DEALLOC(ref); body
    case cps.Stmt.Dealloc(ref, body) =>
      toJS(body)

    // const id = ref.value; body
    case cps.Stmt.Get(ref, id, body) =>
      Binding { k =>
        js.Const(nameDef(id), js.Member(nameRef(ref), JSName("value"))) ::
          toJS(body).run(k)
      }

    // ref.set(value); body
    case cps.Stmt.Put(ref, value, body) => Binding { k =>
      js.ExprStmt(js.MethodCall(nameRef(ref), JSName("set"), toJS(value))) ::
        toJS(body).run(k)
    }

    case cps.Stmt.Reset(prog, arity, ks, k) =>
      pure(js.Return(Call(RESET, requiringThunk { toJS(prog)(using nonrecursive(prog)) }, returnFrom(arity), toJS(ks), toJS(k))) :: Nil)

    case cps.Stmt.Shift(prompt, body, ks, k) =>
      pure(js.Return(Call(SHIFT, nameRef(prompt), requiringThunk { toJS(body)(using nonrecursive(body)) }, toJS(ks), toJS(k))) :: Nil)

    case cps.Stmt.Resume(r, b, ks2, k2) =>
      pure(js.Return(js.Call(RESUME, nameRef(r), toJS(b)(using nonrecursive(b)), toJS(ks2), requiringThunk { toJS(k2) })) :: Nil)

    case cps.Stmt.Hole(span) =>
      pure(js.Return($effekt.call("hole", JsString(span.range.from.format))) :: Nil)
  }

  // Returns the answer of a reset to the stack below
  def returnFrom(arity: Int)(using C: TransformerContext): js.Expr =
    C.resets += arity
    js.Variable(JSName(s"RETURN_$arity"))

  // A reset in tail position of another reset's body returns to a frame whose stack is again
  // RETURN_n. We pop all such frames at once, instead of recursing through them (which can
  // overflow the JS stack for deep handler recursion):
  //
  //   function RETURN_n(x0, ..., xn, ks) {
  //     let rest = ks.rest
  //     while (rest.stack === RETURN_n) rest = rest.rest
  //     return rest.stack(x0, ..., xn, rest)
  //   }
  def returns(using C: TransformerContext): List[js.Stmt] =
    C.resets.toList.sorted.map { arity =>
      val name = s"RETURN_$arity"
      val values = List.tabulate(arity) { i => s"x$i" }
      js.RawStmt(
        s"""function ${name}(${(values :+ "ks").mkString(", ")}) {
           |  let rest = ks.rest
           |  while (rest.stack === ${name}) rest = rest.rest
           |  return rest.stack(${(values :+ "rest").mkString(", ")})
           |}""".stripMargin)
    }

  def toJS(scrutinee: js.Expr, variant: Id, clause: cps.Clause)(using C: TransformerContext): (js.Expr, Binding[List[js.Stmt]]) =
    clause match {
      case cps.Clause(vparams, body) =>
        val fields = C.declarations.getConstructor(variant).fields.map(_.id)
        val tag = js.RawExpr(C.declarations.getConstructorTag(variant).toString)

        val freeVars = cps.Variables.free(body)
        def isUsed(x: Id) = freeVars contains x

        val extractedFields = (vparams zip fields).collect { case (p, f) if isUsed(p) =>
          js.Const(nameDef(p), js.Member(scrutinee, memberNameRef(f)))
        }

        (tag, Binding { k => extractedFields ++ toJS(body).run(k) })
    }

  /**
   * Parameters of enclosing functions (including their continuation) are reassigned when
   * preparing calls to a tail-recursive function. Local definitions, continuations, and boxed
   * blocks that capture them must see the values at definition time: we back them up as const
   * bindings and return the substitution that uses the backups instead.
   */
  def backupParameters(free: Set[Id], stmts: mutable.ListBuffer[js.Stmt])(using D: TransformerContext): Substitution = {
    def backup(param: Id): Id = {
      val tmp = Id(s"tmp_${param}")
      stmts.append(js.Const(nameDef(tmp), nameRef(param)))
      tmp
    }
    val (values, blocks, conts) = D.scope.foldLeft((Set.empty[Id], Set.empty[Id], Set.empty[Id])) {
      case ((values, blocks, conts), (_, Block.BlockLit(vparams, bparams, _, k, _))) => (values ++ vparams, blocks ++ bparams, conts + k)
      case (acc, _) => acc
    }
    Substitution(
      values = (free intersect values).map { p => p -> Expr.ValueVar(backup(p)) }.toMap,
      blocks = (free intersect blocks).map { p => p -> Block.BlockVar(backup(p)) }.toMap,
      conts = (free intersect conts).map { k => k -> Cont.ContVar(backup(k)) }.toMap,
      metaconts = Map.empty)
  }

  private def isParameter(id: Id)(using D: TransformerContext): Boolean = D.scope.exists {
    case (_, Block.BlockLit(vparams, bparams, _, _, _)) => vparams.contains(id) || bparams.contains(id)
    case _ => false
  }

  /**
   * The variables that boxed blocks in the expressions of [[stmt]] capture, if execution continues
   * after [[stmt]] in the same JavaScript function.
   */
  private def freeInBoxes(stmt: Stmt)(using D: TransformerContext): Set[Id] = {
    def freeIn(e: Expr): Set[Id] = e match {
      case Expr.Box(Block.Unbox(e))    => freeIn(e)
      case Expr.Box(Block.BlockVar(_)) => Set.empty
      case Expr.Box(block)             => free(block)
      case Expr.Make(_, _, vargs)      => vargs.flatMap(freeIn).toSet
      case Expr.PureApp(_, vargs)      => vargs.flatMap(freeIn).toSet
      case Expr.ValueVar(_) | Expr.Literal(_, _) => Set.empty
    }
    stmt match {
      case Stmt.LetExpr(_, binding, _)         => freeIn(binding)
      case Stmt.ImpureApp(_, _, vargs, _, _)   => vargs.flatMap(freeIn).toSet
      case Stmt.Match(scrutinee, _, _)         => freeIn(scrutinee)
      case Stmt.Alloc(_, init, _, _)           => freeIn(init)
      case Stmt.Var(_, init, _, _)             => freeIn(init)
      case Stmt.Put(_, value, _)               => freeIn(value)
      case Stmt.Jump(k, vargs, _) if D.directStyle.exists(_.k == k) => vargs.flatMap(freeIn).toSet
      case _ => Set.empty
    }
  }

  def toJS(d: cps.Def)(using D: TransformerContext): js.Stmt = d match {
    case cps.Def(id, block) =>
      given TransformerContext = D.copy(scope = (id -> block) :: D.scope)
      js.Const(nameDef(id), requiringThunk { toJS(id, block) })
  }


  // Inlining Externs
  // ----------------

  private def inlineExtern(id: Id, args: List[cps.Expr])(using T: TransformerContext): js.Expr =
    T.externs.get(id) match {
      case Some(cps.Extern.Def(id, params, Nil, async,
        ExternBody.StringExternBody(featureFlag, Template(strings, templateArgs)))) if !async =>
          val subst = substitutions.Substitution(
            values = (params zip args).toMap,
            blocks = Map.empty,
            conts = Map.empty,
            metaconts = Map.empty
          )

          // Apply substitution to template arguments
          val substitutedArgs = templateArgs.map { arg =>
            toJS(substitutions.substitute(arg)(using subst))
          }

          js.RawExpr(strings, substitutedArgs)
      case _ => js.Call(nameRef(id), args.map(toJS))
    }

  private def canInline(extern: cps.Extern): Boolean = extern match {
    case cps.Extern.Def(_, _, Nil, async, ExternBody.StringExternBody(_, Template(_, _))) => !async
    case _ => false
  }

  // Helpers for Direct-Style Transformation
  // ---------------------------------------

  /**
   * Marks continuation `id` to be optimized to direct assignments to `param` instead of return statements.
   * This is only valid in the same metacontinuation scope `ks`.
   */
  private def markDirectStyle(id: Id, params: List[Id], ks: Id)(using C: TransformerContext): TransformerContext =
    C.copy(directStyle = Some(ContinuationInfo(id, params, ks)))

  private def recursive(id: Id, vparams: List[Id], bparams: List[Id], ks: Id, k: Id, label: Id, used: RecursiveUsage)(using C: TransformerContext): TransformerContext =
    C.copy(recursive = Some(RecursiveDefInfo(id, label, vparams, bparams, ks, k, used)), directStyle = None, metacont = Some(ks))

  private def nonrecursive(ks: Id)(using C: TransformerContext): TransformerContext =
    C.copy(recursive = None, directStyle = None, metacont = Some(ks))

  private def nonrecursive(block: cps.BlockLit)(using C: TransformerContext): TransformerContext = nonrecursive(block.ks)

  /**
   * Ensures let-bound continuations can stay in direct style by aligning metacont scopes.
   * This is used when the let-bound body jumps to an outer continuation.
   *   ks |  let k1 x1 ks1 = { let k2 x2 ks2 = jump k v ks2 }; ...  = jump k v ks
   */
  private def maintainDirectStyle(ks: Id, body: Stmt)(using C: TransformerContext): Stmt = {
    val outer = C.metacont.getOrElse { sys error "Metacontinuation missing..." }
    substitutions.substitute(body)(using Substitution(metaconts = Map(ks -> MetaCont(outer))))
  }

  private object Recursive {
    def unapply(b: cps.Block)(using C: TransformerContext): Option[(Id, Id, List[Id], List[Id], Id, Id, RecursiveUsage)] = b match {
      case cps.Block.BlockVar(id) => C.recursive.collect {
        case RecursiveDefInfo(id2, label, vparams, bparams, ks, k, used) if id == id2 => (id, label, vparams, bparams, ks, k, used)
      }
      case _ => None
    }
  }

  private def canBeDirect(k: Id, stmt: Stmt)(using T: TransformerContext): Boolean =
    def notIn(term: Stmt | Block | Expr | (Id, Clause) | Cont) =
      val freeVars = term match {
        case s: Stmt => free(s)
        case b: Block => free(b)
        case p: Expr => free(p)
        case (id, Clause(_, body)) => free(body)
        case c: Cont => free(c)
      }
      !freeVars.contains(k)
    stmt match {
      case Stmt.Jump(k2, vargs, ks2) if k2 == k => vargs.forall(notIn) && T.metacont.contains(ks2.id)
      case Stmt.Jump(k2, vargs, ks2) => vargs.forall(notIn)
      // TODO this could be a tailcall!
      case Stmt.App(callee, vargs, bargs, ks, k) => notIn(stmt)
      case Stmt.Invoke(callee, method, vargs, bargs, ks, k2) => notIn(stmt)
      case Stmt.If(cond, thn, els) => canBeDirect(k, thn) && canBeDirect(k, els)
      case Stmt.Match(scrutinee, clauses, default) => clauses.forall {
        case (id, Clause(vparams, body)) => canBeDirect(k, body)
      } && default.forall(body => canBeDirect(k, body))
      case Stmt.LetDef(id, binding, body) => notIn(binding) && canBeDirect(k, body)
      case Stmt.LetExpr(id, binding, body) => notIn(binding) && canBeDirect(k, body)
      case Stmt.ImpureApp(id, callee, vargs, bargs, body) => vargs.forall(notIn) && bargs.forall(notIn) && canBeDirect(k, body)
      case Stmt.LetCont(id, Cont.ContLam(result, ks2, body), body2) =>
        def willBeDirectItself = notIn(body2) && canBeDirect(id, body2) && canBeDirect(k, maintainDirectStyle(ks2, body))
        def notFreeinContinuation = notIn(body) && canBeDirect(k, body2)
        willBeDirectItself || notFreeinContinuation
      case Stmt.Region(id, ks, body) => notIn(body)
      case Stmt.Alloc(id, init, region, body) => notIn(init) && canBeDirect(k, body)
      case Stmt.Var(id, init, ks2, body) => notIn(init) && canBeDirect(k, body)
      case Stmt.Dealloc(ref, body) => canBeDirect(k, body)
      case Stmt.Get(ref, id, body) => canBeDirect(k, body)
      case Stmt.Put(ref, value, body) => notIn(value) && canBeDirect(k, body)
      case Stmt.Reset(prog, arity, ks, k) => notIn(stmt)
      case Stmt.Shift(prompt, body, ks, k) => notIn(stmt)
      case Stmt.Resume(resumption, body, ks, k) => notIn(stmt)
      case Stmt.Hole(span) => true
    }



  // Thunking
  // --------

  /** Whether a call to [[f]] with [[k]] is a tail call of the innermost function to one enclosing it (#1515). */
  private def tailCallToEnclosing(f: Id, k: Cont)(using D: TransformerContext): Boolean = (D.scope, k) match {
    case ((_, cps.BlockLit(_, _, _, innermost, _)) :: enclosing, Cont.ContVar(kid)) =>
      kid == innermost && enclosing.exists { case (id, _) => id == f }
    case _ => false
  }

  def thunked(stmt: js.Stmt): js.Stmt = js.Return(js.Lambda(Nil, stmt))
  def thunked(expr: js.Expr): js.Expr = js.Lambda(Nil, expr)

  def requiringThunk[T](prog: TransformerContext ?=> T)(using C: TransformerContext): T =
    prog(using C.copy(requiresThunk = true))

  def noThunking[T](prog: TransformerContext ?=> T)(using C: TransformerContext): T =
    prog(using C.copy(requiresThunk = false))

  def maybeThunking(stmt: js.Stmt)(using T: TransformerContext): js.Stmt =
    if T.requiresThunk then thunked(stmt) else stmt

  def maybeThunking(expr: js.Expr)(using T: TransformerContext): js.Expr =
    if T.requiresThunk then thunked(expr) else expr
}
