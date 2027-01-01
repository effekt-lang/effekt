package effekt.core

import effekt.symbols.builtins
import effekt.{Template, core, symbols}

/**
 * Freshens bound names in a given term for tests.
 * Please use this _only_ for tests. Otherwise, prefer [[effekt.core.Renamer]].
 *
 * @param names used to look up a reference by name to resolve to the same symbols.
 *              This is only used by tests to deterministically rename terms and check for
 *              alpha-equivalence.
 * @param prefix if the prefix is empty, the original name will be used as a prefix
 *
 * @param C the context is used to copy annotations from old symbols to fresh symbols
 */
class TestRenamer(names: Names = Names(Map.empty), prefix: String = "$", preserveUserAnnotatedPrefix: Boolean = true) extends core.Tree.Rewrite {

  // list of scopes that map bound symbols to their renamed variants.
  private var scopes: List[Map[Id, Id]] = List.empty
  // Top-level items in the current module. Collected to check for free variables.
  private var toplevelScope: Map[Id, Id] = Map.empty

  // Here we track ALL renamings
  var renamed: Map[Id, Id] = Map.empty

  private var suffix: Int = 0

  def freshIdFor(id: Id): Id =
    // For pre-registered names, like `main` in certain test cases, we use the registered symbol.
    if (names.isKnown(id)) {
      return names.getKnown(id).get
    }
    // To generate human-readable names, we include the user-provided string.
    // To ensure idempotent printing, we strip any existing prefix from the name.
    // This assumes that user-provided names to not include `prefix`.
    val userName = if (id.name.name.contains(prefix)) {
      id.name.name.substring(0, id.name.name.lastIndexOf(prefix))
    } else {
      id.name.name
    }
    // For many purposes, we would like to include the user-annotated name in the fresh id,
    // so that printed terms are more readable.
    // However, we do not want to include it when checking for alpha-equivalence in tests.
    val userPart = if preserveUserAnnotatedPrefix then userName else ""
    // HACK: This is an unfortunate hack.
    // TestRenamer is often used to check for alpha-equivalence by renaming both sides of a comparison.
    // However, Effekt requires globally unique Barendregt indices for all symbols, so just creating fresh
    // Ids is not sufficient. We also need to cache these fresh Ids, so that both sides of an alpha-equivalence
    // comparison get the same fresh Id for a given original Id.
    // This is achieved by generating a deterministic string `uniqueName` on both sides, and looking it up in `names`,
    // which generates a unique Id for it once and reuses it on subsequent lookups.
    val uniqueName = userPart + prefix + suffix.toString
    suffix = suffix + 1
    names.idFor(uniqueName)

  def withBindings[R](ids: List[Id])(f: => R): R =
    val before = scopes
    try {
      val newScope = ids.map { x => x -> freshIdFor(x) }.toMap
      scopes = newScope :: scopes
      renamed = renamed ++ newScope
      f
    } finally { scopes = before }

  /** Alias for withBindings(List(id)){...} */
  def withBinding[R](id: Id)(f: => R): R = withBindings(List(id))(f)

  // Top-level items may be mutually recursive. This means that a bound occurrence may precede its binding.
  // We use a separate pass to collect all top-level ids, so that we can distinguish them from free variables.
  override def rewrite(id: Id) =
    if (builtins.isCoreBuiltin(id)) {
      // builtin, do not rename
      id
    } else {
      scopes.collectFirst {
        // locally bound variable
        case bnds if bnds.contains(id) => bnds(id)
      }.getOrElse {
        if (toplevelScope.contains(id)) {
          // id references a top-level item
          toplevelScope(id)
        } else {
          // free variable, do not rename
          id
        }
      }
    }

  override def rewrite(stmt: Stmt): Stmt = stmt match {
    case core.Def(id, block, body) =>
      // can be recursive
      withBinding(id) { core.Def(rewrite(id), rewrite(block), rewrite(body)) }

    case core.Let(id, cparams, binding, body) =>
      val (resolvedCparams, resolvedBinding) = withBindings(cparams) { (cparams map rewrite, rewrite(binding)) }
      withBinding(id) { core.Let(rewrite(id), resolvedCparams, resolvedBinding, rewrite(body)) }

    case core.ImpureApp(id, callee, targs, vargs, bargs, body) =>
      val resolvedCallee = rewrite(callee)
      val resolvedTargs = targs map rewrite
      val resolvedVargs = vargs map rewrite
      val resolvedBargs = bargs map rewrite
      withBinding(id) { core.ImpureApp(rewrite(id), resolvedCallee, resolvedTargs, resolvedVargs, resolvedBargs, rewrite(body)) }

    case core.Val(ids, binding, body) =>
      val resolvedBinding = rewrite(binding)
      withBindings(ids) { core.Val(ids map rewrite, resolvedBinding, rewrite(body)) }

    case core.Alloc(id, init, reg, capt, body) =>
      val resolvedInit = rewrite(init)
      val resolvedReg = rewrite(reg)
      val resolvedCapt = rewrite(capt)
      withBinding(id) { core.Alloc(rewrite(id), resolvedInit, resolvedReg, resolvedCapt, rewrite(body)) }

    case core.Var(ref, init, capt, body) =>
      // the type of the initial value can mention the capture, but not the variable
      withBinding(capt) {
        val resolvedInit = rewrite(init)
        withBinding(ref) { core.Var(rewrite(ref), resolvedInit, rewrite(capt), rewrite(body)) }
      }

    case core.Get(id, tpe, ref, capt, body) =>
      val resolvedRef = rewrite(ref)
      val resolvedCapt = rewrite(capt)
      withBinding(id) { core.Get(rewrite(id), rewrite(tpe), resolvedRef, resolvedCapt, rewrite(body)) }

    case core.Shift(p, k, body) =>
      val resolvedPrompt = rewrite(p)
      withBinding(k.id) { core.Shift(resolvedPrompt, rewrite(k), rewrite(body)) }

    case other => super.rewrite(other)
  }

  override def rewrite(b: BlockLit): BlockLit = b match {
    case Block.BlockLit(tparams, cparams, vparams, bparams, body) =>
      withBindings(tparams ++ cparams ++ vparams.map(_.id) ++ bparams.map(_.id)) {
        Block.BlockLit(tparams map rewrite, cparams map rewrite, vparams map rewrite, bparams map rewrite,
          rewrite(body))
      }
  }

  override def rewrite(o: Operation): Operation = o match {
    case Operation(name, tparams, cparams, vparams, bparams, body) =>
      withBindings(tparams ++ cparams ++ vparams.map(_.id) ++ bparams.map(_.id)) {
        Operation(rewrite(name),
          tparams map rewrite,
          cparams map rewrite,
          vparams map rewrite,
          bparams map rewrite,
          rewrite(body))
      }
  }

  override def rewrite(toplevel: Toplevel): Toplevel = toplevel match {
    case Toplevel.Def(id, block) =>
      // We don't use withBinding here, because top-level ids are pre-collected.
      Toplevel.Def(rewrite(id), rewrite(block))
    case Toplevel.Val(id, binding) =>
      val resolvedBinding = rewrite(binding)
      // We don't use withBinding here, because top-level ids are pre-collected.
      Toplevel.Val(rewrite(id), resolvedBinding)
  }

  override def rewrite(d: Declaration): Declaration = d match {
    case Declaration.Data(id: Id, tparams: List[Id], constructors: List[Constructor]) =>
      // We don't use withBinding(id) here, because top-level ids are pre-collected.
      withBindings(tparams) {
        Declaration.Data(rewrite(id), tparams map rewrite, constructors map rewrite)
      }
    case Declaration.Interface(id: Id, tparams: List[Id], properties: List[Property]) =>
      // We don't use withBinding(id) here, because top-level ids are pre-collected.
      withBindings(tparams) {
        Declaration.Interface(rewrite(id), tparams map rewrite, properties map rewrite)
      }
  }

  override def rewrite(e: ExternBody[ExternSplice]) = e match {
    case ExternBody.StringExternBody(featureFlag, contents) =>
      ExternBody.StringExternBody(featureFlag, rewriteTemplate(contents))
    case ExternBody.Unsupported(missing) => ExternBody.Unsupported(missing)
  }

  def rewriteTemplate(t: Template[ExternSplice]): Template[ExternSplice] = t match {
    case Template(strings, args) => Template(strings, args map {
      case ExternSplice.Value(e) => ExternSplice.Value(rewrite(e))
      case ExternSplice.TypeArg(tpe) => ExternSplice.TypeArg(rewrite(tpe))
    })
  }

  override def rewrite(e: Extern): Extern = e match {
    case Extern.Def(id, qualifiedSignature, tparams, cparams, vparams, bparams, ret, annotatedCapture, body) => {
      // We don't use withBinding(id) here, because top-level ids are pre-collected.
      withBindings(tparams ++ cparams ++ vparams.map(_.id) ++ bparams.map(_.id)) {
          Extern.Def(
            rewrite(id),
            qualifiedSignature,
            tparams map rewrite,
            cparams map rewrite,
            vparams map rewrite,
            bparams map rewrite,
            rewrite(ret),
            rewrite(annotatedCapture),
            rewrite(body)
          )
        }
    }
    case Extern.Include(featureFlag, contents) => {
        Extern.Include(featureFlag, contents)
    }
    case Extern.Data(id, tparams, body) => {
      withBindings(tparams) {
        Extern.Data(rewrite(id), tparams map rewrite, body)
      }
    }
    case Extern.Interface(id, tparams, body) => {
      withBindings(tparams) {
        Extern.Interface(rewrite(id), tparams map rewrite, body)
      }
    }
  }

  override def rewrite(c: Constructor): Constructor = c match {
    case Constructor(id, tparams, fields) =>
      // We don't use withBinding(id) here, because top-level ids are pre-collected.
      withBindings(tparams) {
        Constructor(rewrite(id), tparams map rewrite, fields map rewrite)
      }
  }

  override def rewrite(p: Property): Property = p match {
    // We don't use withBinding here, because top-level ids are pre-collected.
    case Property(id: Id, tpe: BlockType) => Property(rewrite(id), rewrite(tpe))
  }

  override def rewrite(f: Field): Field = f match {
    // We don't use withBinding here, because top-level ids are pre-collected.
    case Field(id, tpe) => Field(rewrite(id), rewrite(tpe))
  }

  override def rewrite(b: BlockType): BlockType = b match {
    case BlockType.Function(tparams, cparams, vparams, bparams, result) =>
      withBindings(tparams ++ cparams) {
        BlockType.Function(tparams map rewrite, cparams map rewrite, vparams map rewrite, bparams map rewrite, result map rewrite)
      }
    case BlockType.Interface(name, targs) =>
      BlockType.Interface(rewrite(name), targs map rewrite)
    case BlockType.Prompt(answer, capt) => BlockType.Prompt(answer map rewrite, rewrite(capt))
    case BlockType.Resume(result, resultCapt, answer, answerCapt) =>
      BlockType.Resume(result map rewrite, rewrite(resultCapt), answer map rewrite, rewrite(answerCapt))
  }

  override def rewrite(b: BlockType.Interface): BlockType.Interface = b match {
    case BlockType.Interface(name, targs) =>
      BlockType.Interface(rewrite(name), targs map rewrite)
  }

  override def rewrite(t: ValueType): ValueType = t match {
    case ValueType.Var(name) => ValueType.Var(rewrite(name))
    case ValueType.Data(name, targs) => {
      val newName = rewrite(name)
      ValueType.Data(rewrite(name), targs map rewrite)
    }
    case ValueType.Boxed(tpe, capt) => ValueType.Boxed(rewrite(tpe), rewrite(capt))
  }

  override def rewrite(t: ValueType.Data): ValueType.Data = t match {
    case ValueType.Data(name: Id, targs: List[ValueType]) => ValueType.Data(rewrite(name), targs map rewrite)
  }

  override def rewrite(b: BlockParam): BlockParam = b match {
    case BlockParam(id, tpe, capt) => BlockParam(rewrite(id), rewrite(tpe), rewrite(capt))
  }

  override def rewrite(v: ValueParam): ValueParam = v match {
    case ValueParam(id, tpe) => ValueParam(rewrite(id), rewrite(tpe))
  }

  def apply(m: core.ModuleDecl): core.ModuleDecl =
    suffix = 0
    scopes = List.empty
    m match {
      case core.ModuleDecl(path, includes, declarations, externs, definitions, exports) =>
        // Collect toplevel ids, so that we can distinguish a top-level definition bound later
        // from a free variable when deciding on whether to freshen an id or not.
        toplevelScope = collectToplevelIds(m).map(id => id -> freshIdFor(id)).toMap
        core.ModuleDecl(path, includes, declarations map rewrite, externs map rewrite, definitions map rewrite, exports map rewrite)
    }

  def apply(s: Stmt): Stmt = {
    suffix = 0
    toplevelScope = Map.empty
    scopes = List.empty
    rewrite(s)
  }

  def collectToplevelIds(m: core.ModuleDecl): Iterable[Id] =
    m match {
    case core.ModuleDecl (path, includes, declarations, externs, definitions, exports) =>
      declarations.flatMap {
        case Declaration.Data(id, tparams, constructors) => constructors.map(_.id) :+ id
        case Interface(id, tparams, properties) => properties.map(_.id) :+ id
      } ++ definitions.map(_.id) ++ externs.flatMap {
        case Extern.Def(id, _, _, _, _, _, _, _, _) => Some(id)
        case Extern.Include(_, _) => None
        case Extern.Data(id, _, _) => Some(id)
        case Extern.Interface(id, _, _) => Some(id)
      }
    }
}
