package effekt
package namer

/**
 * In this file we fully qualify source types, but use symbols directly
 */
import effekt.context.{Annotations, Context, ContextOps}
import effekt.context.assertions.*
import effekt.typer.Substitutions
import effekt.source.{Def, Id, IdDef, IdRef, Many, MatchGuard, ModuleDecl, Term, Tree, sourceOf, GenerateImplicitArgs}
import effekt.symbols.*
import effekt.util.messages.ErrorMessageReifier
import effekt.util.messages.{help, note}
import effekt.symbols.scopes.*
import effekt.context.Try

import scala.annotation.tailrec
import scala.collection.mutable
import scala.util.DynamicVariable
import effekt.util.RequirementLevel
import effekt.util.paths.file

/**
 * The output of this phase: a mapping from source identifier to symbol
 *
 * It contains both, TermSymbols and TypeSymbols
 *
 * There is an important distinction between:
 *   - resolving: that is looking up symbols (might include storing the result into the symbolTable)
 *   - binding: that is adding a binding to the environment (lexical.Scope)
 *
 *
 * TODO we could split resolution in three phases
 * 1. only look at the declaration head of definitions in one scope
 * 2. look at the bodies of effect declarations and type definitions
 * 3. look into the bodies of functions
 */
object Namer extends Phase[Parsed, NameResolved] {

  val phaseName = "namer"

  def run(input: Parsed)(using Context): Option[NameResolved] = {
    val Parsed(source, tree) = input
    val mod = Module(tree, source)
    val resolved = Context.using(module = mod, focus = tree) { resolve(mod) }
    Some(NameResolved(source, resolved, mod))
  }

  /** Shadow stack of modules currently named, for detection of cyclic imports */
  private val currentlyNaming: DynamicVariable[List[ModuleDecl]] = DynamicVariable(List())
  /** Current parent definition (if any) */
  private val parentDefinitions: DynamicVariable[List[Def]] = DynamicVariable(List())
  /** The `repr` instances derived in the current definition, if the prelude has `repr` */
  private val derived: DynamicVariable[Option[mutable.ListBuffer[source.FunDef]]] = DynamicVariable(None)
  /** Counter to disambiguate hole identifiers */
  private val holeCount: mutable.HashMap[String, Int] = mutable.HashMap[String, Int]()

  /**
   * Run body in a context where we are currently naming `mod`.
   * Produces a cyclic import error when this is already the case
   */
  private def recursiveProtect[R](mod: ModuleDecl)(body: => R)(using Context): R = {
    if (currentlyNaming.value.exists { m => m.span.source == mod.span.source }) {
      val cycle = mod :: currentlyNaming.value.takeWhile{ m => m.span.source != mod.span.source }.reverse
      Context.abort(pretty"Cyclic import: ${mod.path} depends on itself.") {
        note(pretty"Import cycle: ${cycle.map(_.path).mkString(" -> ")} -> ${mod.path}")
      }
    } else {
      currentlyNaming.withValue(mod :: currentlyNaming.value) {
        body
      }
    }
  }

  def resolve(mod: Module)(using Context): ModuleDecl = {
    val Module(decl, src) = mod
    val scope = scopes.toplevel(Context.module.namespace, builtins.rootBindings)

    Context.initNamerstate(scope)

    def importDependency(filePath: String) =
      val included = Context.moduleOf(filePath)

      // the routes below bind `default::...` when the module's path starts with (or its name is) `default`
      if (included.namespace.headOption.contains("default") || included.name.name == "default") {
        Context.warning(pretty"Module `${included.name.name}` is imported under `default`, which is reserved for default definitions.")
      }

      // Fully qualified:
      //   include "foo/bar/baz.effekt" as foo::bar::baz
      scope.importAs(included.exports, included.namespace)

      // Bind the module itself:
      //   include "foo/bar/baz.effekt" as baz
      scope.importAs(included.exports, List(included.name.name))

      // Open it:
      //   import baz::*
      scope.importAll(included.exports)

      // its defaults, by the same three routes, but into the default layer
      scope.importDefaultsAs(included.defaults, included.namespace)
      scope.importDefaultsAs(included.defaults, List(included.name.name))
      scope.importDefaultsAs(included.defaults, Nil)

      aliases(included.exports).foreach { alias => Context.importDefaultsOf(alias.tpe) }
      included

    // process the prelude (but don't if we are processing the prelude already)
    val preludes = Context.config.prelude()
    val isPrelude = preludes.contains(decl.path)
    if (isPrelude) {
      Context.findSource(decl.path).foreach { preludeSource =>
        if (file(preludeSource.name).canonicalPath != file(src.name).canonicalPath) {
          Context.abort(pretty"Module name `${decl.path}` clashes with a prelude module. Rename this module.")
        }
      }
    }

    val processedPreludes = if (!isPrelude) {
      preludes.map(importDependency)
    } else { Nil }

    // process all includes, updating the terms and types in scope
    val includes = decl.includes collect {
      case im @ source.Include(path, span) =>
        // [[recursiveProtect]] is called here so the source position is the recursive import
        val mod = Context.at(im) { recursiveProtect(decl){ importDependency(path) } }
        Context.annotate(Annotations.IncludedSymbols, im, mod)
        mod
    }

    // We only want to import each dependency once.
    val allIncludes = (processedPreludes ++ includes).distinct

    // derived instances refer to the prelude's `repr` (the module's own, when naming the prelude)
    val prelude = allIncludes.find(_.name == QualifiedName(Nil, "effekt"))
    def derives = prelude match {
      case Some(prelude) => DeriveRepr.supported(prelude.exports)
      case None => Context.module.name == QualifiedName(Nil, "effekt") && DeriveRepr.supported(scope.exports)
    }

    holeCount.clear()
    val instances = Context.timed(phaseName, src.name) { resolve(decl, derives) }

    Context.module.exports(allIncludes, scope.exports, scope.ownDefaults)
    decl.copy(defs = decl.defs ++ instances)
  }

  /**
   * To allow mutually recursive definitions, here we only resolve the declarations,
   * not the bodies of functions.
   */
  def preresolve(d: Def)(using Context): Unit = Context.focusing(d) {

    case d @ source.ValDef(id, annot, binding, doc, span) =>
      ()

    case d @ source.VarDef(id, annot, binding, doc, span) =>
      Context.requireNotToplevel("Mutable variable")

    case d @ source.RegDef(id, annot, region, binding, doc, span) =>
      Context.requireNotToplevel("Mutable variable in a region")

    case source.NamespaceDef(id, definitions, doc, span) =>
      Context.requireToplevel("Namespace")
      if (id.name == "default") {
        Context.error(pretty"A namespace cannot be called `default`: declare a default as `def default::...`.")
      }
      Context.namespace(id.name) {
        definitions.foreach(preresolve)
      }

    // allow recursive definitions of objects
    case d @ source.DefDef(id, captures, annot, source.New(source.Implementation(interface, clauses, _), _), doc, span) =>
      val tpe = Context.at(interface) { resolveBlockRef(interface) }
      val cpts = captures.unspan.map { resolve }
      val sym = Binder.DefBinder(Context.nameFor(id), cpts, Some(tpe), d)
      Context.define(id, sym)

    case d @ source.DefDef(id, captures, annot, block, doc, span) =>
      ()

    case f @ source.FunDef(id, tparams, vparams, bparams, captures, annot, body, doc, span) =>
      val uniqueId = Context.nameFor(id)
      val cpts = captures.map { resolve }.unspan
      // we create a new scope, since resolving type params introduces them in this scope
      val sym = Context scoped {
        val tps = tparams `map` resolve
        // TODO resolve(ParamSection) loses structural information about value params and block params.
        //   we should refactor!
        val vps = vparams `map` resolve
        val bps = bparams `map` resolve
        val ret = Context scoped {
          Context.bindValues(vps)
          Context.bindBlocks(bps)
          annot `map` resolve
        }
        UserFunction(uniqueId, tps.unspan, vps.unspan, bps.unspan, cpts, ret.unspan.map { _._1 }, ret.unspan.map { _._2 }, f)
      }
      Context.define(id, sym)

    case decl @ source.InterfaceDef(id, tparams, ops, doc, span) =>
      Context.requireToplevel("Interface")
      val effectName = Context.nameFor(id)
      // we use the localName for effects, since they will be bound as capabilities
      val effectSym = Context scoped {
        val tps = tparams `map` resolve
        // we do not resolve the effect operations here to allow them to refer to types that are defined
        // later in the file
        Interface(effectName, tps.unspan, List(), decl)
      }
      Context.define(id, effectSym)

    case d @ source.TypeDef(id, tparams, tpe, doc, span) =>
      Context.requireToplevel("Type")
      val name = Context.nameFor(id)
      val tps = Context scoped { tparams map resolve }
      val alias = Context scoped {
        tps.foreach { t => Context.bind(t) }
        TypeAlias(name, tps, resolveValueType(tpe), d)
      }
      Context.define(id, alias)

    case d @ source.EffectDef(id, tparams, effs, doc, span) =>
      Context.requireToplevel("Effect")
      val name = Context.nameFor(id)
      val tps = Context scoped { tparams map resolve }
      val alias = Context scoped {
        tps.foreach { t => Context.bind(t) }
        EffectAlias(name, tps, resolveTypes(effs), d)
      }
      Context.define(id, alias)

    case d @ source.DataDef(id, tparams, ctors, doc, span) =>
      Context.requireToplevel("Datatype")
      val name = Context.nameFor(id)
      val typ = Context scoped {
        val tps = tparams `map` resolve
        // we do not resolve the constructors here to allow them to refer to types that are defined
        // later in the file
        DataType(name, tps.unspan, List(), d)
      }
      Context.define(id, typ)

    case d @ source.RecordDef(id, tparams, fields, doc, span) =>
      Context.requireToplevel("Record")
      lazy val sym: Record = {
        val tps = Context scoped { tparams `map` resolve }
        // we do not resolve the fields here to allow them to refer to types that are defined
        // later in the file
        Record(Context.nameFor(id), tps.unspan, null, d)
      }
      Context.define(id, sym)

    case d @source.ExternType(id, tparams, body, doc, span) =>
      Context.requireToplevel("Extern type")
      val name = Context.nameFor(id)
      Context.define(id, Context scoped {
        val tps = tparams `map` resolve
        ExternType(name, tps.unspan, d)
      })

    case decl @ source.ExternInterface(id, tparams, bodies, doc, span) =>
      Context.requireToplevel("Extern interface")
      val name = Context.nameFor(id)
      Context.define(id, Context scoped {
        val tps = tparams map resolve
        ExternInterface(name, tps, decl)
      })

    case d @ source.ExternDef(id, tparams, vparams, bparams, captures, ret, bodies, doc, span) =>
      Context.requireToplevel("Extern definition")
      val name = Context.nameFor(id)
      val capt = resolve(captures)
      Context.define(id, Context scoped {
        val tps = tparams `map` resolve
        val vps = vparams `map` resolve
        val bps = bparams `map` resolve

        val (tpe, eff) = Context scoped {
          Context.bindBlocks(bps)
          resolve(ret)
        }

        ExternFunction(name, tps.unspan, vps.unspan, bps.unspan, tpe, eff, capt, bodies.unspan, d)
      })

    case d @ source.ExternResource(id, tpe, doc, span) =>
      Context.requireToplevel("Extern resource")
      val name = Context.nameFor(id)
      val btpe = resolveBlockType(tpe)
      val sym = ExternResource(name, btpe, Resource(name), d)
      Context.define(id, sym)
      Context.bindBlock(sym)

    case d @ source.ExternInclude(ff, path, Some(contents), _, doc, span) =>
      Context.requireToplevel("Extern include")

    case d @ source.ExternInclude(ff, path, None, _, doc, span) =>
      Context.requireToplevel("Extern include")
      // only load include if it is required by the backend.
      if (ff `matches` Context.compiler.supportedFeatureFlags) {
        d.contents = Context.contentsOf(path)
        if (d.contents.isEmpty) Context.error(s"Missing include: ${path}")
      } else {
        d.contents = None
      }
  }

  // the type aliases in `bindings`, also in its namespaces
  private def aliases(bindings: Bindings): List[TypeAlias] =
    bindings.types.values.collect { case a: TypeAlias => a }.toList ++ bindings.namespaces.values.flatMap(aliases)

  /** Resolves the module, returning the derived definitions */
  def resolve(m: source.ModuleDecl, derives: => Boolean)(using Context): List[Def] = Context.focusing(m) {
    case source.ModuleDecl(path, includes, definitions, doc, span) =>
      definitions foreach { preresolve }

      // Allow `<module>::foo()` to stand for `foo()` by importing current module `m` as `<module>`
      Context.importSelfAs(path.split("/").toList)

      // the types are bound now, which derived instances need (also when naming the prelude)
      val deriving = derives
      val instances = mutable.ListBuffer.empty[source.FunDef]
      definitions.foreach { d =>
        val instancesOfD = mutable.ListBuffer.empty[source.FunDef]
        derived.withValue(if (deriving) Some(instancesOfD) else None) { resolve(d) }

        // a derived instance is a default, defined at the top level (after the namespace of a type declared in one)
        instancesOfD.foreach(preresolve)
        instances ++= instancesOfD
      }
      instances.foreach(resolve)
      instances.toList
  }

  // a derived instance is a default, so only for a type declared where a default can be: at the top level or in a namespace
  // (it is placed at the top level and names the type from there)
  private def derive(tpe: TypeConstructor)(using Context): Unit =
    if (Context.isToplevel) derived.value.foreach(_ += DeriveRepr.instance(tpe))

  def resolve(s: source.Stmt)(using Context): Unit = Context.focusing(s) {

    case source.DefStmt(d, rest, span) =>
      // resolve declarations but do not resolve bodies
      preresolve(d)
      // resolve bodies
      resolve(d)
      resolve(rest)

    case source.ExprStmt(term, rest, span) =>
      resolve(term)
      resolve(rest)

    case source.Return(term, span) =>
      resolve(term)

    case source.BlockStmt(stmts, span) =>
      Context scoped { resolve(stmts) }
  }

  def resolve(d: source.Def)(using Context): Unit = withDefinition(d) {

    case d @ source.ValDef(id, annot, binding, doc, span) =>
      val tpe = annot.map(resolveValueType)
      resolve(binding)
      Context.define(id, ValBinder(Context.nameFor(id), tpe, d))


    // Local mutable state
    case d @ source.VarDef(id, annot, binding, doc, span) =>
      val tpe = annot.map(resolveValueType)

      resolve(binding)
      val name = Context.nameFor(id)
      val sym = VarBinder(name, tpe, LexicalRegion(name, d), d)
      Context.define(id, sym)
      Context.bind(sym.capture)

    // allocation into a region
    case d @ source.RegDef(id, annot, region, binding, doc, span) =>
      val tpe = annot.map(resolveValueType)
      val reg = Context.resolveTerm(region) match {
        case t: BlockSymbol => t
        case t =>
          Context.error("Region needs to be a block.")
          ErrorBlock(decl = t.decl, name = t.name)
      }

      resolve(binding)
      val sym = RegBinder(Context.nameFor(id), tpe, reg, d)

      Context.define(id, sym)

    // already has been preresolved (to enable recursive definitions)
    case d @ source.DefDef(id, captures, annot, source.New(impl, _), doc, span) =>
      resolve(impl)

    case d @ source.DefDef(id, captures, annot, binding, doc, span) =>
      val tpe = annot.map(resolveBlockType)
      resolve(binding)
      val cpts = captures.unspan.map { resolve }
      Context.define(id, DefBinder(Context.nameFor(id), cpts, tpe.unspan, d))

    // FunDef and InterfaceDef have already been resolved as part of the module declaration
    case f @ source.FunDef(id, tparams, vparams, bparams, captures, ret, body, doc, span) =>
      checkImplicitParams(vparams.unspan); checkImplicitParams(bparams.unspan)
      val sym = f.symbol
      Context.scopedWithName(id.name) {
        sym.tparams.foreach { p => Context.bind(p) }
        Context.bindValues(sym.vparams)
        Context.bindBlocks(sym.bparams)

        resolve(body)
      }

    case f @ source.ExternDef(id, tparams, vparams, bparams, captures, ret, bodies, doc, span) =>
      checkImplicitParams(vparams.unspan); checkImplicitParams(bparams.unspan)
      val sym = f.symbol
      Context.scopedWithName(id.name) {
        sym.tparams.foreach { p => Context.bind(p) }
        Context.bindValues(sym.vparams)
        Context.bindBlocks(sym.bparams)
        bodies.foreach {
          case source.ExternBody.StringExternBody(ff, body, span) => body.args.foreach {
            case source.ExternSplice.Value(arg) => resolve(arg)
            case source.ExternSplice.TypeArg(id) => Context.resolveAny(id)
          }
          case source.ExternBody.EffektExternBody(ff, body, span) => resolve(body)
          case u: source.ExternBody.Unsupported => u
        }
      }

    case source.InterfaceDef(interfaceId, tparams, operations, doc, span) =>
      // symbol has already been introduced by the previous traversal
      val interface = Context.symbolOf(interfaceId).asInterface
      interface.operations = operations.map {
        case op @ source.Operation(id, tparams, vparams, bparams, ret, doc, span) => Context.at(op) {
          checkImplicitParams(vparams); checkImplicitParams(bparams)
          val name = Context.nameFor(id)

          val opSym = Context.scopedWithName(id.name) {
            // the parameters of the interface are in scope
            interface.tparams.foreach { p => Context.bind(p) }

            val tps = tparams `map` resolve

            val resVparams = vparams map resolve
            val resBparams = bparams map resolve

            // bring capture names in scope that are introduced by blockparameters
            resBparams.map { b => Context.bind(b.capture) }

            // The type parameters of an effect op are:
            //   1) all type parameters on the effect, followed by
            //   2) the annotated type parameters on the concrete operation
            val (result, effects) = resolve(ret)

            Operation(name, interface.tparams ++ tps.unspan, resVparams, resBparams, result, effects, interface, op)
          }

          // define in namespace ...
          Context.namespace(interfaceId.name) {
            Context.define(id, opSym)
          }
          // ... and bind outside
          Context.bind(opSym)
          opSym
        }
      }

    case source.NamespaceDef(id, definitions, doc, span) =>
      Context.namespace(id.name) {
        definitions.foreach(resolve)
      }

    // The type itself has already been resolved, now resolve constructors
    case d @ source.DataDef(typeId, tparams, ctors, doc, span) =>
      val data = d.symbol
      val constructors = ctors map {
        case c @ source.Constructor(id, tparams, ps, doc, span) =>
          val name = Context.nameFor(id)
          val constructor = Context scoped {
            val tps = tparams `map` resolve
            Constructor(name, data.tparams ++ tps.unspan, Nil, data, c)
          }
          // DataType::Constructor()
          Context.namespace(typeId.name) {
            Context.define(id, constructor)
          }
          constructor.fields = resolveFields(ps.unspan, constructor, false)
          constructor
      }
      // export DataType::{Constructor1, ...}
      constructors.foreach { c => Context.bind(c) }

      data.constructors = constructors
      derive(data)

    // The record has been resolved as part of the preresolution step
    case d @ source.RecordDef(id, tparams, fs, doc, span) =>
      val record = d.symbol
      val name = Context.nameFor(id)
      val constructor = Constructor(name, record.tparams, Nil, record, d)
      // we define the constructor on a copy to avoid confusion with symbols
      Context.define(id.clone, constructor)
      record.constructor = constructor
      constructor.fields = resolveFields(fs.unspan, constructor, true)
      derive(record)

    case source.TypeDef(id, tparams, tpe, doc, span)     => ()
    case source.EffectDef(id, tparams, effs, doc, span)  => ()
    case d @ source.ExternType(id, tparams, body, doc, span) =>
      derive(d.symbol)
    case source.ExternInterface(id, tparams, bodies, doc, span) => ()
    case source.ExternResource(id, tpe, doc, span)       => ()
    case source.ExternInclude(ff, path, _, _, doc, span) => ()
  }

  def resolve(a: source.ValueArg)(using Context): Unit = Context.focusing(a) { _ =>
    resolve(a.value)
  }

  /**
   * Checks that there are no implicit parameters if there shouldn't be (or there are if there must be).
   * Also checks that there are no non-implicit parameters after implicit ones.
   */
  @tailrec
  def checkImplicitParams(l: List[source.Param], implicitsAllowed: RequirementLevel = RequirementLevel.Optional)(using Context): Unit = (l, implicitsAllowed) match {
    case ((p@(source.ValueParam(_, _, true, _) | source.BlockParam(_, _, true, _))) :: tl, RequirementLevel.Forbidden) =>
      Context.at(p) {
        Context.error(pretty"Implicit parameter ${l.head.span.text.getOrElse(l.head.id.name)} can never be passed implicitly to here.")
      }
    case ((p@(source.ValueParam(_, _, false, _) | source.BlockParam(_, _, false, _))) :: tl, RequirementLevel.Required) =>
      Context.at(p) {
        Context.error(pretty"Parameter ${l.head.span.text.getOrElse(l.head.id.name)} needs to be implicit so earlier implicit parameters can be passed implicitly.")
      }
    case ((source.ValueParam(_, _, true, _) | source.BlockParam(_, _, true, _)) :: tl, RequirementLevel.Optional) =>
      checkImplicitParams(tl, RequirementLevel.Required) // require all arguments after an implicit one to be implicit
    case (_ :: tl, _) =>
      checkImplicitParams(tl, implicitsAllowed)
    case (Nil, _) => ()
  }

  def resolve(t: source.Term)(using Context): Unit = Context.focusing(t) {

    case source.Literal(value, tpe, _) => ()

    case hole @ source.Hole(id, Template(strings, args), span) =>
      val h = Hole(Name.local(freshHoleId), hole)
      Context.addHole(h)
      Context.assignSymbol(id, h)
      Context scoped {
        args.foreach(resolve)
      }

    case source.Unbox(term, _) => resolve(term)

    case source.New(impl, _) => resolve(impl)

    case source.Match(scrutinees, clauses, default, _) =>
      scrutinees.foreach(resolve)
      clauses.foreach(resolve)
      Context.scoped { default.foreach(resolve) }

    case source.If(guards, thn, els, _) =>
      Context scoped { guards.foreach(resolve); resolve(thn) }
      Context scoped { resolve(els) }

    case source.While(guards, block, default, _) =>
      Context scoped { guards.foreach(resolve); resolve(block) }
      Context scoped { default foreach resolve }

    case tree @ source.TryHandle(body, handlers, _) =>
      handlers.foreach(resolve)

      Context scoped {

        // bind all annotated capabilities
        handlers.foreach { handler =>
          handler.capability.foreach { p =>
            Context.bindBlock(resolve(p))
          }
        }

        resolve(body)
      }

    case tree @ source.Region(name, body, _) =>
      val regionName = Name.local(name.name)
      val reg = BlockParam(regionName, Some(builtins.TRegion), CaptureParam(regionName), isImplicit = false, tree)
      Context.assignSymbol(name, reg)
      Context scoped {
        Context.bindBlock(reg)
        resolve(body)
      }

    case f @ source.BlockLiteral(tparams, vparams, bparams, stmt, _) =>
      checkImplicitParams(vparams, RequirementLevel.Forbidden)
      checkImplicitParams(bparams, RequirementLevel.Forbidden)
      Context scoped {
        val tps = tparams map resolve
        val vps = vparams map resolve
        val bps = bparams map resolve

        Context.bindValues(vps)
        Context.bindBlocks(bps)

        resolve(stmt)
      }

    case source.Box(capt, block, _) =>
      capt `foreach` resolve
      resolve(block)

    // (2) === Bound Occurrences ===

    case source.Select(receiver, target, _) =>
      Context.panic("Cannot happen since Select is introduced later")

    case source.MethodCall(receiver, target, targs, vargs, bargs, _) =>
      resolve(receiver)

      Context.focusing(target) { _ => Context.resolveReceiverCall(target) }
      targs foreach resolveValueType
      vargs.foreach(resolve)
      bargs.foreach(resolve)

    case source.Do(target, targs, vargs, bargs, _) =>
      Context.resolveEffectCall(target)
      targs foreach resolveValueType
      vargs.foreach(resolve)
      bargs.foreach(resolve)

    case source.Call(target, targs, vargs, bargs, _) =>
      Context.focusing(target) {
        case source.IdTarget(id)     => Context.resolveFunctionCalltarget(id)
        case source.ExprTarget(expr) => resolve(expr)
      }
      targs foreach resolveValueType
      vargs.foreach(resolve)
      bargs.foreach(resolve)

    case source.Var(id, _) => Context.resolveVar(id)

    case source.Assign(id, expr, _) =>
      Context.resolveVar(id) match {
        case _: VarBinder | _: RegBinder => ()
        case _: ValBinder | _: ValueParam => Context.error(pretty"Can only assign to mutable variables, but ${id.name} is a constant.")
        case y: Wildcard => Context.error(s"Trying to assign to a wildcard, which is not allowed.")
        case _ => Context.error(s"Can only assign to mutable variables.")
      }
      resolve(expr)
  }

  /**
   * Track the current top-level definition (if any)
   */
  def withDefinition[T](d: Def)(block: Def => T)(using Context): T =
    val defs = parentDefinitions.value
    parentDefinitions.withValue(d :: defs) {
      Context.focusing(d)(block)
    }

  // TODO move away
  def resolveFields(params: List[source.ValueParam], constructor: Constructor, defineAccessors: Boolean)(using Context): List[Field] = {
    val vps = Context scoped {
      // Bind the type parameters
      constructor.tparams.foreach { t => Context.bind(t) }
      params map resolveNonfunctionValueParam
    }

    (vps zip params) map {
      case (paramSym, paramTree) =>
        val fieldId = paramTree.id.clone
        val name = Context.nameFor(fieldId)
        val fieldSym = Field(name, paramSym, constructor, paramTree)
        if (defineAccessors) {
          Context.define(fieldId, fieldSym)
        } else {
          Context.assignSymbol(fieldId, fieldSym)
        }
        fieldSym
    }
  }

  def resolve(h: source.Handler)(using Context): Unit = h match {
    case source.Handler(capability, impl, _) =>
      resolve(impl)
      capability.foreach { param =>
        Context.bind(resolve(param))
      }
  }

  def resolve(i: source.Implementation)(using Context): Unit = Context.focusing(i) {
    case source.Implementation(interface, clauses, _) =>
      // Resolve operation names when the interface is known.
      resolveBlockRef(interface).typeConstructor match {
        case eff: Interface =>
          clauses.foreach { clause => Context.at(clause) {
            val op = clause.id
            eff.operations.find { o => o.name.toString == op.name } match {
              case Some(opSym) => Context.assignSymbol(op, opSym)
              case None => Context.error(pretty"Operation ${op} is not part of interface ${eff}.")
            }
          }}
        case _: ErrorBlockType => ()
        case _: ExternInterface => Context.at(interface) { Context.abort("Expected an interface") }
      }

      // Resolve parameters and bodies independently of interface resolution.
      clauses.foreach {
        case clause @ source.OpClause(op, tparams, vparams, bparams, ret, body, resumeId, _) => Context.at(clause) {
          Context scoped {
            val tps = tparams.map(resolve)
            val vps = vparams.map(resolve)
            val bps = bparams.map(resolve)
            Context.bindValues(vps)
            Context.bindBlocks(bps)
            Context.define(resumeId, ResumeParam(clause))
            resolve(body)
          }
        }
      }
  }

  /**
   * Resolve Parameters as part of resolving function signatures
   *
   * Since we annotate functions and effect declarations with resolved types, we need to
   * resolve the parameters.
   *
   * Importantly, resolving them will *not* add the parameters as binding occurence in the current scope.
   * This is done separately by means of `bind`
   */
  def resolve(params: List[source.Param])(using Context): List[Param] =
    params map resolve

  def resolve(param: source.Param)(using Context): Param = param match {
    case p: source.ValueParam => resolve(p)
    case p: source.BlockParam => resolve(p)
  }

  /**
   * Used for fields where "please wrap this in braces" is not good advice to be told by [[resolveValueType]].
   */
  def resolveNonfunctionValueParam(p: source.ValueParam)(using Context): ValueParam = {
    val sym = ValueParam(Name(p.id), p.tpe.map(tpe => resolveValueType(tpe, isParam = false)), p.isImplicit, decl = p)
    Context.assignSymbol(p.id, sym)
    sym
  }

  def resolve(p: source.ValueParam)(using Context): ValueParam = {
    val sym = ValueParam(Name(p.id), p.tpe.map(tpe => resolveValueType(tpe, isParam = true)), p.isImplicit, decl = p)
    Context.assignSymbol(p.id, sym)
    sym
  }
  def resolve(p: source.BlockParam)(using Context): BlockParam = {
    val name = Name(p.id)
    val sym: BlockParam = BlockParam(name, p.tpe.map { tpe => resolveBlockType(tpe, isParam = true) }, CaptureParam(name), p.isImplicit, p)
    Context.assignSymbol(p.id, sym)
    sym
  }

  def resolve(m: source.MatchClause)(using Context): Unit = Context.focusing(m) {
    case source.MatchClause(pattern, guards, body, _) =>
      Context scoped {
        val ps = resolve(pattern)
        // variables bound by patterns are available in the guards.
        ps.foreach { Context.bind }
        guards.foreach { resolve }

        // wellformedness: only linear patterns
        var names: Set[Name] = Set.empty
        ps foreach { p =>
          if (names contains p.name)
            Context.error(pp"Patterns have to be linear: names can only occur once, but ${p.name} shows up multiple times.")

          val cs = Context.allConstructorsFor(p.name)
          if (cs.nonEmpty) {
            Context.warning(pretty"Pattern binds variable ${p.name}.") {
              help(pretty"Maybe you meant to match on equally named constructor of type ${cs.head.tpe}?")
            }
          }
          names = names + p.name
        }

        Context scoped {
          resolve(body)
        }
      }
  }

  /**
   * Resolve pattern matching
   *
   * Returns the value params it binds, type params are directly defined in the current scope
   */
  def resolve(p: source.MatchPattern)(using Context): List[ValueParam] = p match {
    case source.IgnorePattern(_)     => Nil
    case source.LiteralPattern(lit, _) => Nil
    case source.AnyPattern(id, _) =>
      val p = ValueParam(Name(id), None, isImplicit = false, decl = id)
      Context.assignSymbol(id, p)
      List(p)
    case source.TagPattern(id, tparams, patterns, _) =>
      Context.resolveTerm(id) match {
        case symbol: Constructor => ()
        case _ => Context.at(id) {
          Context.error("Can only pattern match on constructors of data types.")
        }
      }
      tparams.foreach { resolve }
      patterns.flatMap { resolve }
    case source.MultiPattern(patterns, _) =>
      patterns.flatMap { resolve }
  }

  def resolve(p: source.MatchGuard)(using Context): Unit = p match {
    case MatchGuard.BooleanGuard(condition, _) => resolve(condition)
    case MatchGuard.PatternGuard(scrutinee, pattern, _) =>
      resolve(scrutinee)
      val ps = resolve(pattern)
      ps.foreach { Context.bind }
  }

  /**
   * Resolve Types
   *
   * resolving a type means reconstructing the composite type (e.g. Effectful, ...) from
   * symbols, instead of trees.
   *
   * We de-alias on-the-fly in Namer so that aliases can never show up again in the remaining compiler.
   * This way error messages might suffer; however it simplifies the compiler a lot.
   */
  def resolveValueType(tpe: source.ValueType, isParam: Boolean = false)(using Context): ValueType = resolvingType(tpe) {
    case source.TypeRef(id, args, span) => Context.resolveType(id) match {
      case constructor: TypeConstructor => ValueTypeApp(constructor, args.unspan.map(resolveValueType))
      case id: TypeVar =>
        if (args.nonEmpty) {
          Context.error(pretty"Type variables cannot be applied, but received ${args.size} arguments.")
        }
        ValueTypeRef(id)
      case TypeAlias(name, tparams, tpe, _) =>
        val targs = args.map(resolveValueType)
        if (tparams.size != targs.size) {
          Context.error(pretty"Type alias ${name} expects ${tparams.size} type arguments, but got ${targs.size}.")
        }
        val missing = tparams.drop(targs.size).map { _ => ValueTypeApp(ErrorValueType(), Nil) }
        Substitutions.types(tparams, targs.unspan ++ missing).substitute(tpe)
      case other =>
        Context.error(pretty"Expected value type, but got block type ${other}.") {
          other match {
            case constructor: BlockTypeConstructor =>
              help(pretty"Did you mean to box the interface ${constructor}, i.e. `${other} at {}`?")
            case _ => ()
          }
        }

        // Dummy value type in order to aggregate more errors (see #947)
        ValueTypeApp(ErrorValueType(), Nil)
    }
    case source.ValueTypeTree(tpe, _) =>
      tpe
    // TODO reconsider reusing the same set for terms and types...
    case source.BoxedType(tpe, capt, _) =>
      BoxedType(resolveBlockType(tpe), resolve(capt))
    case other =>
      Context.error(pretty"Expected value type, but got ${describeType(other)}.") {
        other match {
          case funTpe: source.FunctionType =>
            if isParam then help(pretty"Did you mean to use braces in order to receive a block type `${funTpe.sourceOf}`?")
            help(pretty"Did you mean to use a first-class, boxed function type `${funTpe.sourceOf} at {}`?")
          case source.Effectful(source.FunctionType(tparams, vparams, bparams, result, funEffects, _), effects, span ) =>
            val combinedEffects = prettySourceEffectSet(funEffects.effs.toSet ++ effects.effs.toSet)
            help(pretty"A function type cannot have multiple effect sets, did you mean to use `/ ${combinedEffects}` instead of `/ ${funEffects.sourceOf} / ${effects.sourceOf}`?")
          case source.Effectful(source.BoxedType(tpe@source.FunctionType(tparams, vparams, bparams, result, funEffects, _), capt, _), effects, span) =>
            help(pretty"Did you want to write a boxed type with effects, `${tpe.sourceOf} / ${effects.sourceOf} at ${capt.sourceOf}`?")
          case source.Effectful(innerTpe, eff, span) =>
            if isParam then help(pretty"Did you mean to use braces and a function type `() => ${innerTpe.sourceOf} / ${eff.sourceOf}`?")
            help(pretty"Did you mean to use a first-class, boxed type `() => ${innerTpe.sourceOf} at {} / ${eff.sourceOf}`?")
          case _ => ()
        }
      }

      // Dummy value type in order to aggregate more errors (see #947)
      ValueTypeApp(ErrorValueType(), Nil)
  }
  def resolveValueType(tpe: source.ValueType)(using Context): ValueType = resolveValueType(tpe, isParam = false)

  def resolveBlockType(tpe: source.BlockType, isParam: Boolean = false)(using Context): BlockType = resolvingType(tpe) {
    case t: source.FunctionType  => resolve(t)
    case t: source.BlockTypeTree => t.eff
    case t: source.TypeRef => resolveBlockRef(t)
    case other =>
      Context.error(pretty"Expected block type, but got ${describeType(other)}.") {
        other match
          case source.BoxedType(innerTpe, eff, _) =>
            if isParam then help(pretty"Did you mean to use parentheses in order to receive a value type ${other.sourceOf}?")
            help(pretty"Did you mean to use the block type ${innerTpe.sourceOf} without 'at ${eff.sourceOf}'?")
          case source.Effectful(source.FunctionType(tparams, vparams, bparams, result, funEffects, _), effects, span) =>
            val combinedEffects = prettySourceEffectSet(funEffects.effs.toSet ++ effects.effs.toSet)
            help(pretty"A function type cannot have multiple effect sets, did you mean to use `/ ${combinedEffects}` instead of `/ ${funEffects.sourceOf} / ${effects.sourceOf}`?")
          case source.Effectful(source.BoxedType(tpe @ source.FunctionType(tparams, vparams, bparams, result, funEffects, _), capt, _), effects, span) =>
            help(pretty"Did you want to write a boxed type with effects, `${tpe.sourceOf} / ${effects.sourceOf} at ${capt.sourceOf}`?")
          case source.Effectful(innerTpe, effs, span) =>
            // NOTE: We could use `isParam` to write a more precise message, but what exactly would it be?
            help(pretty"Did you mean to use a function type () => ${innerTpe.sourceOf} / ${effs.sourceOf}?")
          case _ => ()
      }

      // Dummy interface type in order to aggregate more errors (see #947)
      InterfaceType(ErrorBlockType(), Nil)
  }
  def resolveBlockType(tpe: source.BlockType)(using Context): BlockType = resolveBlockType(tpe, isParam = false)

  def resolve(funTpe: source.FunctionType)(using Context): FunctionType = resolvingType(funTpe) {
    /**
     * TODO share code with [[typer.Typer.makeFunctionType]]
     */
    case source.FunctionType(tparams, vparams, bparams, ret, effects, _) => Context scoped {
      val tps = tparams.map(resolve)
      val vps = vparams.map(resolveValueType)

      val bps = bparams.unspan.map {
        case (id, tpe) => Tracked(CaptureParam(id.map(Name.apply).getOrElse(NoName)), resolveBlockType(tpe))
      }
      val effs = resolve(effects)
      (bps.map(_.capture) ++ effs.captures) foreach Context.bind

      FunctionType(tps.unspan, vps.unspan, bps, resolveValueType(ret), effs)
    }
  }

  def resolveBlockRef(tpe: source.TypeRef)(using Context): InterfaceType = resolvingType(tpe) { tpe =>
    resolveWithAliases(tpe) match {
      case resolved :: Nil => resolved
      case Nil =>
        Context.error("Expected a single interface type, not an empty effect set.")
        InterfaceType(ErrorBlockType(decl = tpe), Nil)
      case _ =>
        Context.error("Expected a single interface type, arbitrary effect aliases are not allowed.")
        InterfaceType(ErrorBlockType(decl = tpe), Nil)
    }
  }

  /**
   * Resolves a block reference into an interface type, potentially with effect aliases on the top level
   */
  def resolveWithAliases(tpe: source.TypeRef)(using Context): List[InterfaceType] = Context.at(tpe) {
    val resolved: List[InterfaceType] = tpe match {
      case source.TypeRef(id, args, span) => Context.resolveType(id) match {
        case EffectAlias(name, tparams, effs, _) =>
          if (tparams.size != args.size) {
            Context.error(pretty"Effect alias ${name} expects ${tparams.size} type arguments, but got ${args.size}.")
          }
          val targs = args.map(resolveValueType)
          val subst = Substitutions.types(tparams, targs.unspan)
          effs.map(subst.substitute)
        case i: BlockTypeConstructor => List(InterfaceType(i, args.unspan.map(resolveValueType)))
        case other =>
          Context.error(pretty"Expected an interface type, but got value type ${other}.")
          // Dummy interface type in order to aggregate more errors (see #947)
          List(InterfaceType(ErrorBlockType(), Nil))
      }
    }
    resolved.foreach(kinds.wellformed)
    resolved
  }

  def resolve(tpe: source.Effects)(using Context): Effects = Effects.declared(resolveTypes(tpe))

  def resolveTypes(tpe: source.Effects)(using Context): List[InterfaceType] =
    distinctTypes(tpe.effs.flatMap(resolveWithAliases))

  def resolve(e: source.Effectful)(using Context): (ValueType, Effects) =
    (resolveValueType(e.tpe), resolve(e.eff))

  def resolve(capt: source.CaptureSet)(using Context): CaptureSet = Context.at(capt) {
    val captResolved = CaptureSet(capt.captures.map { Context.resolveCapture }.toSet)
    Context.annotateResolvedCapture(capt)(captResolved)
    captResolved
  }

  /**
   * Resolves type variables, term vars are resolved as part of resolve(tree: Tree)
   */
  def resolve(id: Id)(using Context): TypeParam = Context.at(id) {
    val sym: TypeParam = TypeParam(Name(id), id)
    Context.define(id, sym)
    sym
  }

  def resolvingType[T <: source.Type, R <: symbols.Type](tpe: T)(f: T => R)(using Context): R = Context.at(tpe) {
    val res = f(tpe)
    Context.annotateResolvedType(tpe)(res)
    kinds.wellformed(res)
    res
  }

  // Used for nice error messages in Namer.resolve{Block,Value}Type.
  private def describeType(t: source.Type)(using Context): String = t match {
    case _: source.TypeRef => s"a type reference ${t.sourceOf}"
    case _: source.BoxedType => s"a boxed type ${t.sourceOf}"
    case _: source.FunctionType => s"a second-class function type ${t.sourceOf}"
    case _: source.Effectful => s"a type-and-effect annotation ${t.sourceOf}"

    // THESE TWO SHOULD NEVER BE USER-VISIBLE!
    case source.ValueTypeTree(tpe, _) => s"a value type tree ${tpe}"
    case source.BlockTypeTree(eff, _) => s"a block type tree ${eff}"
  }

  private def prettySourceEffectSet(effects: Set[source.TypeRef])(using Context) =
    effects.toList.map { _.sourceOf } match {
      case List(eff) => eff
      case Nil => "{}"
      case many => many.mkString("{", ", ", "}")
    }

  /**
   * Generate a fresh hole id that is unique in the current module.
   * Ideally, this id should be somewhat stable wrt. edits to the source code.
   * For this, we use the name of the current top-level definition, disambiguated by a counter that increments in
   * depth-first order as Namer traverses the syntax tree.
   */
  private def freshHoleId: String = {
    val prefix = parentDefinitions.value match {
      case Nil => "hole"
      case nonempty => nonempty.reverse.map(_.id.name).mkString("_")
    }
    val count = holeCount.getOrElseUpdate(prefix, 0)
    holeCount(prefix) = count + 1
    s"${prefix}${count}"
  }
}

/**
 * Environment Utils -- we use a mutable cell to express adding definitions more easily
 */
trait NamerOps extends ContextOps { Context: Context =>
  /**
   * The state of the namer phase
   */
  private var scope: Scoping = scala.compiletime.uninitialized

  private[namer] def initNamerstate(s: Scoping): Unit = {
    annotate(Annotations.HolesForFile, module.source, Nil)
    scope = s
  }

  /**
   * Override the dynamically scoped `in` to also reset namer state.
   * This is important since dependencies are resolved in a stack-like manner.
   */
  override def in[T](block: => T): T = {
    val before = scope
    try super.in(block) finally scope = before
  }

  private[namer] def nameFor(id: IdDef): Name = {
    val fullPath = scope.path.toList.flatten ++ id.path
    if fullPath.isEmpty
      then LocalName(id.name)
      else QualifiedName(fullPath, id.name)
  }

  /**
   * Imports the defaults of every type that `tpe` names, from the module declaring it:
   * an importer can name such a type through an alias without importing that module.
   */
  private[namer] def importDefaultsOf(tpe: ValueType): Unit = tpe match {
    case ValueTypeApp(constructor, args) =>
      constructor.decl match {
        // built-in types (`NoSource`) and the module's own types have no defaults to bring along
        case decl if decl != source.NoSource && decl.span.source != module.source =>
          val home = moduleOf(decl.span.source)
          val path = "default" :: (constructor.name.path.drop(home.namespace.size) :+ constructor.name.name)
          val instances = path.foldLeft(Option(home.defaults)) { (bindings, segment) => bindings.flatMap(_.getNamespace(segment)) }
          instances.foreach { bindings =>
            bindings.terms.foreach { (name, syms) => syms.foreach { sym => scope.importDefault(path, name, sym) } }
          }
        case _ => ()
      }
      args.foreach(importDefaultsOf)
    case ValueTypeRef(_) => ()
    case BoxedType(_, _) => ()
  }

  /** Whether we are at the top level of the module or in a namespace */
  private[namer] def isToplevel: Boolean = scope.path.isDefined

  private[namer] def requireToplevel(kind: String): Unit =
    if (!isToplevel) {
      Context.error(s"${kind} declarations are only allowed on the toplevel of a module or in a namespace.")
    }

  private[namer] def requireNotToplevel(kind: String): Unit =
    if (isToplevel) {
      Context.error(s"${kind} declarations are not allowed on the toplevel of a module or in a namespace.")
    }

  // Name Binding and Resolution
  // ===========================
  inline private[namer] def defineInPaths(path: List[String], inline baseCase: => Unit): Unit = {
    def defineInPath(p: List[String]): Unit = p match {
      case Nil => baseCase
      case ns :: rest => namespace(ns) { defineInPath(rest) }
    }

    // define in all suffixes
    path.tails.foreach { suffix =>
      defineInPath(suffix)
    }
  }

  private[namer] def define(id: Id, s: TermSymbol): Unit = {
    assignSymbol(id, s)
    if (id.path.headOption.contains("default")) scope.defineDefault(id.path, id.name, s)
    else defineInPaths(id.path, scope.define(id.name, s))
  }

  private[namer] def define(id: Id, s: TypeSymbol): Unit = {
    assignSymbol(id, s)
    if (id.name == "default" || id.path.headOption.contains("default")) {
      error(pretty"`default` is reserved for default definitions, so a type cannot be called or declared under it.")
    }
    defineInPaths(id.path, scope.define(id.name, s))
  }

  private[namer] def bind(s: Capture): Unit = bind(s.name.name, s)

  private[namer] def bind(name: String, s: Capture): Unit = scope.define(name, s)

  private[namer] def bind(s: TermSymbol): Unit =
    defineInPaths(s.name.path, scope.define(s.name.name, s))

  private[namer] def bind(s: TypeSymbol): Unit =
    defineInPaths(s.name.path, scope.define(s.name.name, s))

  private[namer] def bindParams(params: List[Param]) =
    params.foreach { p => bind(p) }

  private[namer] def bindValues(params: List[ValueParam]) =
    params.foreach { p => bind(p) }

  private[namer] def bindValues(params: Many[ValueParam]): Unit =
    bindValues(params.unspan)

  private[namer] def bindBlocks(params: List[BlockParam]) =
    // bind the block parameter as a term
    params.foreach { bindBlock }

  private[namer] def bindBlocks(params: Many[BlockParam]): Unit =
    bindBlocks(params.unspan)

  private[namer] def bindBlock(p: TrackedParam) = {
    // bind the block parameter as a term
    bind(p)
    bind(p.capture)
  }
  private[namer] def bindBlock(name: String, p: TrackedParam) = {
    scope.define(name, p)
    scope.define(name, p.capture)
  }

  private[namer] def importSelfAs(path: List[String]): Unit = {
    scope.importAs(scope.exports, path)
    scope.importDefaultsAs(scope.ownDefaults, path)
  }

  /**
   * Tries to find a _unique_ term symbol in the current scope under name id.
   * Stores a binding in the symbol table
   */
  private[namer] def resolveTerm(id: IdRef): TermSymbol = at(id) {
    val sym = scope.lookupFirstTerm(id)
    assignSymbol(id, sym)
    sym
  }

  private[namer] def addHole(h: Hole): Unit =
    val src = module.source
    val holesSoFar = annotationOption(Annotations.HolesForFile, src).getOrElse(Nil)
    annotate(Annotations.HolesForFile, src, holesSoFar :+ (h, scope.scope))

  private[namer] def allConstructorsFor(name: Name): Set[Constructor] = name match {
    case NoName => panic("Constructor needs to be named")
    case LocalName(name) => scope.allTermsFor(Nil, name).collect {
      case c: Constructor => c
    }
    case QualifiedName(prefix, name) => scope.allTermsFor(prefix, name).collect {
      case c: Constructor => c
    }
  }

  private[namer] def resolveAny(id: IdRef): Symbol = at(id) {
    val sym = scope.lookupFirst(id.path, id.name)
    assignSymbol(id, sym)
    sym
  }

  // values are candidates too, but do not shadow: a value that does not take `x` leaves `f` to outer scopes
  private[namer] def resolveReceiverCall(id: IdRef): Unit = at(id) {
    assignSymbol(id, CallTarget(scope.lookupOverloaded(id, _ => true).filterNot(_.isEmpty), Some(scope.scope)))
  }

  /**
   * Resolves a potentially overloaded function call
   */
  private[namer] def resolveFunctionCalltarget(id: IdRef): Unit = at(id) {
    val candidates = scope.lookupOverloaded(id, term => !term.isInstanceOf[Operation])

    resolveFunctionCalltarget(id, candidates) match {
      case Left(value) =>
        assignSymbol(id, value)
      case Right(blocks) =>
        if (blocks.isEmpty) {
          val ops = scope.lookupOperation(id.path, id.name).flatten

          error(pretty"Cannot find a function named `${id}`.") {
            ops.foreach { op =>
              help(pretty"There is an equally named effect operation ${op} of interface ${op.interface}. Use syntax `do ${id}()` to call it.")
            }
            if (ops.isEmpty) scope.explainMissingTerm(id)
          }
        }
        assignSymbol(id, CallTarget(blocks, Some(scope.scope)))
    }
  }

  /**
   * This function implements the scoping rules for blocks and values.
   *
   * 1) A single value in the tightest scope shadows blocks.
   *    i.e. { def foo() = ...; { val foo = ...; >>>foo<<< }}
   *    refers to the value foo
   *
   * 2) If the tighest scope contains blocks, then we will ignore all values
   *    and resolve to an overloaded target.
   */
  @tailrec
  private[effekt] final def resolveFunctionCalltarget(id: IdRef, candidates: List[Set[TermSymbol]]): Either[TermSymbol, List[Set[BlockSymbol]]] =

    // Mutable variables are treated as values, not as blocks. Maybe we should change the representation.
    def isValue(t: TermSymbol): Boolean = t.isInstanceOf[ValueSymbol] || t.isInstanceOf[RefBinder]
    def isBlock(t: TermSymbol): Boolean = t.isInstanceOf[BlockSymbol] && !t.isInstanceOf[RefBinder]

    candidates match {
      case Nil => Right(Nil)

      // should not occur by construction
      case terms :: rest if terms.isEmpty => resolveFunctionCalltarget(id, rest)

      case terms :: rest if terms.forall(isBlock) =>
        Right(candidates.map { scope => scope.collect { case b: BlockSymbol => b }}.filterNot(_.isEmpty))

      case terms :: rest if terms.exists(isValue) =>
        if (terms.exists(isBlock)) {
          panic("Should not happen by construction.")
        }
        // it is only a SINGLE value in the current scope => take it. It shadows blocks.
        if (terms.size == 1) {
          Left(terms.head)
        } else {
          abort(pretty"Multiple values with the same name $id in one scope. Values cannot be overloaded.")
        }

      case _ => panic("Should not happen")
    }

  /**
   * Resolves a potentially overloaded call to an effect
   */
  private[namer] def resolveEffectCall(id: IdRef): Unit = at(id) {

    val syms = scope.lookupOperation(id.path, id.name)

    if (syms.nonEmpty) {
      val bsyms = syms.asInstanceOf[List[Set[BlockSymbol]]]
      assignSymbol(id, CallTarget(bsyms, Some(scope.scope)))
    } else {
      error(pretty"Cannot resolve effect operation ${id}")
    }
  }

  /**
   * Variables have to be resolved uniquely
   */
  private[namer] def resolveVar(id: IdRef): TermSymbol = resolveTerm(id) match {
    case b: BlockParam => b
    case other         => other
  }

  private[namer] def resolveType(id: IdRef): TypeSymbol = at(id) {
    val sym = scope.lookupType(id)
    assignSymbol(id, sym)
    sym
  }

  private[namer] def resolveCapture(id: IdRef): Capture = at(id) {
    val sym = scope.lookupCapture(id)
    assignSymbol(id, sym)
    sym
  }

  private[namer] def scoped[R](block: => R): R = Context in {
    scope.scoped { block }
  }

  private[namer] def scopedWithName[R](name: String)(block: => R): R = Context in {
    scope.scoped(name, block)
  }

  private[namer] def namespace[R](name: String)(block: => R): R = Context in {
    scope.namespace(name) { block }
  }
}
