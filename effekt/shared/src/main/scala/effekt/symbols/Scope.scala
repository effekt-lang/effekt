package effekt
package symbols

import effekt.source.IdRef
import effekt.util.messages.{ErrorMessageReifier, ErrorReporter, StructuredMessage, Subdiagnostics, help, note, suggestion}

/**
 * An immutable container of bindings.
 */
case class Bindings(
  terms: Map[String, Set[TermSymbol]] = Map.empty,
  types: Map[String, TypeSymbol] = Map.empty,
  captures: Map[String, Set[Capture]] = Map.empty,
  namespaces: Map[String, Bindings] = Map.empty
) {

  def importAll(other: Bindings): Bindings = other match {
    case Bindings(terms2, types2, captures2, namespaces2) =>
      val withTerms = terms2.foldLeft(this) {
        case (ns, (name, syms)) =>
          syms.foldLeft(ns) { (ns2, sym) =>
            ns2.addTerm(name, sym)
          }
      }
      val withTypes = types2.foldLeft(withTerms) {
        case (ns, (name, tpe)) =>
          ns.setType(name, tpe)
      }
      val withCaptures = captures2.foldLeft(withTypes) {
        case (ns, (name, capts)) =>
          capts.foldLeft(ns) { (ns2, capt) =>
            ns2.addCapture(name, capt)
          }
      }
      namespaces2.foldLeft(withCaptures) {
        case (ns, (name, otherNs)) =>
          ns.updateNamespace(name, _.importAll(otherNs))
      }
  }

  def addTerm(name: String, sym: TermSymbol): Bindings =
    copy(terms = terms.updated(name, terms.getOrElse(name, Set.empty) + sym))

  def setType(name: String, sym: TypeSymbol): Bindings =
    copy(types = types.updated(name, sym))

  def addCapture(name: String, capt: Capture): Bindings =
    copy(captures = captures.updated(name, captures.getOrElse(name, Set.empty) + capt))

  def updateNamespace(name: String, f: Bindings => Bindings): Bindings =
    copy(namespaces = namespaces.updated(name, f(namespaces.getOrElse(name, Bindings.empty))))

  def getNamespace(name: String): Option[Bindings] =
    namespaces.get(name)
}

object Bindings {
  /** Applies `f` to the namespace at `path` within `ns` (creating it if needed) */
  def within(ns: Bindings, path: List[String])(f: Bindings => Bindings): Bindings = path match {
    case segment :: rest => ns.updateNamespace(segment, child => within(child, rest)(f))
    case Nil => f(ns)
  }

  val empty: Bindings = Bindings()
}

object scopes {

  enum Scope {
    /**
     * The toplevel global scope ("project scope")
     *
     * Lookup goes through the module's own `bindings`, then its `imports`, then the `defaults`:
     * the definitions declared under `default::`, of this module and of the imported ones
     */
    case Global(imports: Bindings, defaults: Bindings, bindings: Bindings)

    /**
     * A scope introducing a new namespace
     */
    case Named(name: String, bindings: Bindings, outer: Scope)

    /**
     * A local scope introduced by functions, blocks, etc.
     */
    case Local(name: Option[String], imports: Bindings, bindings: Bindings, outer: Scope, override val ended: List[TermSymbol] = Nil)

    /**
     * All scopes introduce (mutable) namespaces for their bindings
     */
    def bindings: Bindings

    /** The terms whose scope has ended within this scope */
    def ended: List[TermSymbol] = Nil

    def imports(using E: ErrorReporter): Bindings = this match {
      case s: Scope.Named => E.abort("Can only import at the top of a file or function definition.")
      case s@Scope.Global(imports, _, bindings) => imports
      case s@Scope.Local(_, imports, bindings, outer, _) => imports
    }

    /**
     * Return a new Scope with `newBindings`.
     */
    def withBindings(newBindings: Bindings): Scope = this match {
      case g@Global(_, _, _) => g.copy(bindings = newBindings)
      case n@Named(_, _, _) =>
        // Changing the bindings in a namespace requires us to update the outer scope(s) to point to the new bindings as well.
        val updatedOuter = updateOuterScopes(n.outer, n.name, newBindings)
        Named(n.name, newBindings, updatedOuter)
      case l@Local(_, _, _, _, _) => l.copy(bindings = newBindings)
    }

    /** Record terms whose scope has ended, provided this scope keeps them */
    def withEnded(terms: List[TermSymbol]): Scope = this match {
      case l: Local => l.copy(ended = terms ++ l.ended)
      case other => other
    }

    /**
     * Update the outer scope so that in its `bindings.namespaces` map the entry `key -> childBindings` is updated.
     * Returns the current scope with the updated outer scope.
     */
    private def updateOuterScopes(current: Scope, key: String, childBindings: Bindings): Scope = current match {
      case g: Global =>
        val updatedBindings = g.bindings.copy(namespaces = g.bindings.namespaces.updated(key, childBindings))
        Global(g.imports, g.defaults, updatedBindings)

      case n: Named =>
        val updatedBindings = n.bindings.copy(namespaces = n.bindings.namespaces.updated(key, childBindings))
        val updatedOuter = updateOuterScopes(n.outer, n.name, updatedBindings)
        Named(n.name, updatedBindings, updatedOuter)

      case l: Local =>
        val updatedOuter = updateOuterScopes(l.outer, key, childBindings)
        Local(l.name, l.imports, l.bindings, updatedOuter)
    }

    /**
     * Return a new Scope with `newImports`.
     */
    def withImports(newImports: Bindings): Scope = this match {
      case g@Global(_, _, _) => g.copy(imports = newImports)
      case n@Named(_, _, _) => throw new IllegalStateException("Cannot change imports in a named scope")
      case l@Local(_, _, _, _, _) => l.copy(imports = newImports)
    }

    /**
     * Returns a new scope with the `newNamespaces`
     */
    def withNamespaces(newNamespaces: Map[String, Bindings]): Scope = {
      val updatedBindings = bindings.copy(namespaces = newNamespaces)
      withBindings(updatedBindings)
    }
  }


  def all[T](path: List[String], scope: Scope)(select: Bindings => T): List[T] = {
    def qualified(path: List[String], bindings: Bindings): List[T] = path match {
      case Nil => select(bindings) :: Nil
      case pathSegment :: rest => bindings.namespaces.get(pathSegment).toList.flatMap {
        namespace => qualified(rest, namespace)
      }
    }

    scope match {
      case Scope.Global(imports, defaults, bindings) =>
        qualified(path, bindings) ++ qualified(path, imports) ++ qualified(path, defaults)
      case Scope.Named(name, bindings, outer) =>
        qualified(path, bindings) ++ all(path, outer)(select)
      case Scope.Local(_, imports, bindings, outer, _) =>
        qualified(path, bindings) ++ qualified(path, imports) ++ all(path, outer)(select)
    }
  }

  /** The terms visible at `path` in `scope`, by scope (nearest first) */
  def visibleTerms(path: List[String], scope: Scope): List[List[(String, Set[TermSymbol])]] =
    all(path, scope) { bindings => bindings.terms.toList.sortBy { case (name, _) => name } }

  /** The terms whose scope has ended within the current top-level definition, the latest first */
  def endedTerms(scope: Scope): List[TermSymbol] = scope match {
    case l: Scope.Local => l.ended ++ endedTerms(l.outer)
    case _ => Nil
  }

  /** The latest term named `id` whose scope has ended, if `id` is unqualified */
  def endedTerm(id: IdRef, scope: Scope): Option[TermSymbol] =
    if (id.path.isEmpty) endedTerms(scope).find { sym => sym.name.name == id.name } else None

  /** Notes where a term whose scope has ended is bound */
  def noteEnded(binder: TermSymbol)(using Subdiagnostics): Unit = {
    // position at the name of the binder, as opposed to its whole definition
    val at = binder.decl match {
      case d: source.Definition => d.id.span
      case tree => tree.span
    }
    note(pretty"There is a `${binder.name}` bound here, but not in the current scope.", Some(at))
  }

  case class Scoping(modulePath: List[String], var scope: Scope) {

    // the defaults this module declares (what it exports to the default layer of its importers)
    var ownDefaults: Bindings = Bindings.empty

    def importAs(bindings: Bindings, path: List[String])(using E: ErrorReporter): Unit =
      scope = scope.withImports(Bindings.within(scope.imports, path)(_.importAll(bindings)))

    /** Imports `defaults` under `path` into the default layer */
    def importDefaultsAs(defaults: Bindings, path: List[String])(using E: ErrorReporter): Unit = scope match {
      case g: Scope.Global => scope = g.copy(defaults = Bindings.within(g.defaults, path)(_.importAll(defaults)))
      case _ => ()
    }

    /** Declares `sym` as a default, under every suffix of `path` (as `defineInPaths` does for other definitions) */
    def defineDefault(path: List[String], name: String, sym: TermSymbol)(using E: ErrorReporter): Unit = scope match {
      case g: Scope.Global =>
        requireValueOrBlock(name, sym, g.defaults.terms.getOrElse(name, Set.empty))
        scope = g.copy(defaults = withDefault(g.defaults, path, name, sym))
        ownDefaults = withDefault(ownDefaults, path, name, sym)
      case _ => E.abort(pp"A default must be declared at the top level of a module.")
    }

    /** Imports `sym` into the default layer as its module declares it, without exporting it */
    def importDefault(path: List[String], name: String, sym: TermSymbol): Unit = scope match {
      case g: Scope.Global => scope = g.copy(defaults = withDefault(g.defaults, path, name, sym))
      case _ => ()
    }

    // `sym` under every suffix of `path`
    private def withDefault(defaults: Bindings, path: List[String], name: String, sym: TermSymbol): Bindings =
      path.tails.foldLeft(defaults) { (ns, suffix) => Bindings.within(ns, suffix)(_.addTerm(name, sym)) }

    // TODO check shadowing etc. Also here concrete functions will *always* shadow imports,
    //   regardless of the order of importing / defining.
    def importAll(imports: Bindings)(using E: ErrorReporter): Unit = {
      scope = scope.withImports(scope.imports.importAll(imports))
    }

    /**
     * Defines the scoping rules by searching with [[ search ]] in an
     * inside-out manner through all nested scopes.
     */
    private def first[T](path: List[String], scope: Scope)(select: Bindings => Option[T]): Option[T] =

      def qualified(path: List[String], bindings: Bindings): Option[T] = path match {
        case Nil => select(bindings)
        case pathSegment :: rest => bindings.namespaces.get(pathSegment).flatMap {
          namespace => qualified(rest, namespace)
        }
      }

      scope match {
        case Scope.Global(imports, defaults, bindings) =>
          qualified(path, bindings) orElse qualified(path, imports) orElse qualified(path, defaults)
        case Scope.Named(name, bindings, outer) =>
          qualified(path, bindings) orElse first(path, outer)(select)
        case Scope.Local(_, imports, bindings, outer, _) =>
          qualified(path, bindings) orElse qualified(path, imports) orElse first(path, outer)(select)
      }

    /**
     * Searches the nested scopes to find the first term.
     * Fails if:
     *   - there are multiple matching terms in the same scope
     *   - there a no matching terms at all
     */
    def lookupFirstTerm(id: IdRef)(using E: ErrorReporter): TermSymbol =
      lookupFirstTermOption(id) getOrElse { E.abort(pretty"Could not resolve term ${id}") { explainMissingTerm(id) } }

    def lookupFirstTermOption(id: IdRef)(using E: ErrorReporter): Option[TermSymbol] =
      first(id.path, scope) { _.terms.get(id.name).map { syms =>
        if (syms.size > 1) E.abort(pp"Ambiguous reference to ${id}")
        else syms.head
      }}

    // a specific heuristic first, then the closest of the candidates given by scope (nearest first)
    private def didYouMean(nameNotFound: String, candidates: => Seq[Seq[String]], specificHeuristic: String => Option[StructuredMessage] = _ => None)(using Subdiagnostics): Unit =
      specificHeuristic(nameNotFound) orElse {
        suggestion(effekt.util.CloseMatches(nameNotFound, candidates)(identity).closest)
      } foreach { msg => help(msg) }

    def explainMissingTerm(id: IdRef)(using Subdiagnostics): Unit =
      endedTerm(id, scope) match {
        case Some(binder) => noteEnded(binder)
        case None => didYouMeanTerm(id)
      }

    /** Try to help with an unresolvable term that cannot be found by the closest term in scope */
    private def didYouMeanTerm(id: IdRef)(using Subdiagnostics): Unit =
      didYouMean(id.name, visibleTerms(id.path, scope).map { terms => terms.map { case (name, _) => name } }, didYouMeanTermHeuristic)

    // literals are keywords, not terms in scope; suggest `None()` only if it is in scope
    private def didYouMeanTermHeuristic(name: String): Option[StructuredMessage] = name match {
      case "True" | "TRUE" => suggestion(List("true"))
      case "False" | "FALSE" => suggestion(List("false"))
      case "null" | "nullptr" if first(Nil, scope) { _.terms.get("None") }.isDefined => suggestion(List("None()"))
      case _ => None
    }

    // NOTE: Most of these should be covered by the edit distance anyway...
    private def didYouMeanTypeHeuristic(name: String): Option[StructuredMessage] = name match {
      case "Boolean" | "boolean" => suggestion(List("Bool"))
      case "Str" | "str" => suggestion(List("String"))
      case "Integer" | "Int32" | "Int64" | "I32" | "I64" | "i32" | "i64" =>
        suggestion(List("Int"))
      case "UInt32" | "UInt64" | "UInt" | "U32" | "U64" | "u32" | "u64" =>
        Some(pretty"Effekt only supports signed integers, did you mean Int?")
      case "Int8" | "UInt8" | "I8" | "U8" | "i8" | "u8" =>
        Some(pretty"Did you mean Byte (8 bits) or Char (32 bits)?")
      case "Float" | "float" | "F64" | "F32" | "f64" | "f32" =>
        Some(pretty"Effekt only supports 64bit floating numbers, did you mean Double?")
      case "Maybe" | "maybe" => suggestion(List("Option"))
      case "Void" | "void" => suggestion(List("Unit"))
      case _ => None
    }

    def lookupType(id: IdRef)(using E: ErrorReporter): TypeSymbol =
      lookupTypeOption(id.path, id.name) getOrElse {
        // If we got here, we could not find an exact match.
        // But let's try and find a close one!
        def availableTypes = all(id.path, scope) {
          _.types.keys.toList.sorted
        }

        E.abort(pretty"Could not resolve type $id") {
          didYouMean(id.name, availableTypes, didYouMeanTypeHeuristic)
        }
      }

    def lookupTypeOption(path: List[String], name: String)(using E: ErrorReporter): Option[TypeSymbol] =
      first(path, scope) { _.types.get(name) }

    def lookupCapture(id: IdRef)(using E: ErrorReporter): Capture =
      first(id.path, scope) { 
        _.captures.get(id.name).map { capts =>
          if (capts.size > 1) E.abort(pp"Ambiguous reference to capture ${id}")
          else capts.head
        }
      } getOrElse E.abort(pp"Could not resolve capture ${id}")

    def lookupOverloaded(id: IdRef, filter: TermSymbol => Boolean)(using ErrorReporter): List[Set[TermSymbol]] =
      all(id.path, scope) { _.terms.getOrElse(id.name, Set.empty).filter(filter) }

    // the last element in the path can also be the type of the name.
    def lookupOperation(path: List[String], name: String)(using ErrorReporter): List[Set[Operation]] =
      all(path, scope) { namespace =>
        namespace.terms.getOrElse(name, Set.empty).collect { case op: Operation => op }
      }.filter { namespace => namespace.nonEmpty }

    // can be a term OR a type symbol
    def lookupFirst(path: List[String], name: String)(using E: ErrorReporter): Symbol =
      lookupFirstOption(path, name) getOrElse { E.abort(s"Could not resolve ${name}") }

    def lookupFirstOption(path: List[String], name: String)(using E: ErrorReporter): Option[Symbol] =
      first(path, scope) { bindings =>
          (bindings.terms.get(name).map(_.toList), bindings.types.get(name)) match {
            case (Some(List(t)), None) => Some(t)
            case (None, Some(t)) => Some(t)
            // give precedence to the type level effect, if an equally named effect op is in scope
            case (Some(List(t1: Operation)), Some(t2: Interface)) => Some(t2)
            case (Some(t1), Some(t2)) =>
              E.abort(s"Ambiguous reference to ${name}. Can refer to a term or a type.")
            case (None, None) => None
            case _            => E.abort(s"Ambiguous reference to ${name}.")
          }
      }

    def currentTermsFor(name: String): Set[TermSymbol] =
      scope.bindings.terms.getOrElse(name, Set.empty)

    def allTermsFor(path: List[String], name: String): Set[TermSymbol] =
      all(path, scope) { _.terms.getOrElse(name, Set.empty) }.flatten.toSet

    def define(name: String, sym: TermSymbol)(using E: ErrorReporter): Unit = {
      requireValueOrBlock(name, sym, currentTermsFor(name))
      scope = scope.withBindings(scope.bindings.addTerm(name, sym))
    }

    // a value and a block of the same name cannot be bound together
    private def requireValueOrBlock(name: String, sym: TermSymbol, termsInScope: Set[TermSymbol])(using E: ErrorReporter): Unit =
      sym match {
        case v: ValueSymbol =>
          if (termsInScope.exists(_.isInstanceOf[BlockSymbol])) {
            E.abort(s"Value ${name} has the same name as a block definition in the same scope, which is not allowed.")
          }
        case b: BlockSymbol =>
          if (termsInScope.exists(_.isInstanceOf[ValueSymbol])) {
            E.abort(s"Block ${name} has the same name as a value definition in the same scope, which is not allowed.")
          }
      }

    def define(name: String, sym: TypeSymbol)(using E: ErrorReporter): Unit =
      val bindings = scope.bindings
      if bindings.types.isDefinedAt(name) then
        E.error(pp"Type ${name} already defined in the current scope")

      lookupTypeOption(Nil, name).foreach { shadowed =>
        if sym.isInstanceOf[TypeVar] && !shadowed.isInstanceOf[TypeVar] then
          E.warning(pp"Type parameter ${name} shadows outer definition of ${sym}")
      }
      scope = scope.withBindings(bindings.setType(name, sym))

    def define(name: String, capt: Capture)(using ErrorReporter): Unit =
      scope = scope.withBindings(scope.bindings.addCapture(name, capt))

    def exports: Bindings = scope.bindings

    def scoped[R](name: String, block: => R): R = local(Some(name)) { block }

    def scoped[R](block: => R): R = local(None) { block }

    /** Runs `block` in a new local scope, whose terms have ended when it is left */
    private def local[R](name: Option[String])(block: => R): R = {
      val before = scope
      scope = Scope.Local(name, Bindings.empty, Bindings.empty, before)
      try { block } finally { scope = before.withEnded(scope.bindings.terms.values.flatten.toList ++ scope.ended) }
    }

    // (re-)enter the namespace
    def namespace[R](name: String)(block: => R): R =
      val before = scope
      val childNamespace = before.bindings.getNamespace(name).getOrElse(Bindings.empty)
      val newOuter = before.withNamespaces(before.bindings.namespaces.updated(name, childNamespace))
      scope = Scope.Named(name, childNamespace, newOuter)
      try { block } finally { scope = before.withNamespaces(before.bindings.namespaces.updated(name, scope.bindings)) }

    // returns the current path
    def path: Option[List[String]] =
      def collect(scope: Scope): Option[List[String]] = scope match {
        case Scope.Global(_, _, _) => Some(modulePath)
        case Scope.Named(name, bindings, outer) => collect(outer) match {
          case Some(path) => Some(path :+ name)
          // name spaces also START a new path, if there hasn't been one, already
          case None => Some(List(name))
        }
        case Scope.Local(_, imports, bindings, outer, _) => None
      }
      collect(scope)
  }

  def toplevel(modulePath: List[String], prelude: Bindings): Scoping =
    val imports = Bindings.empty.importAll(prelude)
    Scoping(modulePath, Scope.Global(imports, Bindings.empty, Bindings.empty))
}
