package effekt
package namer

import effekt.context.Context
import effekt.source.{ IdDef, IdRef, Many, Maybe, Span, Stmt, Term }
import effekt.symbols.*

import scala.collection.mutable

/**
 * Derives an instance of `repr` for every data, record and extern type, as if written next to its declaration:
 *
 *   def default::Pair::repr[A, B](value: Pair[A, B]) { ?A::repr: A => Unit / repr } ... : Unit / repr =
 *     value match {
 *       case Pair(fst, snd) =>
 *         repr::constructor("Pair") { repr::field("fst") { repr(fst) }; ... }
 *     }
 *
 *   def default::Handle::repr(value: Handle): Unit / repr = repr::opaque("Handle")
 *
 * A field whose type mentions a box or an existential type parameter is represented as opaque.
 */
class DeriveRepr(tree: BlockTypeConstructor.Interface, leaf: TypeConstructor.DataType, kind: TypeConstructor.DataType, helpers: Bindings) {

  // references that can only be resolved once every definition of the module is bound
  private enum Reference {
    case Helper(id: IdRef, name: String)
    case Instance(id: IdRef, implicits: List[BlockParam])
  }
  private val references = mutable.ListBuffer.empty[Reference]
  private val unbound = mutable.ListBuffer.empty[(IdDef, UserFunction)]

  /** The derived definitions, to be type-checked with the rest of the module */
  val definitions = mutable.ListBuffer.empty[source.FunDef]

  private def effects = Effects.declared(List(InterfaceType(tree, List(ValueTypeApp(leaf, Nil), ValueTypeApp(kind, Nil), builtins.TUnit))))

  /** Derives the instance of a type whose constructors and fields are resolved, bound by [[bindDerived]] */
  def derive(tpe: TypeConstructor.DataType | TypeConstructor.Record, constructors: List[Constructor], namespaces: List[String], decl: source.Def)(using Context): Unit = {
    given span: Span = decl.span.synthesized

    // a field is opaque if its type mentions a box (no instance can be written for one) or a type parameter of the constructor itself (existential)
    def isOpaque(c: Constructor, f: Field): Boolean =
      mentionsBox(f.returnType) || c.tparams.filterNot(tpe.tparams.contains).exists(mentions(f.returnType, _))

    // the type signature: an implicit instance only for the type parameters at least one field needs
    val tparams = tpe.tparams.map { p => definition(p.name.name) { id => TypeParam(p.name, id): TypeParam } }
    val implicits = tpe.tparams.zip(tparams).collect {
      case (p, (_, param)) if constructors.exists { c => c.fields.exists { f => !isOpaque(c, f) && mentions(f.returnType, p) } } =>
        val instanceType = FunctionType(Nil, List(ValueTypeRef(param)), Nil, builtins.TUnit, effects)
        val (id, sym) = definition(List(p.name.name), "repr") { id => BlockParam(Name(id), Some(instanceType), CaptureParam(Name(id)), isImplicit = true, id) }
        (source.BlockParam(id, Some(blockTypeTree(instanceType)), isImplicit = true, span): source.BlockParam, sym)
    }
    val valueType = ValueTypeApp(tpe, tparams.map { (_, p) => ValueTypeRef(p) })
    val (valueId, value) = definition("value") { id => ValueParam(Name(id), Some(valueType), isImplicit = false, id) }

    // the body: one clause per constructor, one representation per field; in declaration order
    val clauses = constructors.map { c =>
      val binders = c.fields.map { f => definition(f.name.name) { id => ValueParam(Name(id), None, isImplicit = false, id) } }
      val representations = c.fields.zip(binders).map { case (f, (_, x)) =>
        given Span = f.decl.span.synthesized

        field(f.name.name) {
          returning(if isOpaque(c, f) then opaque(TypePrinter.show(f.returnType)) else instance(x, implicits.map(_._2)))
        }
      }
      source.MatchClause(source.TagPattern(reference(c.name.name, c), binders.map { (id, _) => source.AnyPattern(id, span) }, span), Nil,
        returning(constructor(c.name.name)(sequence(representations))), span)
    }
    instance(tpe, namespaces, tparams, valueId, valueType, value, implicits, returning(source.Match(List(variable(value)), clauses, None, span)))
  }

  /** Derives the instance of an extern type: opaque, as the compiler knows nothing of its values */
  def deriveOpaque(tpe: TypeConstructor.ExternType, namespaces: List[String], decl: source.Def)(using Context): Unit = {
    given span: Span = decl.span.synthesized

    val tparams = tpe.tparams.map { p => definition(p.name.name) { id => TypeParam(p.name, id): TypeParam } }
    val valueType = ValueTypeApp(tpe, tparams.map { (_, p) => ValueTypeRef(p) })
    val (valueId, value) = definition("value") { id => ValueParam(Name(id), Some(valueType), isImplicit = false, id) }
    instance(tpe, namespaces, tparams, valueId, valueType, value, Nil, returning(opaque((namespaces :+ tpe.name.name).mkString("::"))))
  }

  private def instance(tpe: TypeConstructor, namespaces: List[String], tparams: List[(IdDef, TypeParam)], valueId: IdDef,
                       valueType: ValueType, value: ValueParam, implicits: List[(source.BlockParam, BlockParam)], body: Stmt)(using span: Span, C: Context): Unit = {
    val path = "default" :: namespaces ::: List(tpe.name.name)
    val id = IdDef(path, "repr", span)
    val fun: source.FunDef = source.FunDef(id, Many(tparams.map(_._1), span),
      Many(List(source.ValueParam(valueId, Some(valueTypeTree(valueType)), isImplicit = false, span)), span),
      Many(implicits.map(_._1), span), Maybe.None(span), Maybe.None(span), body, source.Info.empty(span), span)
    unbound += ((id, UserFunction(QualifiedName(Context.module.namespace ++ path, "repr"), tparams.map(_._2), List(value),
      implicits.map(_._2), None, Some(builtins.TUnit), Some(effects), fun)))
    definitions += fun
  }

  /** Binds the instances we have derived so far as defaults, at the top level of the module */
  def bindDerived()(using Context): Unit = {
    unbound.foreach { (id, sym) => Context.define(id, sym) }
    unbound.clear()
  }

  /** Resolves the references of all derived instances, once every definition of the module is bound */
  def resolveReferences()(using Context): Unit = {
    // TODO(jiribenes): `repr::opaque` is overloaded
    def helper(name: String) = helpers.terms.getOrElse(name, Set.empty).toList.collect {
      case c: Callable if name != "opaque" || c.bparams.isEmpty => c
    } match {
      case List(sym) => sym
      case _ => Context.panic(s"The prelude's `repr` has no single `${name}`")
    }

    references.foreach {
      case Reference.Helper(id, name) => 
        Context.assignSymbol(id, CallTarget(List(Set(helper(name))), None))
      case Reference.Instance(id, implicits) => Context.scoped {
        Context.bindBlocks(implicits)
        Context.resolveFunctionCalltarget(id)
      }
    }
    references.clear()
  }

  // DSL for building the derived trees
  // -----------------------

  private def mentionsBox(t: ValueType): Boolean = t match {
    case BoxedType(_, _) => true
    case ValueTypeApp(_, args) => args.exists(mentionsBox)
    case ValueTypeRef(_) => false
  }

  private def mentions(t: ValueType, p: TypeVar): Boolean = t match {
    case ValueTypeRef(v) => v == p
    case ValueTypeApp(_, args) => args.exists(mentions(_, p))
    case BoxedType(_, _) => false
  }

  private def definition[S <: Symbol](path: List[String], name: String)(symbol: IdDef => S)(using span: Span, C: Context): (IdDef, S) = {
    val id = IdDef(path, name, span)
    val sym = symbol(id)
    Context.assignSymbol(id, sym)
    (id, sym)
  }
  private def definition[S <: Symbol](name: String)(symbol: IdDef => S)(using span: Span, C: Context): (IdDef, S) =
    definition(Nil, name)(symbol)

  private def reference(name: String, sym: Symbol)(using span: Span, C: Context): IdRef = {
    val id = IdRef(Nil, name, span)
    Context.assignSymbol(id, sym)
    id
  }
  private def variable(sym: ValueParam)(using span: Span, C: Context): Term = source.Var(reference(sym.name.name, sym), span)

  // type trees of resolved types; `Namer` records them as resolved, as it does for every type tree
  private def valueTypeTree(t: ValueType)(using span: Span, C: Context) = { val tree = source.ValueTypeTree(t, span); Namer.resolveValueType(tree); tree }
  private def blockTypeTree(t: BlockType)(using span: Span, C: Context) = { val tree = source.BlockTypeTree(t, span); Namer.resolveBlockType(tree); tree }

  private def unit(using span: Span): Term = source.Literal((), builtins.TUnit, span)
  private def returning(t: Term)(using span: Span): Stmt = source.Return(t, span)
  private def sequence(ts: List[Term])(using span: Span): Stmt = ts match {
    case Nil => returning(unit)
    case ts => ts.init.foldRight(returning(ts.last)) { (t, rest) => source.ExprStmt(t, rest, span) }
  }

  // repr::constructor(name) { fields }, repr::field(name) { value }, repr::opaque(name): the prelude's helpers
  private def constructor(name: String)(fields: Stmt)(using span: Span, C: Context): Term = helper("constructor", name, Some(fields))
  private def field(name: String)(value: Stmt)(using span: Span, C: Context): Term = helper("field", name, Some(value))
  private def opaque(name: String)(using span: Span, C: Context): Term = helper("opaque", name, None)
  private def helper(helper: String, text: String, children: Option[Stmt])(using span: Span, C: Context): Term = {
    val id = IdRef(List("repr"), helper, span)
    references += Reference.Helper(id, helper)
    source.Call(source.IdTarget(id), Nil, Many(List(source.ValueArg(None, source.Literal(text, builtins.TString, span), span)), span),
      Many(children.toList.map { body => source.BlockLiteral(Nil, Nil, Nil, body, span) }, span), span)
  }

  // repr(x): resolved later, with the instance's implicits innermost
  private def instance(x: ValueParam, implicits: List[BlockParam])(using span: Span, C: Context): Term = {
    val id = IdRef(Nil, "repr", span)
    references += Reference.Instance(id, implicits)
    call(id, variable(x))
  }

  private def call(id: IdRef, arg: Term)(using span: Span): Term =
    source.Call(source.IdTarget(id), Nil, Many(List(source.ValueArg(None, arg, span)), span), Many.empty(span), span)
}

object DeriveRepr {
  /** The prelude's `repr::tree`, `repr::Leaf`, `repr::Kind` and the helpers in `repr`, if it has them */
  def apply(prelude: Bindings): Option[DeriveRepr] = for {
    helpers <- prelude.namespaces.get("repr")
    tree <- helpers.types.get("tree").collect { case i: BlockTypeConstructor.Interface => i }
    leaf <- helpers.types.get("Leaf").collect { case d: TypeConstructor.DataType => d }
    kind <- helpers.types.get("Kind").collect { case d: TypeConstructor.DataType => d }
  } yield new DeriveRepr(tree, leaf, kind, helpers)
}
