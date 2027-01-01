package effekt
package namer

import effekt.context.Context
import effekt.source.{ IdDef, IdRef, Many, Maybe, Span, Stmt, Term }
import effekt.symbols.*

/**
 * Derives an instance of `repr` for every data, record and extern type, written as source next to its declaration:
 *
 *   def default::Pair::repr[A, B](value: Pair[A, B]) { ?A::repr: A => Unit / repr } { ?B::repr: B => Unit / repr }: Unit / repr =
 *     value match {
 *       case Pair(fst, snd) => repr::constructor("Pair") { repr::field("fst") { repr(fst) }; repr::field("snd") { repr(snd) } }
 *     }
 *
 *   def default::Handle::repr(value: Handle): Unit / repr = repr::opaque("Handle")
 *
 * A field whose type mentions a box or an existential type parameter is represented as opaque.
 */
object DeriveRepr {

  /** Whether `prelude` has the `repr` helpers that derived instances call */
  def supported(prelude: Bindings): Boolean =
    prelude.namespaces.get("repr").exists { bindings => helpers.forall(bindings.terms.contains) }

  // the prelude's helpers in `repr` that derived instances call
  private val helpers = List("constructor", "field", "opaque")

  /** The instance of a type whose constructors and fields are resolved */
  def instance(tpe: TypeConstructor)(using Context): source.FunDef = tpe match {
    case TypeConstructor.DataType(name, tparams, constructors, decl) => structural(tpe, constructors)(using decl.span.synthesized)
    case TypeConstructor.Record(name, tparams, constructor, decl) => structural(tpe, List(constructor))(using decl.span.synthesized)
    case TypeConstructor.ExternType(name, tparams, decl) =>
      given Span = decl.span.synthesized

      // opaque: the compiler knows nothing about its values
      instanceOf(tpe, requiring = Nil) { _ => repr.opaque(written(name)) }
    case TypeConstructor.ErrorValueType(name, tparams, decl) => Context.panic("Cannot derive `repr` for an erroneous type")
  }

  // [[ type T[A] { C(x: A, ...); ... } ]]
  //   =
  // def default::T::repr[A](value: T[A]) { ?A::repr: A => Unit / repr }: Unit / repr =
  //   value match {
  //     case T::C(x, ...) => repr::constructor("C") { repr::field("x") { repr(x) }; ... }
  //     ...
  //   }
  private def structural(tpe: TypeConstructor, constructors: List[Constructor])(using Span, Context): source.FunDef =
    instanceOf(tpe, requiring = requiredTypeParams(tpe, constructors)) { value => // def default::T::repr[A](value: T[A]) { ?A::repr: ... }: Unit / repr =
      matching(value) { // value match {
        constructors.map { c =>
          caseOf(c) { binders => // case T::C(x, ...) =>
            repr.constructor(c.name.name) { // repr::constructor("C") {
              c.fields.zip(binders).map { (f, x) =>
                given Span = f.decl.span.synthesized

                repr.field(f.name.name) { // repr::field("x") {
                  if f.isOpaque 
                    then repr.opaque(TypePrinter.show(f.returnType)) // repr::opaque("() => Int at {}")
                    else repr(x)  // repr(x)
                }
              }
            }
          }
        }
      }
    }

  // the type parameters that are required by some (non-opaque) field
  private def requiredTypeParams(tpe: TypeConstructor, constructors: List[Constructor]): List[TypeParam] =
    tpe.tparams.filter { p => constructors.exists { c => c.fields.exists { f => !f.isOpaque && f.returnType.mentions(p) } } }

  // opaque if the field's type mentions a box (no instance can be written for one) or a type parameter of its constructor alone (existential)
  extension (f: Field) private def isOpaque: Boolean = {
    val existentials = f.constructor.tparams.filterNot(f.constructor.tpe.tparams.contains)
    f.returnType.mentionsBox || existentials.exists { p => f.returnType.mentions(p) }
  }

  extension (t: ValueType) {
    private def mentionsBox: Boolean = t match {
      case BoxedType(_, _) => true
      case ValueTypeApp(_, args) => args.exists(_.mentionsBox)
      case ValueTypeRef(_) => false
    }

    private def mentions(p: TypeVar): Boolean = t match {
      case ValueTypeRef(v) => v == p
      case ValueTypeApp(_, args) => args.exists(_.mentions(p))
      case BoxedType(_, _) => false
    }
  }

  // def default::T::repr[A...](value: T[A...]) { ?A::repr: A => Unit / repr } ...: Unit / repr = body(value)
  private def instanceOf(tpe: TypeConstructor, requiring: List[TypeParam])(body: Term => Term)(using span: Span, C: Context): source.FunDef = {
    def instanceType(p: TypeParam) = source.FunctionType(Many.empty(span), Many(List(typeRef(local(p.name.name))), span), Many.empty(span), unit, reprEffect, span)

    val id = IdDef("default" :: (namespaces(tpe.name) :+ tpe.name.name), "repr", span)
    val tparams = tpe.tparams.map { p => IdDef(Nil, p.name.name, span) }
    val value: source.ValueParam = source.ValueParam(IdDef(Nil, "value", span), Some(typeRef(relative(tpe.name), tpe.tparams.map { p => typeRef(local(p.name.name)) })), isImplicit = false, isBorrowed = false, span)
    val instances = requiring.map { p => source.BlockParam(IdDef(List(p.name.name), "repr", span), Some(instanceType(p)), isImplicit = true, span): source.BlockParam }

    source.FunDef(id, Many(tparams, span), Many(List(value), span), Many(instances, span), Maybe.None(span),
      Maybe.Some(source.Effectful(unit, reprEffect, span), span), returning(body(variable("value"))), source.Info.empty(span), span)
  }

  // names of this module as written at the module's top level, where the instance is placed
  private def namespaces(name: Name)(using C: Context): List[String] = name match {
    case QualifiedName(path, _) if path.startsWith(C.module.namespace) => path.drop(C.module.namespace.size)
    case _ => C.panic(s"Cannot derive `repr` for `${name}`, which cannot be named at the top level of the module")
  }
  private def written(name: Name)(using Context): String = (namespaces(name) :+ name.name).mkString("::")
  private def relative(name: Name)(using span: Span, C: Context): IdRef = IdRef(namespaces(name), name.name, span)

  // explicit `T::C` for a datatype, `Namer` binds its constructors
  // or the record's own name if it's a record
  private def constructorRef(c: Constructor)(using span: Span, C: Context): IdRef = c.tpe match {
    case TypeConstructor.Record(name, tparams, constructor, decl) => relative(name)
    case data => IdRef(namespaces(data.name) :+ data.name.name, c.name.name, span)
  }

  // Building source
  // ---------------

  // `repr(x)`, looked up in the module, and the prelude's `helpers`: `repr::constructor(name) { fields }`,
  // `repr::field(name) { value }` and `repr::opaque(name)`
  private object repr {
    def apply(x: Term)(using Span): Term = call(local("repr"), x)
    def constructor(name: String)(fields: List[Term])(using Span): Term = callWith(helper("constructor"), string(name)) { sequence(fields) }
    def field(name: String)(value: Term)(using Span): Term = callWith(helper("field"), string(name)) { returning(value) }
    def opaque(name: String)(using Span): Term = call(helper("opaque"), string(name))

    private def helper(name: String)(using Span): IdRef = prelude("repr", name)
  }

  private def unit(using span: Span) = typeRef(prelude("Unit"))
  private def reprEffect(using span: Span) = source.Effects(List(typeRef(prelude("repr"))), span)

  private def prelude(path: String*)(using span: Span): IdRef = IdRef("effekt" :: path.init.toList, path.last, span)
  private def local(name: String)(using span: Span): IdRef = IdRef(Nil, name, span)
  private def typeRef(id: IdRef, args: List[source.ValueType] = Nil)(using span: Span): source.TypeRef = source.TypeRef(id, Many(args, span), span)
  private def variable(name: String)(using span: Span): Term = source.Var(local(name), span)
  private def string(s: String)(using span: Span): Term = source.Literal(s, builtins.TString, span)

  private def call(target: IdRef, args: Term*)(using span: Span): Term =
    source.Call(source.IdTarget(target), Nil, Many(args.toList.map { a => source.ValueArg(None, a, span) }, span), Many.empty(span), span)
  private def callWith(target: IdRef, args: Term*)(block: Stmt)(using span: Span): Term =
    source.Call(source.IdTarget(target), Nil, Many(args.toList.map { a => source.ValueArg(None, a, span) }, span),
      Many(List(source.BlockLiteral(Nil, Nil, Nil, block, span)), span), span)

  private def matching(scrutinee: Term)(clauses: List[source.MatchClause])(using span: Span): Term = source.Match(List(scrutinee), clauses, None, span)

  // case C[E, ...](x, ...) => body(x, ...), binding the existentials and the fields by their names, except that no field
  // may shadow `repr`, the one name the body looks up in the module
  private def caseOf(c: Constructor)(body: List[Term] => Term)(using span: Span, C: Context): source.MatchClause = {
    val names = c.fields.map(_.name.name)
    def fresh = Iterator.from(0).map { i => s"repr${i}" }.find { n => !names.contains(n) }.get
    val binders = names.map { n => if (n == "repr") fresh else n }
    val existentials = c.tparams.drop(c.tpe.tparams.size).map { p => IdDef(Nil, p.name.name, span) }

    source.MatchClause(source.TagPattern(constructorRef(c), existentials, binders.map { x => source.AnyPattern(IdDef(Nil, x, span), span) }, span), Nil,
      returning(body(binders.map(variable))), span)
  }

  private def returning(t: Term)(using span: Span): Stmt = source.Return(t, span)
  private def sequence(ts: List[Term])(using span: Span): Stmt = ts match {
    case Nil => returning(source.Literal((), builtins.TUnit, span))
    case ts => ts.init.foldRight(returning(ts.last)) { (t, rest) => source.ExprStmt(t, rest, span) }
  }
}
