package effekt
package core

import effekt.util.{ DB, toDB }

import scala.collection.mutable

/**
 * Specializes externs to the type arguments spliced into their body, e.g. `${T}`.
 *
 * Code generators call [[specialize]], after [[ArityRaising]] 
 * One instance is made per `key` of the spliced type arguments, i.e. per representation.
 */
object ExternSplices {

  def splicedPositions(extern: Extern.Def): List[Int] = extern.body match {
    case ExternBody.StringExternBody(_, Template(_, args)) =>
      val spliced = args.collect { case ExternSplice.TypeArg(ValueType.Var(id)) => id }.toSet
      extern.tparams.zipWithIndex.collect { case (tparam, position) if spliced.contains(tparam) => position }
    case ExternBody.Unsupported(_) => Nil
  }

  /** Splits `as` into the elements at the spliced `positions` and the others. */
  def partitionSpliced[A](as: List[A], positions: List[Int]): (List[A], List[A]) =
    val (spliced, unspliced) = as.zipWithIndex.partition { (_, position) => positions.contains(position) }
    (spliced.map(_._1), unspliced.map(_._1))

  def instantiate(extern: Extern.Def, positions: List[Int], spliced: List[ValueType]): Extern.Def = extern match {
    case Extern.Def(id, qualifiedSignature, tparams, cparams, vparams, bparams, ret, capture, body) =>
      val (splicedTparams, unsplicedTparams) = partitionSpliced(tparams, positions)
      val subst = splicedTparams.zip(spliced).toDB
      def substitute(tpe: ValueType) = Type.substitute(tpe, subst, DB.empty)
      val instanceBody = body match {
        case ExternBody.StringExternBody(ff, template) =>
          ExternBody.StringExternBody(ff, template.map {
            case ExternSplice.Value(ValueVar(id, tpe)) => ExternSplice.Value(ValueVar(id, substitute(tpe)))
            case ExternSplice.TypeArg(tpe) => ExternSplice.TypeArg(substitute(tpe))
            case value => value
          })
        case unsupported: ExternBody.Unsupported => unsupported
      }
      Extern.Def(Id(id), qualifiedSignature, unsplicedTparams, cparams,
        vparams.map { case ValueParam(id, tpe) => ValueParam(id, substitute(tpe)) },
        bparams.map { case BlockParam(id, tpe, capt) => BlockParam(id, Type.substitute(tpe, subst, DB.empty), capt) },
        substitute(ret), capture, instanceBody)
  }

  def specialize(m: ModuleDecl, key: ValueType => String, representative: ValueType => ValueType = identity): ModuleDecl = {
    val splicedExterns: Map[Id, (Extern.Def, List[Int])] = m.externs.collect {
      case d: Extern.Def if splicedPositions(d).nonEmpty => d.id -> (d, splicedPositions(d))
    }.toMap
    val instances = mutable.LinkedHashMap.empty[(Id, List[String]), Extern.Def]

    def specializeCall(callee: BlockVar, targs: List[ValueType]): (BlockVar, List[ValueType]) =
      splicedExterns.get(callee.id) match {
        case None => (callee, targs)
        case Some((extern, positions)) =>
          val (originalTargs, unsplicedTargs) = partitionSpliced(targs, positions)
          val splicedTargs = originalTargs.map(representative)
          val instance = instances.getOrElseUpdate((extern.id, splicedTargs.map(key)), instantiate(extern, positions, splicedTargs))
          // the call site keeps the original types, code generators coerce to the instance's signature
          val original = instantiate(extern, positions, originalTargs)
          val tpe = BlockType.Function(original.tparams, original.cparams, original.vparams.map(_.tpe), original.bparams.map(_.tpe), List(original.ret))
          (BlockVar(instance.id, tpe, callee.annotatedCapt), unsplicedTargs)
      }

    object specializeCalls extends Tree.Rewrite {
      override def rewrite(e: Expr): Expr = super.rewrite(e) match {
        case Expr.PureApp(callee, targs, vargs) =>
          val (instance, rest) = specializeCall(callee, targs)
          Expr.PureApp(instance, rest, vargs)
        case other => other
      }
      override def rewrite(s: Stmt): Stmt = super.rewrite(s) match {
        case Stmt.ImpureApp(id, callee, targs, vargs, bargs, body) =>
          val (instance, rest) = specializeCall(callee, targs)
          Stmt.ImpureApp(id, instance, rest, vargs, bargs, body)
        case Stmt.App(callee: BlockVar, targs, vargs, bargs) =>
          val (instance, rest) = specializeCall(callee, targs)
          Stmt.App(instance, rest, vargs, bargs)
        case other => other
      }
    }

    if splicedExterns.isEmpty then m else
      val definitions = m.definitions.map(specializeCalls.rewrite)
      val externs = m.externs.flatMap {
        case d: Extern.Def if splicedExterns.contains(d.id) => instances.collect { case ((id, _), instance) if id == d.id => instance }
        case e => List(e)
      }
      m.copy(externs = externs, definitions = definitions)
  }
}
