package effekt.source

import effekt.Phase
import effekt.PhaseResult.Typechecked
import effekt.context.{ Context, Annotations }
import effekt.source.SpannedOps._
import effekt.util.messages.{ note, ErrorMessageReifier, StructuredMessage }

object ResolveExternDefs extends Phase[Typechecked, Typechecked] {

  val phaseName = "resolve-extern-defs"

  override def run(input: Typechecked)(using C: Context) = input match {
    case Typechecked(source, tree, mod) => Some(Typechecked(source, rewrite(tree), mod))
  }

  def supported(using Context): List[String] = Context.compiler.supportedFeatureFlags

  def rewrite(decl: ModuleDecl)(using Context): ModuleDecl = decl match {
    case ModuleDecl(path, includes, defs, doc, span) =>
      ModuleDecl(path, includes, defs.flatMap(rewrite), doc, span)
  }

  def findPreferred[S, E](bodies: List[ExternBody[S, E]], name: String, span: Span)(using Context): ExternBody[S, E] = {
    // IMPORTANT: Should be deterministic.
    bodies.filter { b => b.featureFlag.matches(supported) }
      .minByOption { b =>
        supported.indexOf(b.featureFlag) match {
          case -1 => supported.length
          case p => p
        }
      }.getOrElse {
        ExternBody.Unsupported(MissingExternBody(name, bodies.map(_.featureFlag), span))
      }
  }

  private def checkFeatureFlag(id: IdDef, body: ExternBody.StringExternBody[?])(using Context): Unit =
    Context.at(body) {
      checkFeatureFlag(body.featureFlag, pretty"Extern `${id.name}` has a body without a feature flag, so backends without their own body use it.")
    }

  private def checkFeatureFlag(featureFlag: FeatureFlag, warning: StructuredMessage)(using Context): Unit =
    if (featureFlag.isOmitted) Context.warning(warning) {
      val flags = if (supported.size == 1) "feature flag" else "feature flags"
      note(pretty"The current backend supports the ${flags} ${MissingExternBody.listed(supported, "and")}.")
    }

  def rewrite(defn: Def)(using Context): Option[Def] = Context.focusing(defn) {
      case Def.ExternDef(id, tparams, vparams, bparams, borrows, capture, ret, bodies, doc, span) =>
        findPreferred(bodies.unspan, id.name, span) match {
          case body@ExternBody.StringExternBody(featureFlag, template, span) =>
            checkFeatureFlag(id, body)

            val d = Def.ExternDef(id, tparams, vparams, bparams, borrows, capture, ret, Many(List(body), bodies.span), doc, span)
            Context.copyAnnotations(defn, d)
            Some(d)
          case ExternBody.EffektExternBody(featureFlag, body, span) =>
            val d = Def.FunDef(id, tparams, vparams, bparams, Maybe.Some(capture, capture.span), Maybe.Some(ret, ret.span), body, doc, span)
            Context.copyAnnotations(defn, d)
            Context.annotate(Annotations.BoundCapabilities, d, Nil) // TODO ??
            Some(d)
          case u: ExternBody.Unsupported =>
            val d = Def.ExternDef(id, tparams, vparams, bparams, borrows, capture, ret, Many(List(u), bodies.span), doc, span)
            Context.copyAnnotations(defn, d)
            Some(d)
        }

      case Def.ExternType(id, tparams, bodies, info, span) =>
        findPreferred(bodies.unspan, id.name, span) match {
          case body@ExternBody.StringExternBody(featureFlag, template, span) =>
            checkFeatureFlag(id, body)

            val d = Def.ExternType(id, tparams, Many(List(body), bodies.span), info, span)
            Context.copyAnnotations(defn, d)
            Some(d)
          case u: ExternBody.Unsupported =>
            val d = Def.ExternType(id, tparams, Many(List(u), bodies.span), info, span)
            Context.copyAnnotations(defn, d)
            Some(d)
        }

      case Def.ExternInterface(id, tparams, bodies, info, span) =>
        findPreferred(bodies.unspan, id.name, span) match {
          case body@ExternBody.StringExternBody(featureFlag, template, span) =>
            checkFeatureFlag(id, body)

            val d = Def.ExternInterface(id, tparams, Many(List(body), bodies.span), info, span)
            Context.copyAnnotations(defn, d)
            Some(d)
          case u: ExternBody.Unsupported =>
            val d = Def.ExternInterface(id, tparams, Many(List(u), bodies.span), info, span)
            Context.copyAnnotations(defn, d)
            Some(d)
        }

      case Def.ExternInclude(featureFlag, path, contents, id, doc, span) if featureFlag.matches(supported) =>
        checkFeatureFlag(featureFlag,
          if (path.isEmpty) pretty"Extern string has no feature flag, so every backend uses it."
          else pretty"Extern include of `${path}` has no feature flag, so every backend uses it.")

        Some(defn)
      case Def.ExternInclude(_, _, _, _, _, _) => None // Drop, not for this backend

      // recurse into namespaces
      case Def.NamespaceDef(id, defs, doc, span) =>
        val d = Def.NamespaceDef(id, defs.flatMap(rewrite), doc, span)
        Context.copyAnnotations(defn, d)
        Some(d)
      case defn => Some(defn)
  }

}
