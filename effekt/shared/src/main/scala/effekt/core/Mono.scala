package effekt
package core

import effekt.context.Context
import effekt.util.debug
import effekt.util.messages.ErrorMessageReifier
import effekt.core.Type.functionType
import effekt.core.optimizer.Deadcode
import effekt.core.optimizer.BindSubexpressions

object Mono extends Phase[CoreTransformed, CoreTransformed] {

  override val phaseName: String = "mono"

  override def run(input: CoreTransformed)(using Context): Option[CoreTransformed] = input match {
    case CoreTransformed(source, tree, mod, core) =>
      val bound = BindSubexpressions.transform(core)
      // The copies made below can mention captures that are not in scope, so this is the last place where we can check captures.
      debug { bound.typecheck(captures = true) }
      val preprocessed = preprocess(ChooseCaptures().rewrite(bound))
      val constraints = collect(preprocessed)
      val solution = solve(constraints)
      Some(CoreTransformed(source, tree, mod, specialize(preprocessed, solution)))
  }

  /**
   * Copies `let x[c] = e` for each choice of `c`, if the type of `e` has a data type or an interface that mentions `c`.
   * They are specialized to their type arguments, so the type of `x` has to be the same as the types of its uses.
   */
  private class ChooseCaptures extends Tree.Rewrite {
    // The copies of each `let` by their types.
    private val copies = collection.mutable.Map.empty[Id, collection.mutable.LinkedHashMap[ValueType, Id]]

    override def rewrite(expr: Expr): Expr = expr match {
      case ValueVar(id, tpe) if copies.contains(id) => ValueVar(copies(id).getOrElseUpdate(tpe, Id(id)), tpe)
      case other => super.rewrite(other)
    }

    override def rewrite(stmt: Stmt): Stmt = stmt match {
      case Let(id, cparams, binding, body) if cparams.exists(arguments(binding.tpe).flatMap(Type.freeCaptures).contains) =>
        copies(id) = collection.mutable.LinkedHashMap.empty
        val rest = rewrite(body)
        copies.remove(id).get.foldRight(rest) { case ((tpe, copy), rest) =>
          Let(copy, Nil, rewrite(Renamer().rewrite(substitutions.instantiate(cparams, binding, tpe))), rest)
        }
      case other => super.rewrite(other)
    }

    /** The type arguments of data types and interfaces. */
    private def arguments(tpe: Type): List[ValueType] = tpe match {
      case ValueType.Var(_) => Nil
      case ValueType.Data(_, targs) => targs
      case ValueType.Boxed(tpe, _) => arguments(tpe)
      case BlockType.Function(_, _, vparams, bparams, result) => (vparams ++ bparams ++ result).flatMap(arguments)
      case BlockType.Interface(_, targs) => targs
      case BlockType.Prompt(answer, _) => answer.flatMap(arguments)
      case BlockType.Resume(result, _, answer, _) => (result ++ answer).flatMap(arguments)
    }
  }

  type FlowVar = Id

  case class Projection(owner: FlowVar, position: Int)

  enum MonoCapture {
    case Bound(level: Int, position: Int)
    case Named(id: Id)
  }

  enum MonoValueType[+V] {
    case Var(variable: V)
    case Bound(level: Int, position: Int)
    case Data(name: Id, targs: List[MonoValueType[V]])
    case Boxed(tpe: MonoBlockType[V], captures: Set[MonoCapture])
  }

  enum MonoBlockType[+V] {
    case Function(
      tarity: Int,
      carity: Int,
      vparams: List[MonoValueType[V]],
      bparams: List[MonoBlockType[V]],
      result: List[MonoValueType[V]]
    )
    case Interface(name: Id, targs: List[MonoValueType[V]])
    case Prompt(answer: List[MonoValueType[V]], capt: Set[MonoCapture])
    case Resume(result: List[MonoValueType[V]], resultCapt: Set[MonoCapture], answer: List[MonoValueType[V]], answerCapt: Set[MonoCapture])
  }

  type FlowType = MonoValueType[Projection]
  type GroundType = MonoValueType[Nothing]

  case class Flow(from: Vector[FlowType], to: FlowVar)
  type Flows = List[Flow]
  type Solution = Map[FlowVar, Set[Vector[GroundType]]]

  private def binderIndex(id: Id, binders: List[List[Id]]): Option[(Int, Int)] =
    binders.zipWithIndex.collectFirst {
      case (bindings, level) if bindings.contains(id) => (level, bindings.indexOf(id))
    }

  /** Elaborates polymorphic block parameters into interface values.
    * Alpha-equivalent block schemas share an interface.
    */
  object preprocess {

    private object DeBruijn {
      private case class Environment(
        typeBinders: List[List[Id]],
        captureBinders: List[List[Id]]
      ) {
        def enter(tparams: List[Id], cparams: List[Id]): Environment =
          Environment(tparams :: typeBinders, cparams :: captureBinders)

        def typeIndex(id: Id): Option[(Int, Int)] = binderIndex(id, typeBinders)
        def captureIndex(id: Id): Option[(Int, Int)] = binderIndex(id, captureBinders)
      }

      def apply(tpe: core.BlockType.Function, outer: List[Id])(using Context): MonoBlockType[Nothing] =
        blockType(tpe)(using Environment(List(outer), List(Nil)))

      // Closing free variables in first-occurrence order makes the result
      // invariant under renaming both the local and the enclosing binders.
      def freeTypeVariables(tpe: core.BlockType): List[Id] =
        freeTypeVariables(tpe, Set.empty).distinct

      def freeCaptureVariables(tpe: core.BlockType): Set[Id] =
        freeCaptureVariables(tpe, Set.empty)

      private def blockType(tpe: core.BlockType)(using env: Environment, context: Context): MonoBlockType[Nothing] = tpe match {
        case core.BlockType.Function(tparams, cparams, vparams, bparams, result) =>
          given Environment = env.enter(tparams, cparams)
          MonoBlockType.Function(
            tparams.size,
            cparams.size,
            vparams.map(valueType),
            bparams.map(blockType),
            result.map(valueType)
          )

        case core.BlockType.Interface(name, targs) =>
          MonoBlockType.Interface(name, targs.map(valueType))

        case core.BlockType.Prompt(answer, capt) =>
          MonoBlockType.Prompt(answer.map(valueType), captures(capt))

        case core.BlockType.Resume(result, resultCapt, answer, answerCapt) =>
          MonoBlockType.Resume(result.map(valueType), captures(resultCapt), answer.map(valueType), captures(answerCapt))
      }

      private def captures(capt: core.Captures)(using env: Environment): Set[MonoCapture] =
        capt.map { id =>
          env.captureIndex(id)
            .map((level, position) => MonoCapture.Bound(level, position))
            .getOrElse(MonoCapture.Named(id))
        }

      private def valueType(tpe: core.ValueType)(using env: Environment, context: Context): GroundType = tpe match {
        case core.ValueType.Var(id) =>
          env.typeIndex(id) match {
            case Some((level, position)) => MonoValueType.Bound(level, position)
            case None => Context.abort(pretty"Unbound type variable '${id}' while encoding a polymorphic block")
          }

        case core.ValueType.Data(name, targs) =>
          MonoValueType.Data(name, targs.map(valueType))

        case core.ValueType.Boxed(tpe, capt) =>
          MonoValueType.Boxed(blockType(tpe), captures(capt))
      }

      private def freeTypeVariables(tpe: core.BlockType, bound: Set[Id]): List[Id] = tpe match {
        case core.BlockType.Function(tparams, _, vparams, bparams, result) =>
          val locallyBound = bound ++ tparams
          vparams.flatMap(freeTypeVariables(_, locallyBound)) ++
            bparams.flatMap(freeTypeVariables(_, locallyBound)) ++
            result.flatMap(freeTypeVariables(_, locallyBound))

        case core.BlockType.Interface(_, targs) =>
          targs.flatMap(freeTypeVariables(_, bound))

        case core.BlockType.Prompt(answer, _) =>
          answer.flatMap(freeTypeVariables(_, bound))

        case core.BlockType.Resume(result, _, answer, _) =>
          (result ++ answer).flatMap(freeTypeVariables(_, bound))
      }

      private def freeTypeVariables(tpe: core.ValueType, bound: Set[Id]): List[Id] = tpe match {
        case core.ValueType.Var(id) if !bound.contains(id) => List(id)
        case core.ValueType.Var(_) => Nil
        case core.ValueType.Data(_, targs) => targs.flatMap(freeTypeVariables(_, bound))
        case core.ValueType.Boxed(tpe, _) => freeTypeVariables(tpe, bound)
      }

      private def freeCaptureVariables(tpe: core.BlockType, bound: Set[Id]): Set[Id] = tpe match {
        case core.BlockType.Function(_, cparams, vparams, bparams, result) =>
          val locallyBound = bound ++ cparams
          vparams.flatMap(freeCaptureVariables(_, locallyBound)).toSet ++
            bparams.flatMap(freeCaptureVariables(_, locallyBound)) ++
            result.flatMap(freeCaptureVariables(_, locallyBound))

        case core.BlockType.Interface(_, targs) =>
          targs.flatMap(freeCaptureVariables(_, bound)).toSet

        case core.BlockType.Prompt(answer, capt) =>
          answer.flatMap(freeCaptureVariables(_, bound)).toSet ++ capt.diff(bound)

        case core.BlockType.Resume(result, resultCapt, answer, answerCapt) =>
          (result ++ answer).flatMap(freeCaptureVariables(_, bound)).toSet ++ (resultCapt ++ answerCapt).diff(bound)
      }

      private def freeCaptureVariables(tpe: core.ValueType, bound: Set[Id]): Set[Id] = tpe match {
        case core.ValueType.Var(_) => Set.empty
        case core.ValueType.Data(_, targs) => targs.flatMap(freeCaptureVariables(_, bound)).toSet
        case core.ValueType.Boxed(tpe, captures) =>
          captures.diff(bound) ++ freeCaptureVariables(tpe, bound)
      }
    }

    private case class Encoding(interface: Id, method: Id)

    private case class Encoded(encoding: Encoding, outer: List[Id]) {
      def interface(arguments: List[ValueType]): BlockType.Interface = {
        assert(arguments.size == outer.size)
        BlockType.Interface(encoding.interface, arguments)
      }

      def openInterface: BlockType.Interface =
        interface(outer.map(ValueType.Var.apply))
    }

    private class State(using Context) {
      val interfaces = collection.mutable.ArrayBuffer.empty[Declaration.Interface]
      private var encodings: Map[MonoBlockType[Nothing], Encoding] = Map.empty

      def encode(tpe: BlockType.Function, scope: Scope): Encoded = {
        val outer = DeBruijn.freeTypeVariables(tpe)
        val unbound = outer.toSet -- scope.typeParams.toSet

        if (unbound.nonEmpty) {
          Context.abort(pretty"Unbound type variables while encoding a polymorphic block: ${unbound}")
        }

        val freeCaptures = DeBruijn.freeCaptureVariables(tpe).intersect(scope.captureParams.toSet)
        if (freeCaptures.nonEmpty) {
          Context.abort(pretty"Cannot encode a polymorphic block with free capture parameters: ${freeCaptures}")
        }

        val key = DeBruijn(tpe, outer)
        val encoding = encodings.getOrElse(key, {
          val interface = Id("Poly")
          val method = Id("apply")
          val freshParams = outer.map(param => Id(param.name.name))
          val substitution = effekt.util.DB.from(
            outer.zip(freshParams.map(ValueType.Var.apply))
          )
          val methodType = Type.substitute(tpe, substitution, effekt.util.DB.empty)
          interfaces += Declaration.Interface(
            interface,
            freshParams,
            List(Property(method, methodType))
          )

          val fresh = Encoding(interface, method)
          encodings += key -> fresh
          fresh
        })

        Encoded(encoding, outer)
      }
    }

    private case class Scope(
      typeParams: List[Id] = Nil,
      captureParams: List[Id] = Nil,
      blocks: Map[Id, Encoded] = Map.empty
    ) {
      def bind(tparams: List[Id], cparams: List[Id]): Scope =
        copy(
          typeParams = typeParams ++ tparams,
          captureParams = captureParams ++ cparams
        )

      def bind(blocks: Map[Id, Encoded]): Scope =
        copy(blocks = this.blocks ++ blocks)
    }

    private class Elaborator(state: State)(using Context) extends Tree.RewriteWithContext[Scope] {

      override def rewrite(declaration: Declaration)(using scope: Scope): Declaration = declaration match {
        case Declaration.Interface(id, tparams, properties) =>
          val local = scope.bind(tparams, Nil)
          Declaration.Interface(id, tparams, properties.map(rewrite(_)(using local)))

        case Declaration.Data(id, tparams, constructors) =>
          val local = scope.bind(tparams, Nil)
          Declaration.Data(id, tparams, constructors.map {
            case Constructor(tag, existentialParams, fields) =>
              val constructorScope = local.bind(existentialParams, Nil)
              Constructor(tag, existentialParams, fields.map {
                case Field(field, tpe) => Field(field, rewrite(tpe)(using constructorScope))
              })
          })
      }

      override def rewrite(operation: Operation)(using scope: Scope): Operation = operation match {
        case Operation(name, tparams, cparams, vparams, bparams, body) =>
          val local = scope.bind(tparams, cparams)
          val (rewrittenParams, encoded) = rewriteParameters(bparams, local)
          Operation(
            name,
            tparams,
            cparams,
            vparams.map(rewrite(_)(using local)),
            rewrittenParams,
            rewrite(body)(using local.bind(encoded))
          )
      }

      override def rewrite(block: BlockLit)(using scope: Scope): BlockLit = block match {
        case BlockLit(tparams, cparams, vparams, bparams, body) =>
          val local = scope.bind(tparams, cparams)
          val (rewrittenParams, encoded) = rewriteParameters(bparams, local)
          BlockLit(
            tparams,
            cparams,
            vparams.map(rewrite(_)(using local)),
            rewrittenParams,
            rewrite(body)(using local.bind(encoded))
          )
      }

      private def rewriteParameters(
        params: List[BlockParam],
        scope: Scope
      ): (List[BlockParam], Map[Id, Encoded]) = {
        var encoded: Map[Id, Encoded] = Map.empty
        val rewritten = params.map {
          case BlockParam(id, tpe: BlockType.Function, captures) if tpe.tparams.nonEmpty =>
            val replacement = state.encode(tpe, scope)
            encoded += id -> replacement
            BlockParam(id, replacement.openInterface, captures)

          case BlockParam(id, tpe, captures) =>
            BlockParam(id, rewrite(tpe)(using scope), captures)
        }
        (rewritten, encoded)
      }

      override def rewrite(block: BlockVar)(using scope: Scope): BlockVar = block match {
        case BlockVar(id, _, captures) if scope.blocks.contains(id) =>
          BlockVar(id, scope.blocks(id).openInterface, captures)

        case BlockVar(id, tpe, captures) =>
          BlockVar(id, rewrite(tpe), captures)
      }

      override def rewrite(tpe: ValueType)(using scope: Scope): ValueType = tpe match {
        case ValueType.Var(id) => ValueType.Var(id)
        case ValueType.Data(name, targs) => ValueType.Data(name, targs.map(rewrite))
        case ValueType.Boxed(blockType, captures) =>
          ValueType.Boxed(rewrite(blockType), captures)
      }

      override def rewrite(tpe: BlockType)(using scope: Scope): BlockType = tpe match {
        case BlockType.Function(tparams, cparams, vparams, bparams, result) =>
          val local = scope.bind(tparams, cparams)
          BlockType.Function(
            tparams,
            cparams,
            vparams.map(rewrite(_)(using local)),
            bparams.map {
              case polymorphic: BlockType.Function if polymorphic.tparams.nonEmpty =>
                state.encode(polymorphic, local).openInterface
              case other =>
                rewrite(other)(using local)
            },
            result.map(rewrite(_)(using local))
          )

        case BlockType.Interface(name, targs) =>
          BlockType.Interface(name, targs.map(rewrite))

        case BlockType.Prompt(answer, capt) =>
          BlockType.Prompt(answer.map(rewrite), capt)

        case BlockType.Resume(result, resultCapt, answer, answerCapt) =>
          BlockType.Resume(result.map(rewrite), resultCapt, answer.map(rewrite), answerCapt)
      }

      override def rewrite(stmt: Stmt)(using scope: Scope): Stmt = stmt match {
        case App(callee, targs, vargs, bargs) =>
          val function = callee.functionType
          val rewrittenTargs = targs.map(rewrite)
          val rewrittenBargs = rewriteArguments(
            bargs,
            function,
            rewrittenTargs,
            scope
          )
          val rewrittenVargs = vargs.map(rewrite)

          callee match {
            case variable @ BlockVar(id, _, _) if scope.blocks.contains(id) =>
              val encoding = scope.blocks(id).encoding
              Invoke(
                rewrite(variable),
                encoding.method,
                rewrite(function),
                rewrittenTargs,
                rewrittenVargs,
                rewrittenBargs
              )

            case _ =>
              App(rewrite(callee), rewrittenTargs, rewrittenVargs, rewrittenBargs)
          }

        case Invoke(callee, method, methodType: BlockType.Function, targs, vargs, bargs) =>
          val rewrittenTargs = targs.map(rewrite)
          Invoke(
            rewrite(callee),
            method,
            rewrite(methodType),
            rewrittenTargs,
            vargs.map(rewrite),
            rewriteArguments(bargs, methodType, rewrittenTargs, scope)
          )

        case other =>
          super.rewrite(other)
      }

      private def rewriteArguments(
        arguments: List[Block],
        function: BlockType.Function,
        targs: List[ValueType],
        scope: Scope
      ): List[Block] = {
        assert(arguments.size == function.bparams.size)

        val signatureScope = scope.bind(function.tparams, function.cparams)
        val substitution = function.tparams.zip(targs).toMap

        arguments.zip(function.bparams).map {
          case (argument, polymorphic: BlockType.Function) if polymorphic.tparams.nonEmpty =>
            val encoded = state.encode(polymorphic, signatureScope)
            val interfaceArgs = encoded.outer.map { id =>
              substitution.getOrElse(id, ValueType.Var(id))
            }
            rewriteBlock(
              rewrite(argument)(using scope),
              encoded.interface(interfaceArgs),
              encoded.encoding
            )

          case (argument, _) =>
            rewrite(argument)(using scope)
        }
      }

      private def rewriteBlock(
        block: Block,
        target: BlockType.Interface,
        encoding: Encoding
      ): Block = block match {
        case BlockLit(tparams, cparams, vparams, bparams, body) =>
          New(Implementation(
            target,
            List(Operation(encoding.method, tparams, cparams, vparams, bparams, body))
          ))

        case block @ BlockVar(_, BlockType.Interface(name, _), _) if name == target.name =>
          block

        case block @ New(Implementation(interface, _)) if interface.name == target.name =>
          block

        case block => block.tpe match {
          case function: BlockType.Function if function.tparams.nonEmpty =>
            rewriteBlock(etaExpand(block, function), target, encoding)
          case _ =>
            Context.abort(pretty"Expected a polymorphic block literal, but found '${block}'")
        }
      }

      private def etaExpand(block: Block, function: BlockType.Function): BlockLit = function match {
        case BlockType.Function(tparams, cparams, vparamTypes, bparamTypes, _) =>
          assert(cparams.size == bparamTypes.size)

          val freshTparams = tparams.map(Id.apply)
          val freshCparams = cparams.map(Id.apply)
          val typeSubstitution = effekt.util.DB.from(tparams.zip(freshTparams.map(ValueType.Var.apply)))
          val captureSubstitution = effekt.util.DB.from(cparams.zip(freshCparams.map(Set(_))))

          def substituteValue(tpe: ValueType): ValueType =
            Type.substitute(tpe, typeSubstitution, captureSubstitution)

          def substituteBlock(tpe: BlockType): BlockType =
            Type.substitute(tpe, typeSubstitution, captureSubstitution)

          val vparams = vparamTypes.zipWithIndex.map { (tpe, index) =>
            ValueParam(Id(s"x$index"), substituteValue(tpe))
          }
          val bparams = bparamTypes.zip(freshCparams).zipWithIndex.map { case ((tpe, capture), index) =>
            BlockParam(Id(s"f$index"), substituteBlock(tpe), Set(capture))
          }
          val body = App(
            block,
            freshTparams.map(ValueType.Var.apply),
            vparams.map(param => ValueVar(param.id, param.tpe)),
            bparams.map(param => BlockVar(param.id, param.tpe, param.capt))
          )

          BlockLit(freshTparams, freshCparams, vparams, bparams, body)
      }
    }

    def apply(module: ModuleDecl)(using Context): ModuleDecl = module match {
      case ModuleDecl(path, includes, declarations, externs, definitions, exports) =>
        val state = new State
        val elaborator = new Elaborator(state)
        val initial = Scope()

        val rewrittenDeclarations = declarations.map(elaborator.rewrite(_)(using initial))
        val rewrittenDefinitions = definitions.map(elaborator.rewrite(_)(using initial))

        var index = 0
        while (index < state.interfaces.size) {
          state.interfaces(index) =
            elaborator.rewrite(state.interfaces(index))(using initial)
              .asInstanceOf[Declaration.Interface]
          index += 1
        }

        ModuleDecl(
          path,
          includes,
          rewrittenDeclarations ++ state.interfaces,
          externs,
          rewrittenDefinitions,
          exports
        )
    }
  }

  object collect {
    private case class Environment(
      variables: Map[Id, Projection] = Map.empty,
      typeBinders: List[List[Id]] = Nil,
      captureBinders: List[List[Id]] = Nil
    ) {
      def bind(owner: FlowVar, params: List[Id], offset: Int = 0): Environment =
        copy(variables = variables ++ params.zipWithIndex.map { case (param, index) =>
          param -> Projection(owner, offset + index)
        })

      def enter(tparams: List[Id], cparams: List[Id]): Environment =
        copy(
          typeBinders = tparams :: typeBinders,
          captureBinders = cparams :: captureBinders
        )

      def typeVariable(id: Id)(using Context): FlowType =
        binderIndex(id, typeBinders) match {
          case Some((level, position)) => MonoValueType.Bound(level, position)
          case None => variables.get(id).map(MonoValueType.Var.apply).getOrElse {
            Context.abort(pretty"Unbound type variable '${id}' while collecting monomorphization flows")
          }
        }

      def capture(id: Id): MonoCapture =
        binderIndex(id, captureBinders) match {
          case Some((level, position)) => MonoCapture.Bound(level, position)
          case None => MonoCapture.Named(id)
        }
    }

    def apply(module: ModuleDecl)(using Context): Flows = module match {
      case ModuleDecl(_, _, declarations, externs, definitions, _) =>
        val env = Environment()
        declarations.flatMap(declaration(_, env)) ++
          externs.flatMap(extern(_, env)) ++
          definitions.flatMap(toplevel(_, env))
    }

    private def toplevel(definition: Toplevel, env: Environment)(using Context): Flows = definition match {
      case Toplevel.Def(id, literal: BlockLit) => function(id, 0, literal, env)
      case Toplevel.Def(_, binding) => block(binding, env)
      case Toplevel.Val(_, binding) => statement(binding, env)
    }

    private def declaration(declaration: Declaration, env: Environment)(using Context): Flows = declaration match {
      case Data(id, tparams, constructors) =>
        val dataEnv = env.bind(id, tparams)
        constructors.flatMap { constructor =>
          val outerArity = tparams.size
          val memberFlow =
            if outerArity == 0 then Nil
            else List(Flow(
              Vector.tabulate(outerArity)(index => MonoValueType.Var(Projection(constructor.id, index))),
              id
            ))
          val constructorEnv = dataEnv.bind(constructor.id, constructor.tparams, outerArity)
          memberFlow ++ constructor.fields.flatMap(field => valueType(field.tpe, constructorEnv)._2)
        }

      case Interface(id, tparams, properties) =>
        val interfaceEnv = env.bind(id, tparams)
        properties.flatMap { property =>
          val outerArity = tparams.size
          val memberFlow =
            if outerArity == 0 then Nil
            else List(Flow(
              Vector.tabulate(outerArity)(index => MonoValueType.Var(Projection(property.id, index))),
              id
            ))
          memberFlow ++ property.tpe.match {
            case functionType: BlockType.Function =>
              function(property.id, outerArity, functionType, interfaceEnv)
            case other =>
              blockType(other, interfaceEnv)._2
          }
        }
    }

    private def extern(extern: Extern, env: Environment)(using Context): Flows = extern match {
      case Extern.Def(id, _, tparams, cparams, vparams, bparams, result, _, body) =>
        val local = env.bind(id, tparams)
        vparams.flatMap(param => valueType(param.tpe, local)._2) ++
          bparams.flatMap(param => blockType(param.tpe, local)._2) ++
          valueType(result, local)._2 ++ externBody(body, local)
      case Extern.Data(_, _, _) | Extern.Interface(_, _, _) | Extern.Include(_, _) => Nil
    }

    private def externBody(body: ExternBody[ExternSplice], env: Environment)(using Context): Flows = body match {
      case ExternBody.StringExternBody(_, Template(_, arguments)) =>
        arguments.collect { case ExternSplice.Value(e) => e }.flatMap(expression(_, env))
      case ExternBody.Unsupported(_) => Nil
    }

    private def function(owner: FlowVar, offset: Int, literal: BlockLit, env: Environment)(using Context): Flows = literal match {
      case BlockLit(tparams, cparams, vparams, bparams, body) =>
        val local = env.bind(owner, tparams, offset)
        parameters(vparams, bparams, local) ++ statement(body, local)
    }

    private def function(owner: FlowVar, offset: Int, tpe: BlockType.Function, env: Environment)(using Context): Flows = tpe match {
      case BlockType.Function(tparams, cparams, vparams, bparams, result) =>
        val local = env.bind(owner, tparams, offset)
        valueTypes(vparams, local)._2 ++
          bparams.flatMap(blockType(_, local)._2) ++
          valueTypes(result, local)._2
    }

    private def parameters(vparams: List[ValueParam], bparams: List[BlockParam], env: Environment)(using Context): Flows =
      vparams.flatMap(param => valueType(param.tpe, env)._2) ++
        bparams.flatMap(param => blockType(param.tpe, env)._2)

    private def block(block: Block, env: Environment)(using Context): Flows = block match {
      case BlockVar(id, tpe: BlockType.Function, _) => function(id, 0, tpe, env)
      case BlockVar(_, tpe, _) => blockType(tpe, env)._2
      case literal @ BlockLit(tparams, cparams, vparams, bparams, body) =>
        if tparams.nonEmpty then
          Context.abort(pretty"Anonymous polymorphic block reached monomorphization: ${literal}")
        parameters(vparams, bparams, env) ++ statement(body, env)
      case Unbox(pure) => expression(pure, env)
      case New(implementation) => implementationFlows(implementation, env)
    }

    private def implementationFlows(implementation: Implementation, env: Environment)(using Context): Flows = implementation match {
      case Implementation(interface, operations) =>
        blockType(interface, env)._2 ++
          operations.flatMap(operation(_, interface.targs.size, env))
    }

    private def operation(operation: Operation, offset: Int, env: Environment)(using Context): Flows = operation match {
      case Operation(name, tparams, cparams, vparams, bparams, body) =>
        val local = env.bind(name, tparams, offset)
        parameters(vparams, bparams, local) ++ statement(body, local)
    }

    private def statement(stmt: Stmt, env: Environment)(using Context): Flows = stmt match {
      case Def(id, literal: BlockLit, body) =>
        function(id, 0, literal, env) ++ statement(body, env)
      case Def(_, binding, body) => block(binding, env) ++ statement(body, env)
      case Let(_, _, binding, body) => expression(binding, env) ++ statement(body, env)
      case ImpureApp(_, callee, targs, vargs, bargs, body) =>
        application(callee, targs, vargs, bargs, env) ++ statement(body, env)
      case Return(exprs) => exprs.flatMap(expression(_, env))
      case Val(_, binding, body) => statement(binding, env) ++ statement(body, env)
      case App(callee, targs, vargs, bargs) => application(callee, targs, vargs, bargs, env)
      case Invoke(callee, method, methodTpe: BlockType.Function, targs, vargs, bargs) =>
        val receiverTargs = callee.tpe match {
          case BlockType.Interface(_, arguments) => arguments
          case other => Context.abort(pretty"Expected an interface receiver, but found '${other}'")
        }
        val (arguments, argumentFlows) = valueTypes(receiverTargs ++ targs, env)
        Flow(arguments.toVector, method) ::
          (argumentFlows ++
            function(method, receiverTargs.size, methodTpe, env) ++
            block(callee, env) ++
            vargs.flatMap(expression(_, env)) ++
            bargs.flatMap(block(_, env)))
      case Invoke(_, _, other, _, _, _) =>
        Context.abort(pretty"Expected a function method type, but found '${other}'")
      case If(cond, thn, els) =>
        expression(cond, env) ++ statement(thn, env) ++ statement(els, env)
      case Match(scrutinee, resultType, clauses, default) =>
        val outerArity = scrutinee.tpe match {
          case ValueType.Data(_, targs) => targs.size
          case _ => 0
        }
        expression(scrutinee, env) ++ valueTypes(resultType, env)._2 ++
          clauses.flatMap(clause(_, outerArity, env)) ++
          default.toList.flatMap(statement(_, env))
      case Region(body) => block(body, env)
      case Alloc(_, init, _, _, body) => expression(init, env) ++ statement(body, env)
      case Var(_, init, _, body) => expression(init, env) ++ statement(body, env)
      case Get(_, annotatedType, _, _, body) => valueType(annotatedType, env)._2 ++ statement(body, env)
      case Put(_, _, value, body) => expression(value, env) ++ statement(body, env)
      case Reset(body) => block(body, env)
      case Shift(prompt, continuation, body) =>
        block(prompt, env) ++ blockType(continuation.tpe, env)._2 ++ statement(body, env)
      case Resume(continuation, body) => block(continuation, env) ++ statement(body, env)
      case Hole(tpe, _) => valueTypes(tpe, env)._2
    }

    private def clause(clause: (Id, BlockLit), offset: Int, env: Environment)(using Context): Flows = clause match {
      case (constructor, BlockLit(tparams, cparams, vparams, bparams, body)) =>
        val local = env.bind(constructor, tparams, offset)
        parameters(vparams, bparams, local) ++ statement(body, local)
    }

    private def application(
      callee: Block,
      targs: List[ValueType],
      vargs: List[Expr],
      bargs: List[Block],
      env: Environment
    )(using Context): Flows = {
      val owner = callee match {
        case BlockVar(id, _, _) => Some(id)
        case Unbox(ValueVar(id, _)) => Some(id)
        case _ => None
      }
      val (arguments, argumentFlows) = valueTypes(targs, env)
      val calleeFlows = owner match {
        case Some(id) => function(id, 0, callee.functionType, env) ++ (callee match {
          case Unbox(pure) => expression(pure, env)
          case _ => Nil
        })
        case None if targs.nonEmpty =>
          Context.abort(pretty"Polymorphic application has no stable flow variable: ${callee}")
        case None => block(callee, env)
      }
      val callFlow = owner.map(id => Flow(arguments.toVector, id)).toList
      callFlow ++ argumentFlows ++ calleeFlows ++
        vargs.flatMap(expression(_, env)) ++ bargs.flatMap(block(_, env))
    }

    private def expression(expr: Expr, env: Environment)(using Context): Flows = expr match {
      case PureApp(callee, targs, vargs) => application(callee, targs, vargs, Nil, env)
      case ValueVar(_, annotatedType) => valueType(annotatedType, env)._2
      case Literal(_, annotatedType) => valueType(annotatedType, env)._2
      case Make(data, tag, targs, vargs) =>
        val (_, dataFlows) = valueType(data, env)
        val (constructorArgs, constructorFlows) = valueTypes(data.targs ++ targs, env)
        val dataDemand = if data.targs.isEmpty then List(Flow(Vector.empty, data.name)) else Nil
        Flow(constructorArgs.toVector, tag) ::
          (dataDemand ++ dataFlows ++ constructorFlows ++ vargs.flatMap(expression(_, env)))
      case Box(value, _) => block(value, env)
    }

    private def valueTypes(tpes: List[ValueType], env: Environment)(using Context): (List[FlowType], Flows) = {
      val results = tpes.map(valueType(_, env))
      (results.map(_._1), results.flatMap(_._2))
    }

    private def valueType(tpe: ValueType, env: Environment)(using Context): (FlowType, Flows) = tpe match {
      case ValueType.Var(id) => (env.typeVariable(id), Nil)
      case ValueType.Data(name, targs) =>
        val (arguments, flows) = valueTypes(targs, env)
        val demand = if arguments.isEmpty then Nil else List(Flow(arguments.toVector, name))
        (MonoValueType.Data(name, arguments), flows ++ demand)
      case ValueType.Boxed(tpe, captures) =>
        val (boxedType, flows) = blockType(tpe, env)
        (MonoValueType.Boxed(boxedType, captures.map(env.capture)), flows)
    }

    private def blockType(tpe: BlockType, env: Environment)(using Context): (MonoBlockType[Projection], Flows) = tpe match {
      case BlockType.Interface(name, targs) =>
        val (arguments, flows) = valueTypes(targs, env)
        (MonoBlockType.Interface(name, arguments), Flow(arguments.toVector, name) :: flows)
      case BlockType.Prompt(answer, capt) =>
        val (answers, flows) = valueTypes(answer, env)
        (MonoBlockType.Prompt(answers, capt.map(env.capture)), flows)
      case BlockType.Resume(result, resultCapt, answer, answerCapt) =>
        val (results, resultFlows) = valueTypes(result, env)
        val (answers, answerFlows) = valueTypes(answer, env)
        (MonoBlockType.Resume(results, resultCapt.map(env.capture), answers, answerCapt.map(env.capture)), resultFlows ++ answerFlows)
      case BlockType.Function(tparams, cparams, vparams, bparams, result) =>
        val local = env.enter(tparams, cparams)
        val valueResults = vparams.map(valueType(_, local))
        val blockResults = bparams.map(blockType(_, local))
        val resultType = valueTypes(result, local)
        (
          MonoBlockType.Function(
            tparams.size,
            cparams.size,
            valueResults.map(_._1),
            blockResults.map(_._1),
            resultType._1
          ),
          valueResults.flatMap(_._2) ++ blockResults.flatMap(_._2) ++ resultType._2
        )
    }
  }

  object solve {
    def filterBounds(bounds: Map[FlowVar, Set[Vector[FlowType]]]): Solution =
      bounds.view.mapValues(filterNonGround).toMap

    def filterNonGround(bounds: Set[Vector[FlowType]]): Set[Vector[GroundType]] =
      bounds.flatMap(filterNonGround)

    def filterNonGround(bound: Vector[FlowType]): Option[Vector[GroundType]] =
      sequence(bound.map(groundValueType(_, Nil, Nil)))

    private def groundValueType(tpe: FlowType, typeBinders: List[Int], captureBinders: List[Int]): Option[GroundType] = tpe match {
      case MonoValueType.Var(_) => None
      case MonoValueType.Bound(level, position) =>
        Option.when(isBound(level, position, typeBinders))(MonoValueType.Bound(level, position))
      case MonoValueType.Data(name, targs) =>
        sequence(targs.map(groundValueType(_, typeBinders, captureBinders))).map(targs => MonoValueType.Data(name, targs.toList))
      case MonoValueType.Boxed(tpe, captures) =>
        for {
          groundType <- groundBlockType(tpe, typeBinders, captureBinders)
          if areBound(captures, captureBinders)
        } yield MonoValueType.Boxed(groundType, captures)
    }

    private def groundBlockType(tpe: MonoBlockType[Projection], typeBinders: List[Int], captureBinders: List[Int]): Option[MonoBlockType[Nothing]] = tpe match {
      case MonoBlockType.Function(tarity, carity, vparams, bparams, result) =>
        val localTypes = tarity :: typeBinders
        val localCaptures = carity :: captureBinders
        for {
          groundVparams <- sequence(vparams.map(groundValueType(_, localTypes, localCaptures)))
          groundBparams <- sequence(bparams.map(groundBlockType(_, localTypes, localCaptures)))
          groundResult <- sequence(result.map(groundValueType(_, localTypes, localCaptures)))
        } yield MonoBlockType.Function(tarity, carity, groundVparams.toList, groundBparams.toList, groundResult.toList)
      case MonoBlockType.Interface(name, targs) =>
        sequence(targs.map(groundValueType(_, typeBinders, captureBinders))).map(targs => MonoBlockType.Interface(name, targs.toList))
      case MonoBlockType.Prompt(answer, capt) =>
        for {
          groundAnswer <- sequence(answer.map(groundValueType(_, typeBinders, captureBinders)))
          if areBound(capt, captureBinders)
        } yield MonoBlockType.Prompt(groundAnswer.toList, capt)
      case MonoBlockType.Resume(result, resultCapt, answer, answerCapt) =>
        for {
          groundResult <- sequence(result.map(groundValueType(_, typeBinders, captureBinders)))
          groundAnswer <- sequence(answer.map(groundValueType(_, typeBinders, captureBinders)))
          if areBound(resultCapt ++ answerCapt, captureBinders)
        } yield MonoBlockType.Resume(groundResult.toList, resultCapt, groundAnswer.toList, answerCapt)
    }

    private def sequence[A](values: Iterable[Option[A]]): Option[Vector[A]] =
      values.foldLeft(Option(Vector.empty[A])) {
        case (Some(result), Some(value)) => Some(result :+ value)
        case _ => None
      }

    private def isBound(level: Int, position: Int, binders: List[Int]): Boolean =
      level >= 0 && position >= 0 && binders.lift(level).exists(position < _)

    private def areBound(captures: Set[MonoCapture], binders: List[Int]): Boolean = captures.forall {
      case MonoCapture.Bound(level, position) => isBound(level, position, binders)
      case MonoCapture.Named(_) => true
    }

    // One specific variant of a type variable
    type Variant = (FlowVar, Vector[FlowType])
    type Variants = List[Variant]

    // Substitution of all combinations of variants of type variables
    type Substitution = Map[FlowVar, Vector[FlowType]]
    type Substitutions = List[Substitution]

    def apply(constraints: Flows)(using Context): Solution = {
      val initial = constraints.groupMap(_.to)(_.from).view.mapValues(_.toSet).toMap
      filterBounds(fixedPoint(initial))
    }

    @annotation.tailrec
    private def fixedPoint(bounds: Map[FlowVar, Set[Vector[FlowType]]])(using Context): Map[FlowVar, Set[Vector[FlowType]]] = {
      val next = bounds.map { case (owner, variants) =>
        owner -> propagate(owner, variants, bounds)
      }
      if next == bounds then bounds else fixedPoint(next)
    }

    private def propagate(
      owner: FlowVar,
      variants: Set[Vector[FlowType]],
      bounds: Map[FlowVar, Set[Vector[FlowType]]]
    )(using Context): Set[Vector[FlowType]] = {
      val result = variants.flatMap { variant =>
        val substitutions = dependencies(variant).foldLeft(List(Map.empty): Substitutions) {
          case (substitutions, dependency) =>
            val alternatives = bounds.getOrElse(dependency, Set.empty).map(dependency -> _).toList
            mapProductAppend(substitutions, alternatives)
        }
        substitutions.map(substitution => variant.map(substitute(_, substitution)))
      }
      rejectGrowingRecursion(owner, result)
      result
    }

    private def substitute(tpe: FlowType, substitution: Substitution): FlowType = tpe match {
      case MonoValueType.Var(Projection(owner, position)) => substitution(owner)(position)
      case MonoValueType.Bound(level, position) => MonoValueType.Bound(level, position)
      case MonoValueType.Data(name, targs) =>
        MonoValueType.Data(name, targs.map(substitute(_, substitution)))
      case MonoValueType.Boxed(tpe, captures) =>
        MonoValueType.Boxed(substitute(tpe, substitution), captures)
    }

    private def substitute(tpe: MonoBlockType[Projection], substitution: Substitution): MonoBlockType[Projection] = tpe match {
      case MonoBlockType.Function(tarity, carity, vparams, bparams, result) =>
        MonoBlockType.Function(
          tarity,
          carity,
          vparams.map(substitute(_, substitution)),
          bparams.map(substitute(_, substitution)),
          result.map(substitute(_, substitution))
        )
      case MonoBlockType.Interface(name, targs) =>
        MonoBlockType.Interface(name, targs.map(substitute(_, substitution)))
      case MonoBlockType.Prompt(answer, capt) =>
        MonoBlockType.Prompt(answer.map(substitute(_, substitution)), capt)
      case MonoBlockType.Resume(result, resultCapt, answer, answerCapt) =>
        MonoBlockType.Resume(result.map(substitute(_, substitution)), resultCapt, answer.map(substitute(_, substitution)), answerCapt)
    }

    private def dependencies(variant: Vector[FlowType]): List[FlowVar] =
      variant.flatMap(dependencies).distinct.toList

    private def dependencies(tpe: FlowType): List[FlowVar] = tpe match {
      case MonoValueType.Var(Projection(owner, _)) => List(owner)
      case MonoValueType.Bound(_, _) => Nil
      case MonoValueType.Data(_, targs) => targs.flatMap(dependencies)
      case MonoValueType.Boxed(tpe, _) => dependencies(tpe)
    }

    private def dependencies(tpe: MonoBlockType[Projection]): List[FlowVar] = tpe match {
      case MonoBlockType.Function(_, _, vparams, bparams, result) =>
        vparams.flatMap(dependencies) ++ bparams.flatMap(dependencies) ++ result.flatMap(dependencies)
      case MonoBlockType.Interface(_, targs) => targs.flatMap(dependencies)
      case MonoBlockType.Prompt(answer, _) => answer.flatMap(dependencies)
      case MonoBlockType.Resume(result, _, answer, _) => (result ++ answer).flatMap(dependencies)
    }

    private def rejectGrowingRecursion(owner: FlowVar, variants: Set[Vector[FlowType]])(using Context): Unit =
      if variants.exists(_.exists(grows(owner, _, guarded = false))) then
        Context.abort(pretty"Detected polymorphic recursion for '${owner}'")

    private def grows(owner: FlowVar, tpe: FlowType, guarded: Boolean): Boolean = tpe match {
      case MonoValueType.Var(Projection(candidate, _)) => guarded && candidate == owner
      case MonoValueType.Bound(_, _) => false
      case MonoValueType.Data(_, targs) => targs.exists(grows(owner, _, guarded = true))
      case MonoValueType.Boxed(tpe, _) => grows(owner, tpe)
    }

    private def grows(owner: FlowVar, tpe: MonoBlockType[Projection]): Boolean = tpe match {
      case MonoBlockType.Function(_, _, vparams, bparams, result) =>
        vparams.exists(grows(owner, _, guarded = true)) ||
          bparams.exists(grows(owner, _)) ||
          result.exists(grows(owner, _, guarded = true))
      case MonoBlockType.Interface(_, targs) => targs.exists(grows(owner, _, guarded = true))
      case MonoBlockType.Prompt(answer, _) => answer.exists(grows(owner, _, guarded = true))
      case MonoBlockType.Resume(result, _, answer, _) => (result ++ answer).exists(grows(owner, _, guarded = true))
    }

    // Cross product of existing substitutions and all variants for one flow variable
    def mapProductAppend(ls: Substitutions, rs: Variants): List[Substitution] =
      for { l <- ls; r <- rs } yield l + r
  }

  object specialize {
    type FunctionNames = Map[(FlowVar, Vector[GroundType]), Id]
    type TypeNames = Map[(FlowVar, Vector[GroundType]), ValueType.Data]
    private type MutableTypeNames = collection.mutable.Map[(FlowVar, Vector[GroundType]), ValueType.Data]

    private def variantKey(variant: Vector[GroundType]): String =
      variant.map(typeKey).mkString("<", ",", ">")

    private def typeKey(tpe: GroundType): String = tpe match
      case MonoValueType.Var(impossible) => impossible
      case MonoValueType.Bound(level, position) => s"V$level.$position"
      case MonoValueType.Data(name, targs) =>
        s"D${name.name.name}[${targs.map(typeKey).mkString(",")}]"
      case MonoValueType.Boxed(tpe, captures) =>
        s"B${blockTypeKey(tpe)}@${captureKey(captures)}"

    private def captureKey(captures: Set[MonoCapture]): String =
      captures.toList.map {
        case MonoCapture.Bound(level, position) => s"$level.$position"
        case MonoCapture.Named(id) => id.name.name
      }.sorted.mkString("{", ",", "}")

    private def blockTypeKey(tpe: MonoBlockType[Nothing]): String = tpe match
      case MonoBlockType.Function(tarity, carity, vparams, bparams, result) =>
        s"[$tarity,$carity](${vparams.map(typeKey).mkString(",")})" +
          s"{${bparams.map(blockTypeKey).mkString(",")}}:${result.map(typeKey).mkString(",")}"
      case MonoBlockType.Interface(name, targs) =>
        s"${name.name.name}[${targs.map(typeKey).mkString(",")}]"
      case MonoBlockType.Prompt(answer, capt) =>
        s"Prompt[${answer.map(typeKey).mkString(",")}@${captureKey(capt)}]"
      case MonoBlockType.Resume(result, resultCapt, answer, answerCapt) =>
        s"Resume[${result.map(typeKey).mkString(",")}@${captureKey(resultCapt)};${answer.map(typeKey).mkString(",")}@${captureKey(answerCapt)}]"

    case class State(
      solution: Solution,
      funNames: FunctionNames,
      tpeNames: TypeNames,
      polyExternDefs: Set[Id],
      substitution: Map[Id, GroundType] = Map.empty
    ) {
      val invertedTpeNames: Map[ValueType.Data, (FlowVar, Vector[GroundType])] =
        tpeNames.map { case (variant, name) => name -> variant }

      def bind(tparams: List[Id], targs: List[GroundType]): State = {
        assert(targs.size == tparams.size, s"Wrong number of type arguments\n  targs: ${targs}\n  tparams: ${tparams}")
        copy(substitution = substitution ++ tparams.zip(targs))
      }

      def isPolyExtern(id: Id) = polyExternDefs.contains(id)

      def variants(id: FlowVar): List[Vector[GroundType]] =
        solution.getOrElse(id, Set.empty).toList.sortBy(variantKey)
    }

    private def instances(id: FlowVar, prefix: Vector[GroundType], tparams: List[Id])(using ctx: State): List[(Vector[GroundType], State)] =
      ctx.variants(id).filter(_.startsWith(prefix)).map { variant =>
        variant -> ctx.bind(tparams, variant.drop(prefix.size).toList)
      }

    def apply(module: ModuleDecl, solution: Solution)(using Context): ModuleDecl = module match
      case ModuleDecl(path, includes, declarations, externs, definitions, exports) =>
        val dctx = DeclarationContext(declarations, externs)
        // Externs stay polymorphic, unless their signature mentions a type that is specialized.
        val polyExternDefs: Set[Id] = externs.collect {
          case Extern.Def(id, _, tparams, cparams, vparams, bparams, ret, _, _) if tparams.nonEmpty &&
            !isSpecialized(BlockType.Function(tparams, cparams, vparams.map(_.tpe), bparams.map(_.tpe), List(ret)))(using dctx) => id
        }.toSet
        var monoFunNames: FunctionNames = Map.empty
        val monoTpeNames: MutableTypeNames = collection.mutable.Map.empty
        solution.toList.sortBy((id, _) => id.name.name).foreach((id, targs) =>
          if (polyExternDefs.contains(id)) {
            targs.toList.sortBy(variantKey).foreach(vb => monoFunNames += ((id, vb) -> id))
          } else if (dctx.findData(id).isDefined) {
            val data = dctx.findData(id).get
            targs.toList.sortBy(variantKey).foreach(vb => freshMonoTypeName(data.id, vb, monoTpeNames))
          } else {
            targs.toList.sortBy(variantKey).foreach { variant =>
              val name =
                if variant.isEmpty || id.isInstanceOf[symbols.ExternInterface] then id
                else Id(id)
              monoFunNames += ((id, variant) -> name)
            }
          }
        )

        declarations.foreach {
          case Data(id, List(), _) => monoTpeNames += ((id, Vector.empty) -> ValueType.Data(id, List.empty))
          case Interface(id, List(), _) => monoFunNames += ((id, Vector.empty) -> id)
          case _ => ()
        }

        val monoContext = State(solution, monoFunNames, monoTpeNames.toMap, polyExternDefs)
        val monoDecls = declarations.flatMap(monomorphize(_)(using monoContext)(using dctx))
        val monoDefs = monomorphize(definitions)(using monoContext)(using Context, dctx)
        val monoExterns = externs.flatMap(monomorphize(_)(using monoContext)(using Context, dctx))
        ModuleDecl(path, includes, monoDecls, monoExterns, monoDefs, exports)

    /** Does the type mention an instance of a generic data type or interface? */
    private def isSpecialized(tpe: ValueType)(using dctx: DeclarationContext): Boolean = tpe match
      case ValueType.Var(_) => false
      case ValueType.Data(name, targs) => targs.nonEmpty && dctx.findData(name).isDefined || targs.exists(isSpecialized)
      case ValueType.Boxed(tpe, _) => isSpecialized(tpe)

    private def isSpecialized(tpe: BlockType)(using dctx: DeclarationContext): Boolean = tpe match
      case BlockType.Function(_, _, vparams, bparams, result) => (vparams ++ result).exists(isSpecialized) || bparams.exists(isSpecialized)
      case BlockType.Interface(name, targs) => targs.nonEmpty && dctx.findInterface(name).isDefined || targs.exists(isSpecialized)
      case BlockType.Prompt(answer, _) => answer.exists(isSpecialized)
      case BlockType.Resume(result, _, answer, _) => (result ++ answer).exists(isSpecialized)

    def monomorphize(extern: Extern)(using ctx: State)(using Context, DeclarationContext): List[Extern] = extern match
      case d: Extern.Def if d.tparams.isEmpty => List(instantiate(d, d.id))
      case d: Extern.Def if !ctx.isPolyExtern(d.id) =>
        ctx.variants(d.id).map { variant =>
          val instance = instantiate(d, ctx.funNames(d.id, variant))(using ctx.bind(d.tparams, variant.toList))
          val renamer = Renamer()
          renamer.withBindings(d.cparams ++ d.vparams.map(_.id) ++ d.bparams.map(_.id)) { renamer.rewrite(instance) }
        }
      case other => List(other)

    private def instantiate(extern: Extern.Def, name: Id)(using ctx: State)(using Context, DeclarationContext): Extern.Def = extern match
      case Extern.Def(_, signature, _, cparams, vparams, bparams, ret, capture, body) =>
        Extern.Def(name, signature, Nil, cparams, vparams map monomorphize, bparams map monomorphize, monomorphize(ret), capture, monomorphize(body))

    def monomorphize(body: ExternBody[ExternSplice])(using ctx: State)(using Context, DeclarationContext): ExternBody[ExternSplice] = body match
      case ExternBody.StringExternBody(featureFlag, template) =>
        ExternBody.StringExternBody(featureFlag, template.map {
          case ExternSplice.Value(expr) => ExternSplice.Value(monomorphize(expr))
          case ExternSplice.TypeArg(tpe) => ExternSplice.TypeArg(monomorphize(tpe))
        })
      case unsupported => unsupported

    def monomorphize(definitions: List[Toplevel])(using ctx: State)(using Context, DeclarationContext): List[Toplevel] =
      definitions.flatMap(monomorphize)

    def monomorphize(toplevel: Toplevel)(using ctx: State)(using Context, DeclarationContext): List[Toplevel] = toplevel match
      case Toplevel.Def(id, BlockLit(List(), cparams, vparams, bparams, body)) =>
        List(Toplevel.Def(id, Renamer.rename(BlockLit(List.empty, cparams, vparams map monomorphize, bparams map monomorphize, monomorphize(body)))))
      case Toplevel.Def(id, BlockLit(tparams, cparams, vparams, bparams, body)) =>
        ctx.variants(id).map { variant =>
          given State = ctx.bind(tparams, variant.toList)
          Toplevel.Def(ctx.funNames(id, variant), Renamer.rename(BlockLit(List.empty, cparams, vparams map monomorphize, bparams map monomorphize, monomorphize(body))))
        }
      case Toplevel.Def(id, block) =>
        List(Toplevel.Def(id, monomorphize(block)))
      case Toplevel.Val(id, binding) =>
        List(Toplevel.Val(id, monomorphize(binding)))

    def monomorphize(decl: Declaration)(using ctx: State)(using DeclarationContext): List[Declaration] = decl match
      case Data(id, tparams, constructors) =>
        val monoTypes = ctx.variants(id)
        // a polymorphic type without instances is unused
        if (monoTypes.isEmpty && tparams.nonEmpty) {
          Nil
        } else if (monoTypes.isEmpty) {
          List(Data(id, tparams, constructors.flatMap(monomorphize(_, Vector.empty))))
        } else {
          monoTypes.map { variant =>
            given State = ctx.bind(tparams, variant.toList)
            Declaration.Data(ctx.tpeNames(id, variant).name, List.empty, constructors.flatMap(constr => monomorphize(constr, variant)))
          }
        }
      case Interface(id, tparams, properties) =>
        val monoTypes = ctx.variants(id)
        if (monoTypes.isEmpty) {
          List(Declaration.Interface(id, tparams, properties.flatMap(monomorphize(_, Vector.empty))))
        } else {
          monoTypes.map { variant =>
            given State = ctx.bind(tparams, variant.toList)
            val monoProp = properties.flatMap(prop => monomorphize(prop, variant))
            val interfaceName = ctx.funNames(id, variant)
            if (interfaceName == id) {
              Declaration.Interface(interfaceName, tparams, monoProp)
            } else {
              Declaration.Interface(interfaceName, List.empty, monoProp)
            }
          }
        }

    def monomorphize(property: Property, variant: Vector[GroundType])(using ctx: State)(using DeclarationContext): List[Property] = property match {
      case Property(id, tpe@BlockType.Function(tparams, cparams, vparams, bparams, result)) => {
        instances(id, variant, tparams).map { (baseTypes, local) =>
          Property(ctx.funNames((id, baseTypes)), monomorphize(tpe)(using local))
        }
      }
      case Property(id, tpe) => List(Property(id, monomorphize(tpe)))
    }

    def monomorphize(constructor: Constructor, variant: Vector[GroundType])(using ctx: State)(using DeclarationContext): List[Constructor] = constructor match
      case Constructor(id, tparams, fields) =>
        instances(id, variant, tparams).map { (baseTypes, local) =>
          Constructor(ctx.funNames(id, baseTypes), List.empty, fields.map(monomorphize(_)(using local)))
        }

    def monomorphize(block: Block)(using ctx: State)(using Context, DeclarationContext): Block = block match
      case b: BlockLit => monomorphize(b)
      case b: BlockVar => monomorphize(b)
      case New(impl) => New(monomorphize(impl))
      case Unbox(pure) => Unbox(monomorphize(pure))

    def monomorphize(impl: Implementation)(using ctx: State)(using Context, DeclarationContext): Implementation = impl match
      case Implementation(BlockType.Interface(name, targs), operations) =>
        val variant = (targs map toGroundType).toVector
        Implementation(BlockType.Interface(replacementFun(name, targs), List.empty), operations.flatMap(op => monomorphize(op, variant)))

    def monomorphize(operation: Operation, variant: Vector[GroundType])(using ctx: State)(using Context, DeclarationContext): List[Operation] = operation match
      case Operation(name, tparams, cparams, vparams, bparams, body) =>
        instances(name, variant, tparams).map { (baseTypes, local) =>
          Operation(
            ctx.funNames(name, baseTypes),
            List.empty,
            cparams,
            vparams.map(monomorphize(_)(using local)),
            bparams.map(monomorphize(_)(using local)),
            monomorphize(body)(using local)
          )
        }


    def monomorphize(block: BlockLit)(using ctx: State)(using Context, DeclarationContext): BlockLit = block match
      case BlockLit(tparams, cparams, vparams, bparams, body) =>
        BlockLit(List.empty, cparams, vparams map monomorphize, bparams map monomorphize, monomorphize(body))

    def monomorphize(block: BlockVar)(using ctx: State)(using DeclarationContext): BlockVar = block match
      case BlockVar(id, annotatedTpe, annotatedCapt) => BlockVar(id, monomorphize(annotatedTpe), annotatedCapt)

    def monomorphize(field: Field)(using ctx: State)(using DeclarationContext): Field = field match
      // fields of different instances are distinct (backends like Chez define one accessor per field)
      case Field(id, tpe) => Field(Id(id), monomorphize(tpe))

    private def specializeCall(callee: BlockVar, targs: List[ValueType])(using ctx: State)(using DeclarationContext): (BlockVar, List[ValueType]) =
      if ctx.isPolyExtern(callee.id) then
        callee -> targs.map(monomorphize)
      else
        val function = callee.functionType
        val groundTypes = targs.map(toGroundType)
        val local = ctx.bind(function.tparams, groundTypes)
        val replacement = replacementFun(callee.id, targs)
        BlockVar(replacement, monomorphize(function)(using local), callee.annotatedCapt) -> Nil

    def monomorphize(stmt: Stmt)(using ctx: State)(using Context, DeclarationContext): Stmt = stmt match
      case Return(exprs) =>
        Return(exprs map monomorphize)
      case Val(ids, binding, body) =>
        Val(ids, monomorphize(binding), monomorphize(body))
      case Var(ref, init, capture, body) =>
        Var(ref, monomorphize(init), capture, monomorphize(body))
      case ImpureApp(id, callee, targs, vargs, bargs, body) =>
        val (monoCallee, monoTargs) = specializeCall(callee, targs)
        ImpureApp(id, monoCallee, monoTargs, vargs map monomorphize, bargs map monomorphize, monomorphize(body))
      case App(callee: BlockVar, targs, vargs, bargs) =>
        val (monoCallee, monoTargs) = specializeCall(callee, targs)
        App(monoCallee, monoTargs, vargs map monomorphize, bargs map monomorphize)
      case App(Unbox(ValueVar(id, ValueType.Boxed(function: BlockType.Function, captures))), targs, vargs, bargs) if targs.nonEmpty =>
        val local = ctx.bind(function.tparams, targs.map(toGroundType))
        val monoType = ValueType.Boxed(monomorphize(function)(using local), captures)
        App(Unbox(ValueVar(id, monoType)), List.empty, vargs map monomorphize, bargs map monomorphize)
      case App(callee, targs, vargs, bargs) =>
        if targs.nonEmpty then Context.abort(pretty"Polymorphic application has no stable flow variable: ${callee}")
        App(monomorphize(callee), Nil, vargs map monomorphize, bargs map monomorphize)
      case Let(id, cparams, binding, body) =>
        Let(id, cparams, monomorphize(binding), monomorphize(body))
      case If(cond, thn, els) =>
        If(monomorphize(cond), monomorphize(thn), monomorphize(els))
      case Invoke(callee, method, methodTpe: BlockType.Function, targs, vargs, bargs) =>
        val receiverTargs = callee.tpe match
          case BlockType.Interface(_, arguments) => arguments
          case other => Context.abort(pretty"Expected an interface receiver, but found '${other}'")
        val combinedTargs = receiverTargs ++ targs
        val replacementMethod = replacementFun(method, combinedTargs)
        val local = ctx.bind(methodTpe.tparams, targs.map(toGroundType))
        Invoke(monomorphize(callee), replacementMethod, monomorphize(methodTpe)(using local), Nil, vargs map monomorphize, bargs map monomorphize)
      case Invoke(_, _, other, _, _, _) =>
        Context.abort(pretty"Expected a function method type, but found '${other}'")
      case Resume(k, body) =>
        Resume(monomorphize(k), monomorphize(body))
      case Reset(body) =>
        Reset(monomorphize(body))
      case Def(id, BlockLit(List(), cparams, vparams, bparams, bbody), body) =>
        Stmt.Def(id, BlockLit(List.empty, cparams, vparams map monomorphize, bparams map monomorphize, monomorphize(bbody)), monomorphize(body))
      case Def(id, BlockLit(tparams, cparams, vparams, bparams, bbody), body) =>
        val monoTypes = ctx.variants(id)
        // Monomorphizing inner functions may yield multiple definitions
        // which then need to be nested
        def nestDefs(defnTypes: List[Vector[GroundType]]): Stmt = defnTypes match {
          case head :: next =>
            val local = ctx.bind(tparams, head.toList)
            Stmt.Def(
              ctx.funNames(id, head),
              BlockLit(
                List.empty,
                cparams,
                vparams.map(monomorphize(_)(using local)),
                bparams.map(monomorphize(_)(using local)),
                monomorphize(bbody)(using local)
              ),
              nestDefs(next)
            )
          case Nil => monomorphize(body)
        }
        nestDefs(monoTypes)
      case Def(id, block, body) =>
        val monoBlock = monomorphize(block)
        val monoBody = monomorphize(body)
        Def(id, monoBlock, monoBody)
      case Shift(prompt, k, body) =>
        Shift(monomorphize(prompt), monomorphize(k), monomorphize(body))
      case Match(scrutinee, matchTpe, clauses, default) =>
        // We need the type of the scrutinee, to be able to only monomorphize the cases to this variant
        val monoScrut = monomorphize(scrutinee)
        val variant = monoScrut.tpe match {
          // Get the type of this variant by inverting the monomorphized name of the scrutinee
          case t: ValueType.Data => ctx.invertedTpeNames.getOrElse(t, (t.name, Vector.empty))(1)
          // Ignore variant if we are matching on anything else (examples/pos/bidirectional/typeparametric.effekt)
          case _ => Vector.empty
        }

        Match(monoScrut, matchTpe map monomorphize, clauses.flatMap(clause => monomorphize(clause, variant)), monomorphize(default))
      case Get(id, annotatedTpe, ref, annotatedCapt, body) =>
        Get(id, monomorphize(annotatedTpe), ref, annotatedCapt, monomorphize(body))
      case Put(ref, annotatedCapt, value, body) =>
        Put(ref, annotatedCapt, monomorphize(value), monomorphize(body))
      case Alloc(id, init, region, annotatedCapt, body) =>
        Alloc(id, monomorphize(init), region, annotatedCapt, monomorphize(body))
      case Region(body) =>
        Region(monomorphize(body))
      case Hole(tpe, span) =>
        Hole(tpe map monomorphize, span)

    def monomorphize(clause: (Id, BlockLit), variant: Vector[GroundType])(using ctx: State)(using Context, DeclarationContext): List[(Id, BlockLit)] = clause match
      case (id, BlockLit(tparams, cparams, vparams, bparams, body)) =>
        instances(id, variant, tparams).map { (baseTypes, local) =>
          val monoBlockLit: Block.BlockLit = BlockLit(
            List.empty,
            cparams,
            vparams.map(monomorphize(_)(using local)),
            bparams.map(monomorphize(_)(using local)),
            monomorphize(body)(using local)
          )
          (ctx.funNames(id, baseTypes), monoBlockLit)
        }

    def monomorphize(opt: Option[Stmt])(using ctx: State)(using Context, DeclarationContext): Option[Stmt] = opt match
      case None => None
      case Some(stmt) => Some(monomorphize(stmt))

    def monomorphize(expr: Expr)(using ctx: State)(using Context, DeclarationContext): Expr = expr match
      case Literal(value, annotatedType) =>
        Literal(value, monomorphize(annotatedType))
      case PureApp(b, targs, vargs) =>
        val (monoCallee, monoTargs) = specializeCall(b, targs)
        PureApp(monoCallee, monoTargs, vargs map monomorphize)
      case Make(data, tag, targs, vargs) =>
        val combinedTargs = data.targs ++ targs
        val replacementTag = replacementFun(tag, combinedTargs)
        Make(replacementData(data.name, data.targs), replacementTag, List.empty, vargs map monomorphize)
      case Box(b, annotatedCapture) =>
        Box(monomorphize(b), annotatedCapture)
      case ValueVar(id, annotatedType) =>
        ValueVar(id, monomorphize(annotatedType))

    def monomorphize(valueParam: ValueParam)(using State, DeclarationContext): ValueParam = valueParam match
      case ValueParam(id, tpe) => ValueParam(id, monomorphize(tpe))

    def monomorphize(blockParam: BlockParam)(using State, DeclarationContext): BlockParam = blockParam match
      case BlockParam(id, tpe, capt) =>
        BlockParam(id, monomorphize(tpe), capt)

    def monomorphize(blockType: BlockType)(using ctx: State)(using DeclarationContext): BlockType = blockType match {
      case BlockType.Function(tparams, cparams, vparams, bparams, result) =>
        BlockType.Function(List.empty, cparams, vparams map monomorphize, bparams map monomorphize, result map monomorphize)
      case BlockType.Interface(name, targs) =>
        val funName = ctx.funNames.getOrElse((name, (targs map toGroundType).toVector), name)
        // Special case here if we didn't change the name (e.g. extern interfaces),
        // then we don't change the targs for typechecking to work
        if (funName == name) {
          BlockType.Interface(funName, targs map monomorphize)
        } else {
          BlockType.Interface(funName, List.empty)
        }
      case BlockType.Prompt(answer, capt) =>
        BlockType.Prompt(answer map monomorphize, capt)
      case BlockType.Resume(result, resultCapt, answer, answerCapt) =>
        BlockType.Resume(result map monomorphize, resultCapt, answer map monomorphize, answerCapt)
    }

    def monomorphize(valueType: ValueType)(using ctx: State)(using dctx: DeclarationContext): ValueType = valueType match {
      case ValueType.Var(name) => monomorphize(ctx.substitution(name))
      // We do not monomorphize targs here, because our name lookup for types is looking for
      // Option[Option[Int]] -> Option_Option_Int
      // and not
      // Option[Option_Int] -> Option_Option_Int
      case ValueType.Data(name, targs) => replacementData(name, targs)
      case boxed: ValueType.Boxed => monomorphize(toGroundType(boxed))
    }

    private case class Binders(
      types: List[List[Id]] = Nil,
      captures: List[List[Id]] = Nil
    ) {
      def enter(tparams: List[Id], cparams: List[Id]): Binders =
        Binders(tparams :: types, cparams :: captures)

      def typeIndex(id: Id): Option[(Int, Int)] = binderIndex(id, types)
      def captureIndex(id: Id): Option[(Int, Int)] = binderIndex(id, captures)
      def typeBinder(level: Int, position: Int): Id = types(level)(position)
      def captureBinder(level: Int, position: Int): Id = captures(level)(position)
    }

    def monomorphize(tpe: GroundType)(using ctx: State)(using dctx: DeclarationContext): ValueType =
      monomorphize(tpe, Binders())

    private def monomorphize(tpe: GroundType, binders: Binders)(using ctx: State, dctx: DeclarationContext): ValueType = tpe match {
      case MonoValueType.Var(impossible) => impossible
      case MonoValueType.Bound(level, position) => ValueType.Var(binders.typeBinder(level, position))
      case MonoValueType.Data(name, targs) if containsBound(tpe) =>
        ValueType.Data(name, targs.map(monomorphize(_, binders)))
      case MonoValueType.Data(name, targs) =>
        replacementData(name, targs.toVector)
      case MonoValueType.Boxed(tpe, captures) =>
        ValueType.Boxed(monomorphize(tpe, binders), monomorphize(captures, binders))
    }

    private def monomorphize(captures: Set[MonoCapture], binders: Binders): Captures = captures.map {
      case MonoCapture.Bound(level, position) => binders.captureBinder(level, position)
      case MonoCapture.Named(id) => id
    }

    private def monomorphize(tpe: MonoBlockType[Nothing], binders: Binders)(using ctx: State, dctx: DeclarationContext): BlockType = tpe match {
      case MonoBlockType.Function(tarity, carity, vparams, bparams, result) =>
        val tparams = List.tabulate(tarity)(position => Id(s"A${position}"))
        val cparams = List.tabulate(carity)(position => Id(s"c${position}"))
        val local = binders.enter(tparams, cparams)
        BlockType.Function(
          tparams,
          cparams,
          vparams.map(monomorphize(_, local)),
          bparams.map(monomorphize(_, local)),
          result.map(monomorphize(_, local))
        )
      case MonoBlockType.Interface(name, targs) if targs.exists(containsBound) =>
        BlockType.Interface(name, targs.map(monomorphize(_, binders)))
      case MonoBlockType.Interface(name, targs) =>
        val replacement = ctx.funNames.getOrElse((name, targs.toVector), name)
        if replacement == name then BlockType.Interface(name, targs.map(monomorphize(_, binders)))
        else BlockType.Interface(replacement, Nil)
      case MonoBlockType.Prompt(answer, capt) =>
        BlockType.Prompt(answer.map(monomorphize(_, binders)), monomorphize(capt, binders))
      case MonoBlockType.Resume(result, resultCapt, answer, answerCapt) =>
        BlockType.Resume(
          result.map(monomorphize(_, binders)), monomorphize(resultCapt, binders),
          answer.map(monomorphize(_, binders)), monomorphize(answerCapt, binders))
    }

    private def containsBound(tpe: GroundType): Boolean = tpe match {
      case MonoValueType.Var(impossible) => impossible
      case MonoValueType.Bound(_, _) => true
      case MonoValueType.Data(_, targs) => targs.exists(containsBound)
      case MonoValueType.Boxed(tpe, _) => containsBound(tpe)
    }

    private def containsBound(tpe: MonoBlockType[Nothing]): Boolean = tpe match {
      case MonoBlockType.Function(_, _, vparams, bparams, result) =>
        vparams.exists(containsBound) || bparams.exists(containsBound) || result.exists(containsBound)
      case MonoBlockType.Interface(_, targs) => targs.exists(containsBound)
      case MonoBlockType.Prompt(answer, _) => answer.exists(containsBound)
      case MonoBlockType.Resume(result, _, answer, _) => (result ++ answer).exists(containsBound)
    }

    private def freshMonoTypeName(
      dataName: Id,
      tpes: Vector[GroundType],
      monoTypeNames: MutableTypeNames
    ): ValueType.Data = {
      monoTypeNames.getOrElse((dataName, tpes), {
        val monoData: ValueType.Data = ValueType.Data(Id(dataName), List.empty)
        monoTypeNames += ((dataName, tpes) -> monoData)
        monoData
      })
    }

    def replacementFun(id: FlowVar, targs: List[ValueType])(using ctx: State): Id = {
      if (targs.isEmpty) return id
      val baseTypes: Vector[GroundType] = (targs map toGroundType).toVector
      ctx.funNames(id, baseTypes)
    }

    def replacementData(id: Id, targs: Vector[GroundType])(using ctx: State, dctx: DeclarationContext): ValueType.Data = {
      if (targs.isEmpty) return ValueType.Data(id, List.empty)

      dctx.findExternData(id) match {
        case Some(_) => ValueType.Data(id, targs.toList map monomorphize)
        case None => ctx.tpeNames((id, targs))
      }
    }

    def replacementData(id: Id, targs: List[ValueType])(using ctx: State, dctx: DeclarationContext): ValueType.Data = {
      dctx.findExternData(id) match {
        case Some(_) => {
          ValueType.Data(id, targs map monomorphize)
        }
        case None => {
          val baseTypes: Vector[GroundType] = (targs map toGroundType).toVector
          replacementData(id, baseTypes)
        }
      }
    }

    def toGroundType(tpe: ValueType)(using ctx: State): GroundType =
      toGroundType(tpe, Binders())

    private def toGroundType(tpe: ValueType, binders: Binders)(using ctx: State): GroundType = tpe match {
      case ValueType.Var(name) =>
        binders.typeIndex(name) match {
          case Some((level, position)) => MonoValueType.Bound(level, position)
          case None => ctx.substitution(name)
        }
      case ValueType.Data(name, targs) => MonoValueType.Data(name, targs.map(toGroundType(_, binders)))
      case ValueType.Boxed(tpe, captures) =>
        MonoValueType.Boxed(toGroundType(tpe, binders), toMonoCaptures(captures, binders))
    }

    private def toMonoCaptures(captures: Captures, binders: Binders): Set[MonoCapture] = captures.map { id =>
      binders.captureIndex(id) match {
        case Some((level, position)) => MonoCapture.Bound(level, position)
        case None => MonoCapture.Named(id)
      }
    }

    private def toGroundType(tpe: BlockType, binders: Binders)(using ctx: State): MonoBlockType[Nothing] = tpe match {
      case BlockType.Function(tparams, cparams, vparams, bparams, result) =>
        val local = binders.enter(tparams, cparams)
        MonoBlockType.Function(
          tparams.size,
          cparams.size,
          vparams.map(toGroundType(_, local)),
          bparams.map(toGroundType(_, local)),
          result.map(toGroundType(_, local))
        )
      case BlockType.Interface(name, targs) =>
        MonoBlockType.Interface(name, targs.map(toGroundType(_, binders)))
      case BlockType.Prompt(answer, capt) =>
        MonoBlockType.Prompt(answer.map(toGroundType(_, binders)), toMonoCaptures(capt, binders))
      case BlockType.Resume(result, resultCapt, answer, answerCapt) =>
        MonoBlockType.Resume(
          result.map(toGroundType(_, binders)), toMonoCaptures(resultCapt, binders),
          answer.map(toGroundType(_, binders)), toMonoCaptures(answerCapt, binders))
    }
  }
}
