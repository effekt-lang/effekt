package effekt
package generator
package chez

import effekt.context.Context
import effekt.core.*
import effekt.symbols.{ Module, Symbol, TermSymbol, Wildcard }
import effekt.util.UByte
import effekt.util.paths.*
import effekt.util.messages.ErrorReporter
import kiama.output.PrettyPrinterTypes.Document
import util.messages.{ INTERNAL_ERROR, NOT_SUPPORTED }

import scala.language.implicitConversions
import scala.util.matching.Regex
import scala.collection.mutable

object TransformerMonadic extends Transformer {

  val chezFeatureFlags: List[String] = List("chezMonadic", "chez")

  def run(expr: chez.Expr): chez.Expr =
    Builtin("run", expr)

  def pure(exprs: List[chez.Expr]): chez.Expr =
    Builtin("pure", exprs*)

  def bind(binding: chez.Expr, params: List[ChezName], body: chez.Block): chez.Expr =
    Builtin("then", binding, chez.Lambda(params, body))

  def runMain(main: ChezName): chez.Expr =
    chez.Builtin("run", chez.Call(main))
}

object TransformerCallCC extends Transformer {

  val chezFeatureFlags: List[String] = List("chezCallCC", "chez")

  def run(expr: chez.Expr): chez.Expr = expr

  def pure(exprs: List[chez.Expr]): chez.Expr = exprs match {
    case List(expr) => expr
    case exprs => Builtin("values", exprs*)
  }

  def bind(binding: chez.Expr, params: List[ChezName], body: chez.Block): chez.Expr = params match {
    case List(param) => chez.Let(List(Binding(param, binding)), body)
    case params => Builtin("call-with-values", chez.Lambda(Nil, binding), chez.Lambda(params, body))
  }

  def runMain(main: ChezName): chez.Expr =
    chez.Builtin("run", chez.Variable(main))
}

trait Transformer {

  val escapeSeqs: Map[Char, String] = Map('\'' -> raw"'", '\"' -> raw"\"", '\\' -> raw"\\", '\n' -> raw"\n", '\t' -> raw"\t", '\r' -> raw"\r")

  def chezFeatureFlags: List[String]

  def run(expr: chez.Expr): chez.Expr
  def pure(exprs: List[chez.Expr]): chez.Expr
  def bind(binding: chez.Expr, params: List[ChezName], body: chez.Block): chez.Expr

  def runMain(main: ChezName): chez.Expr

  def state(id: ChezName, init: chez.Expr, body: chez.Block): chez.Expr =
    Builtin("state", init, chez.Lambda(List(id), body))

  def compilationUnit(mainSymbol: Symbol, mod: Module, core: ModuleDecl)(using ErrorReporter): chez.Block = {
    val definitions = toChez(core)
    chez.Block(generateStateAccessors ++ definitions, Nil, runMain(nameRef(mainSymbol)))
  }

  def toChez(p: ValueParam): ChezName = nameDef(p.id)
  def toChez(p: BlockParam): ChezName = nameDef(p.id)

  def toChez(polymorphic: ModuleDecl)(using ErrorReporter): List[chez.Def] = {
    val module = core.ExternSplices.specialize(polymorphic, core.Type.spliceName)
    val decls = module.declarations.flatMap(toChez)
    val externs = module.externs.flatMap(toChez)
     // TODO FIXME, once there is a let _ = ... in there, we are doomed!
    val defns = module.definitions.map(toChez)
    decls ++ externs ++ defns
  }

  def toChezExpr(stmt: Stmt): chez.Expr = stmt match {
    case Return(exprs) => pure(exprs.map(toChez))
    case App(b, targs, vargs, bargs) => chez.Call(toChez(b), vargs.map(toChez) ++ bargs.map(toChez))
    case Invoke(b, method, methodTpe, targs, vargs, bargs) =>
      chez.Call(chez.Call(chez.Variable(nameRef(method)), List(toChez(b))), vargs.map(toChez) ++ bargs.map(toChez))
    case If(cond, thn, els) => chez.If(toChez(cond), toChezExpr(thn), toChezExpr(els))
    case Val(ids, binding, body) => bind(toChezExpr(binding), ids.map(nameDef), toChez(body))
    case Match(scrutinee, tpe, clauses, default) =>
      val sc = toChez(scrutinee)
      val cls = clauses.map { case (constr, branch) =>
        val names = RecordNames(constr)
        val pred = generateTest(constr, branch.vparams.isEmpty, sc)
        val matcher = chez.Call(chez.Variable(names.matcher), List(sc, toChez(branch)))
        (pred, matcher)
      }
      generateMatch(cls, default.map(toChezExpr))

    case Hole(tpe, span) => chez.Builtin("hole", chez.ChezString(span.range.from.format))

    case Var(ref, init, capt, body) =>
      state(nameDef(ref), toChez(init), toChez(body))

    case Alloc(id, init, region, capt, body) =>
      chez.Let(List(Binding(nameDef(id), chez.Builtin("fresh", chez.Variable(nameRef(region)), toChez(init)))), toChez(body))

    case Reset(body) => chez.Reset(toChez(body))

    case Shift(p, k, body) =>
      val resumed = nameDef(Id("resumed"))
      bind(chez.Shift(nameRef(p.id), chez.Lambda(toChez(k) :: Nil, toChez(body))), List(resumed),
        chez.Block(Nil, Nil, chez.Call(chez.Variable(resumed), Nil)))

    case Resume(k, body) => chez.Call(toChez(k), List(chez.Lambda(Nil, chez.Block(Nil, Nil, toChezExpr(body)))))

    case Region(body) => chez.Builtin("with-region", toChez(body))

    case stmt: (Def | Let | ImpureApp | Get | Put) =>
      chez.Let(Nil, toChez(stmt))
  }

  def toChez(decl: core.Declaration): List[chez.Def] = decl match {
    case Data(did, tparams, ctors) =>
      ctors.flatMap { ctor =>
        generateConstructor(ctor.id, ctor.fields.map(f => f.id)) ++ Option.when(ctor.fields.isEmpty)(generateInstance(ctor.id))
      }

    // We use chez scheme records to also represent capabilities.
    case Declaration.Interface(id, tparams, operations) =>
      generateConstructor(id, operations.map(op => op.id))
  }

  def toChez(decl: core.Extern)(using ErrorReporter): Option[chez.Def] = decl match {
    case Extern.Def(id, qualifiedSignature, tpe, cps, vps, bps, ret, capt, body) =>
      val tBody = body match {
        case ExternBody.StringExternBody(featureFlag, contents) => toChez(contents)
        case ExternBody.Unsupported(missing) =>
          missing.report(chezFeatureFlags)
          chez.Builtin("unreachable")
      }
      Some(chez.Constant(nameDef(id),
        chez.Lambda(vps.map { p => nameDef(p.id) } ++ bps.map { p => nameDef(p.id) },
          tBody)))

    case Extern.Include(ff, contents) =>
      Some(RawDef(contents))

    case Extern.Data(id, tparams, body) =>
      None

    case Extern.Interface(id, tparams, body) =>
      None
  }

  def toChez(t: Template[core.ExternSplice]): chez.Expr =
    chez.RawExpr(t.strings, t.args.map {
      case core.ExternSplice.Value(e) => toChez(e)
      case core.ExternSplice.TypeArg(t) => chez.RawValue(core.Type.spliceName(t))
    })

  def toChez(defn: Toplevel): chez.Def = defn match {
    case Toplevel.Def(id, block) => chez.Constant(nameDef(id), toChez(block))
    case Toplevel.Val(id, binding) => chez.Constant(nameDef(id), run(toChezExpr(binding)))
  }

  def toChez(stmt: Stmt): chez.Block = stmt match {
    case Stmt.Def(id, block, body) =>
      val chez.Block(defs, exprs, result) = toChez(body)
      chez.Block(chez.Constant(nameDef(id), toChez(block)) :: defs, exprs, result)

    case Stmt.Let(Wildcard(), _, binding, body) =>
      toChez(binding) match {
        // drop the binding altogether, if it is of the form:
        //   let _ = myVariable; BODY
        // since this might lead to invalid scheme code.
        case _: chez.Variable => toChez(body)
        case expr =>
          toChez(body) match {
            case chez.Block(Nil, exprs, result) => chez.Block(Nil, expr :: exprs, result)
            case rest => chez.Block(Nil, expr :: Nil, chez.Let(Nil, rest))
          }
      }

    case Stmt.Let(id, _, binding, body) =>
      val chez.Block(defs, exprs, result) = toChez(body)
      chez.Block(chez.Constant(nameDef(id), toChez(binding)) :: defs, exprs, result)

    case Stmt.ImpureApp(id, callee, targs, vargs, bargs, body) =>
      val chez.Block(defs, exprs, result) = toChez(body)
      chez.Block(chez.Constant(nameDef(id), chez.Call(toChez(callee), vargs.map(toChez) ++ bargs.map(toChez))) :: defs, exprs, result)

    case Stmt.Get(id, tpe, ref, capt, body) =>
      val reading = chez.Constant(nameDef(id), chez.Call(chez.Call(nameRef(symbols.builtins.TState.get), nameRef(ref))))
      val chez.Block(defs, exprs, result) = toChez(body)
      chez.Block(reading :: defs, exprs, result)

    case Stmt.Put(ref, capt, value, body) =>
      val writing = chez.Call(chez.Call(nameRef(symbols.builtins.TState.put), nameRef(ref)), toChez(value))
      toChez(body) match {
        case chez.Block(Nil, exprs, result) => chez.Block(Nil, writing :: exprs, result)
        case rest => chez.Block(Nil, writing :: Nil, chez.Let(Nil, rest))
      }


    case other => chez.Block(Nil, Nil, toChezExpr(other))
  }

  def toChez(block: BlockLit): chez.Lambda = block match {
    case BlockLit(tps, cps, vps, bps, body) =>
      chez.Lambda(vps.map(toChez) ++ bps.map(toChez), toChez(body))
  }

  def toChez(block: Block): chez.Expr = block match {
    case BlockVar(id, _, _) =>
      chez.Variable(nameRef(id))

    case b @ BlockLit(tps, cps, vps, bps, body) => toChez(b)

    case Unbox(e) => toChez(e)

    case New(impl) => toChez(impl)
  }

  def toChez(impl: Implementation): chez.Expr =
    val ChezName(name) = nameRef(impl.interface.name)
    chez.Call(chez.Variable(ChezName(name)), impl.operations.map(toChez))

  def toChez(op: Operation): chez.Expr = op match {
    case Operation(name, tps, cps, vps, bps, body) =>
      chez.Lambda(vps.map(toChez) ++ bps.map(toChez), toChez(body))
  }

  def toChez(expr: Expr): chez.Expr = expr match {
    case Literal((), _)         => chez.RawValue("(void)")

    case Literal(s: String, _)  => escape(s)
    case Literal(b: Boolean, _) => if (b) chez.RawValue("#t") else chez.RawValue("#f")
    case Literal(b: Byte, _)    => chez.RawValue(UByte.unsafeFromByte(b).toInt.toString)
    case Literal(n: Long, Type.TInt) => intLiteral(n)
    case l: Literal             => chez.RawValue(l.value.toString)
    case ValueVar(id, _)        => chez.Variable(nameRef(id))

    case PureApp(b, targs, args) => chez.Call(toChez(b), args map toChez)
    case Make(data, tag, targs, Nil) => chez.Variable(RecordNames(tag).instance)
    case Make(data, tag, targs, args) => chez.Call(chez.Variable(nameRef(tag)), args map toChez)

    case Box(b, _) => toChez(b)
  }


  // STATE
  // -----

  // (define (getter ref)
  //  (lambda () (pure (unbox ref))))
  //
  // (define (setter ref)
  //  (lambda (v) (pure (set-box! ref v))))
  def generateStateAccessors: List[chez.Function] = {
    val ref = ChezName("ref")
    val value = ChezName("value")

    val getter = chez.Function(nameDef(symbols.builtins.TState.get), List(ref),
      chez.Lambda(Nil, chez.Builtin("unbox", chez.Variable(ref))))

    val setter = chez.Function(nameDef(symbols.builtins.TState.put), List(ref),
      chez.Lambda(List(value), chez.Builtin("set-box!", chez.Variable(ref), chez.Variable(value))))

    List(getter, setter)
  }

  def escape(scalaString: String): chez.Expr = {
    val parts = mutable.ListBuffer[chez.Expr]()
    val strPart = StringBuilder()
    scalaString.codePoints().forEach {
      case c if escapeSeqs.contains(c.toChar) => strPart.append(escapeSeqs(c.toChar))
      case c if c >= 32 && c <= 126 => strPart.append(String.valueOf(Character.toChars(c)))
      case c if c < 8 * 8 * 8 =>
        strPart.append("\\" + Integer.toString(c, 8).reverse.padTo(3, '0').reverse)
      case c =>
        parts.addOne(chez.RawValue("\"" ++ strPart.mkString ++ "\""))
        strPart.clear()
        parts.addOne(chez.Call(chez.RawExpr("string"), chez.Call(chez.RawExpr("integer->char"),
          chez.RawExpr("#x" ++ c.toHexString))))
    }
    parts.addOne(chez.RawValue("\"" ++ strPart.mkString ++ "\""))

    if (parts.size == 1) {
      parts(0)
    } else {
      chez.Call(chez.RawExpr("string-append"), parts.toList)
    }
  }
}
