package effekt
package machine

import kiama.output.ParenPrettyPrinter
import kiama.output.PrettyPrinterTypes.Document

import scala.language.implicitConversions

object PrettyPrinter extends ParenPrettyPrinter {

  override val defaultIndent = 2

  // def format(prog: Program): Document = pretty(toDoc(prog), 80)
  def format(definitions: List[Definition]): Document = pretty(vsep(definitions.map(toDoc), line), 2)

  val show: PartialFunction[Any, String] = PartialFunction.empty

  implicit def toDoc(v: Variable): Doc = string(v.name)

  implicit def toDoc(v: Label): Doc = string(v.name)

  def toDoc(clause: Clause): Doc = clause match {
    case Clause(parameters, body) => braces(space <> toDoc(parameters) <+> "=>" <> group(nest(line <> toDocStmts(body)) <> line))
  }

  def toDoc(e: Environment): Doc = parens(e map {
    case Variable(name, tpe) => name <+> ":" <+> toDoc(tpe)
  })

  def toDoc(tpe: Type): Doc = tpe match {
    case Positive()          => "Positive"
    case Negative()          => "Negative"
    case Type.Prompt()       => "Prompt"
    case Type.Stack()        => "Stack"
    case Type.Int()          => "Int"
    case Type.Byte()         => "Byte"
    case Type.Bool()         => "Bool"
    case Type.Unit()         => "Unit"
    case Type.Double()       => "Double"
    case Type.Reference(tpe) => toDoc(tpe) <> "*"
    case Type.CTpe(name)    => s"CType(${name})" 
  }

  def toDoc(defi: Definition): Doc = defi match {
    case Definition(label, body) =>
      "def" <+> label.name <> toDoc(label.environment) <+> "=" <+> block(toDocStmts(body))
  }

  def toDoc(stmt: Statement): Doc =
    stmt match {
      // terminators that do not require a block to be readable:
      case _ : (Return | Jump | Invoke | Switch | Reset | Shift) => toDocStmts(stmt)
      case other => block(toDocStmts(stmt))
    }


  def toDocStmts(stmt: Statement): Doc = stmt match {

    case Jump(label, arguments) =>
      "jump" <+> label <> parens(arguments map toDoc)

    case Construct(name, tag, arguments, rest) =>
      "let" <+> name <+> "=" <+> tag.toString <> parens(arguments map toDoc) <> ";" <> line <> toDocStmts(rest)

    case Switch(scrutinee, clauses, default) =>
      val cls = clauses.map { case (idx, cl) => idx.toString <+> ":" <+> toDoc(cl) }
      val d = default.map(d => space <> "else" <+> toDoc(d)).getOrElse(emptyDoc)
      "switch" <+> scrutinee <+> line <> indent(vcat(cls)) <> d

    case New(name, operations, rest) =>
      "let" <+> name <+> "=" <+> "new" <+> block(operations map toDoc) <> ";" <> line <> toDocStmts(rest)

    case Invoke(receiver, tag, arguments) =>
      "invoke" <+> receiver <> "." <> tag.toString <> parens(arguments map toDoc)

    case Var(name, init, returnTypes, rest) =>
      "var" <+> name <+> "=" <+> toDoc(init) <> ";" <> line <> toDocStmts(rest)

    case LoadVar(name, reference, rest) =>
      "let" <+> name <+> "=" <+> "loadVar" <> parens(toDoc(reference)) <> ";" <> line <> toDocStmts(rest)

    case StoreVar(reference, value, rest) =>
      "storeVar" <> parens(List(reference, value) map toDoc) <> ";" <> line <> toDocStmts(rest)

    case PushFrame(Clause(parameters, body), rest) =>
      "val" <+> toDoc(parameters) <+> "=" <+> toDoc(rest) <> ";" <> line <>
        toDocStmts(body)

    case Return(arguments) =>
      "return" <+> hsep(arguments map toDoc, ",")

    case Reset(prompt, frame, rest) =>
      "reset" <+> braces(prompt <+> "=>" <+> nest(line <> toDocStmts(rest)))

    case Resume(stack, rest) =>
      "resume" <+> stack <> ";" <> line <> toDocStmts(rest)

    case Shift(name, prompt, rest) =>
      "shift" <+> prompt <+> braces(name <+> "=>" <+> nest(line <> toDocStmts(rest)))

    case ForeignCall(name, builtin, arguments, rest) =>
      "let!" <+> name <+> "=" <+> builtin <> parens(arguments map toDoc) <> ";" <> line <> toDocStmts(rest)

    case ForeignJump(builtin, arguments) =>
      "jump!" <+> builtin <> parens(arguments map toDoc)

    case LiteralInt(name, value, rest) =>
      "let" <+> name <+> "=" <+> value.toString <> ";" <> line <> toDocStmts(rest)

    case LiteralByte(name, value, rest) =>
      "let" <+> name <+> "=" <+> "0x" <> value.toHexString.toUpperCase <> ";" <> line <> toDocStmts(rest)

    case LiteralDouble(name, value, rest) =>
      "let" <+> name <+> "=" <+> value.toString <> ";" <> line <> toDocStmts(rest)

    case LiteralBool(name, value, rest) =>
      "let" <+> name <+> "=" <+> value.toString <> ";" <> line <> toDocStmts(rest)

    case LiteralUnit(name, rest) =>
      "let" <+> name <+> "=" <+> "()" <> ";" <> line <> toDocStmts(rest)

    case LiteralUTF8String(name, utf8, rest) =>
      "let" <+> name <+> "=" <+> ("\"" + (utf8.map { b => "\\" + f"$b%02x" }).mkString + "\"") <> ";" <> line <> toDocStmts(rest)

    case Coerce(name, value, rest) =>
      "let" <+> name <+> ":" <+> toDoc(name.tpe) <+> "=" <+> "coerce" <+> value <+> ":" <+> toDoc(value.tpe) <> ";" <> line <> toDocStmts(rest)

    case Hole(span) => "<>" <+> s"// @ ${span.range.from.format}"

    case Share(value, rest) =>
      "share" <+> toDoc(value) <> ";" <> line <> toDocStmts(rest)

    case Erase(value, rest) =>
      "erase" <+> toDoc(value) <> ";" <> line <> toDocStmts(rest)

    case Consume(value, fields, rest) =>
      "consume" <+> toDoc(value) <+> parens(fields map toDoc) <> ";" <> line <> toDocStmts(rest)
  }

  def nested(content: Doc): Doc = group(nest(line <> content))

  def parens(docs: List[Doc]): Doc = parens(hsep(docs, comma))

  def brackets(docs: List[Doc]): Doc = brackets(hsep(docs, comma))

  def braces(docs: List[Doc]): Doc = braces(hsep(docs, comma))

  def block(content: Doc): Doc = braces(nest(line <> content) <> line)

  def block(docs: List[Doc]): Doc = block(vsep(docs, line))
}
