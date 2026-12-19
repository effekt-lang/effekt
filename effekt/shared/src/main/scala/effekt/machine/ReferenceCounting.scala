package effekt
package machine

import effekt.machine.analysis.*

import scala.collection.immutable.ListSet

/**
 * Makes reference counting explicit, by inserting [[Share]], [[Erase]] and [[Consume]].
 *
 * Values of a counted type (see [[isCounted]]) are owned: each is consumed exactly once. These consume
 * the values they are given:
 *
 *   - `jump`, `invoke`, `return` and `jump!` (their arguments, and the receiver of `invoke`),
 *   - `make` and `new` (the values they store),
 *   - `push` and `reset` (the free variables of their frame),
 *   - `var` and `storeVar` (the value they store), `resume` (the resumption),
 *   - `let!` (its arguments), and `coerce` between counted types,
 *   - `erase`, and `consume` (the scrutinee of a switch).
 *
 * A value is shared before each such use but its last one, and erased right after it is bound if it is
 * not used at all. A switch inspects its scrutinee without consuming it: each of its clauses consumes
 * the scrutinee with `consume` (or `erase`, in a default clause), and erases the values that other
 * clauses use and it does not. The values a statement binds are owned, except the fields that a switch
 * binds (until `consume`). A method receives the values of its closure's environment that it uses.
 */
object ReferenceCounting {

  def transform(program: Program): Program = program match {
    case Program(declarations, definitions, entry) =>
      Program(declarations, definitions.map(transform), entry)
  }

  def isCounted(tpe: Type): Boolean = tpe match {
    case Positive() | Negative() | Type.Stack() | Type.CTpe(CType.Obj) => true
    case _ => false
  }

  /** Whether a coercion from one type to the other consumes its value. */
  def isCounted(from: Type, into: Type): Boolean = (from, into) match {
    case (Positive(), Negative()) | (Negative(), Positive()) => true
    case (Positive(), Type.CTpe(CType.Obj)) | (Type.CTpe(CType.Obj), Positive()) => true
    case _ => false
  }

  def transform(definition: Definition): Definition = definition match {
    case Definition(label, body) => Definition(label, eraseUnused(label.environment, transform(body)))
  }

  def transform(statement: Statement): Statement = statement match {
    case Jump(label, arguments) =>
      share(arguments, Set.empty, Jump(label, arguments))

    case Construct(name, tag, arguments, rest) =>
      share(arguments, freeVariables(rest), Construct(name, tag, arguments, eraseUnused(List(name), transform(rest))))

    case Switch(scrutinee, clauses, default) =>
      val freeInClauses = ListSet.from(clauses.flatMap(freeVariables)) ++ default.map(freeVariables).getOrElse(ListSet.empty)
      def clause(clause: Clause, isDefault: Boolean): Clause = clause match {
        case Clause(fields, body) =>
          val others = freeInClauses.toList.filterNot(freeVariables(clause).contains)
          if (isDefault) Clause(fields, erase(others, erase(List(scrutinee), transform(body))))
          else Clause(fields, Consume(scrutinee, fields, erase(others, transform(body))))
      }
      share(List(scrutinee), freeInClauses, Switch(scrutinee,
        clauses.map { case (tag, c) => (tag, clause(c, isDefault = false)) },
        default.map(clause(_, isDefault = true))))

    case New(name, operations, rest) =>
      val environment = freeVariables(operations).toList
      share(environment, freeVariables(rest), New(name, operations.map(transformClause), eraseUnused(List(name), transform(rest))))

    case Invoke(receiver, tag, arguments) =>
      share(receiver :: arguments, Set.empty, Invoke(receiver, tag, arguments))

    case Var(name, init, returnTypes, rest) =>
      share(List(init), freeVariables(rest), Var(name, init, returnTypes, transform(rest)))

    case LoadVar(name, reference, rest) =>
      LoadVar(name, reference, eraseUnused(List(name), transform(rest)))

    case StoreVar(reference, value, rest) =>
      share(List(value), freeVariables(rest), StoreVar(reference, value, transform(rest)))

    case PushFrame(frame, rest) =>
      share(freeVariables(frame).toList, freeVariables(rest), PushFrame(transformClause(frame), transform(rest)))

    case Return(values) =>
      share(values, Set.empty, Return(values))

    case Reset(prompt, frame, rest) =>
      share(freeVariables(frame).toList, freeVariables(rest), Reset(prompt, transformClause(frame), transform(rest)))

    case Resume(stack, rest) =>
      share(List(stack), freeVariables(rest), Resume(stack, transform(rest)))

    case Shift(name, prompt, rest) =>
      Shift(name, prompt, eraseUnused(List(name), transform(rest)))

    case ForeignCall(name, builtin, arguments, rest) =>
      share(arguments, freeVariables(rest), ForeignCall(name, builtin, arguments, eraseUnused(List(name), transform(rest))))

    case ForeignJump(builtin, arguments) =>
      share(arguments, Set.empty, ForeignJump(builtin, arguments))

    case Coerce(name, value, rest) if isCounted(value.tpe, name.tpe) =>
      share(List(value), freeVariables(rest), Coerce(name, value, eraseUnused(List(name), transform(rest))))

    case Coerce(name, value, rest) =>
      Coerce(name, value, transform(rest))

    case LiteralInt(name, value, rest) => LiteralInt(name, value, transform(rest))
    case LiteralByte(name, value, rest) => LiteralByte(name, value, transform(rest))
    case LiteralDouble(name, value, rest) => LiteralDouble(name, value, transform(rest))
    case LiteralBool(name, value, rest) => LiteralBool(name, value, transform(rest))
    case LiteralUnit(name, rest) => LiteralUnit(name, transform(rest))
    case LiteralUTF8String(name, utf8, rest) => LiteralUTF8String(name, utf8, eraseUnused(List(name), transform(rest)))

    case Hole(span) => Hole(span)

    case Share(_, _) | Erase(_, _) | Consume(_, _, _) =>
      sys.error("Reference counting is already explicit")
  }

  /** A clause whose parameters are owned: those it does not use are erased. */
  def transformClause(clause: Clause): Clause = clause match {
    case Clause(parameters, body) => Clause(parameters, eraseUnused(parameters, transform(body)))
  }

  /**
   * Shares the values that `statement` consumes, but for their last use: each value once for every
   * time it occurs again in `values`, and once more if `rest` uses it.
   */
  def share(values: Environment, rest: Set[Variable], statement: Statement): Statement =
    values.tails.collect {
      case value :: later if isCounted(value.tpe) && (later.contains(value) || rest.contains(value)) => value
    }.toList.foldRight(statement)(Share(_, _))

  def erase(values: Environment, statement: Statement): Statement =
    values.filter { value => isCounted(value.tpe) }.foldRight(statement)(Erase(_, _))

  /** Erases the values that `statement` does not use. */
  def eraseUnused(values: Environment, statement: Statement): Statement = {
    val used = freeVariables(statement)
    erase(values.filterNot(used.contains), statement)
  }
}
