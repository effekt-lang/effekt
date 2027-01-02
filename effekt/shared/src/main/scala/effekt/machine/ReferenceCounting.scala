package effekt
package machine

import effekt.machine.analysis.*

import scala.collection.immutable.ListSet
import scala.collection.mutable

/**
 * Makes reference counting explicit, by inserting [[Share]] and [[Erase]].
 *
 * A value of a counted type (see [[isCounted]]) is either owned or borrowed at each point of a statement.
 * An owned value is consumed exactly once. These statements consume the values they are given:
 *
 *   - `jump` (the arguments for the label's owned parameters), `invoke`, `return` and `jump!`,
 *   - `make` and `new` (the values they store), `var` and `storeVar` (the value they store),
 *   - `push` and `reset` (the free variables of their frame), `resume` (the resumption),
 *   - `let!` (its arguments but those for borrowed parameters of the extern), and `coerce` between counted types,
 *   - `erase`.
 *
 * An owned value is shared before each such use but its last one, and erased right after it is bound if
 * it is not used at all. A borrowed value is never consumed: it is shared before each such use.
 *
 * Borrowed values are:
 *
 *   - the borrowed parameters of a label, which its caller keeps alive while the label runs,
 *   - in the rest of `push` and `reset`, the free variables of the frame, which the frame owns,
 *   - the fields that a switch on a borrowed value binds,
 *   - string literals, which the program owns.
 *
 * An extern definition lists the parameters it borrows (`borrows`): the caller keeps such an argument alive
 * during the call, and erases it afterwards if it owns it and does not use it any more. An async extern
 * holds the stack until it returns to it, which keeps the values borrowed here alive; the owned ones
 * go into a frame pushed before `jump!`, which erases them when the extern returns to it.
 *
 * A borrowed value stays alive as long as the frames below are not captured, so `shift` shares the
 * borrowed values that its rest uses, which then owns them.
 *
 * A mutable variable keeps owning its value, so a value that is loaded and used is shared.
 *
 * A switch only inspects its scrutinee. If the scrutinee is owned, each clause first shares the fields it
 * uses, which makes them owned. Then it erases the owned values it does not use itself: the scrutinee, and
 * those that other clauses use.
 *
 * A parameter of a label is borrowed, unless the label consumes it or a caller passes it a value the
 * caller owns (a caller could not erase it after the `jump`, which is its last statement). Parameters of
 * frames, methods and the entry are owned.
 */
object ReferenceCounting {

  def isCounted(tpe: Type): Boolean = tpe match {
    case Positive() | Negative() | Type.Stack() | Type.CTpe(CType.Obj) => true
    case _ => false
  }

  def transform(program: Program): Program = program match {
    case Program(declarations, definitions, entry) =>
      val externs = declarations.collect { case extern: Extern => extern.name -> extern }.toMap
      // the other counted parameters are borrowed; parameters become owned until no use demands more
      val owned = mutable.Set.from(entry.environment.indices.map { i => (entry.name, i) })
      for { extern <- externs.values; (p, i) <- extern.parameters.zipWithIndex if !extern.borrows.contains(p.name) } owned += ((extern.name, i))
      var result: List[Definition] = Nil
      var before = -1
      while (owned.size != before) {
        before = owned.size
        result = definitions.map(transform(_, owned, externs))
      }
      Program(declarations, result, entry)
  }

  /**
   * @param label the current label
   * @param borrowed the values that are borrowed here
   * @param owned the owned parameters of all labels and externs, by position
   */
  case class Context(label: Label, borrowed: Set[Variable], owned: mutable.Set[(String, Int)], externs: Map[String, Extern]) {
    def isBorrowed(v: Variable): Boolean = borrowed.contains(v)
    def borrowing(vs: Iterable[Variable]): Context = copy(borrowed = borrowed ++ vs.filter(v => isCounted(v.tpe)))
    def owning: Context = copy(borrowed = Set.empty)
    /** A statement consumes `v`. If it is a borrowed parameter, the label has to own it. */
    def demand(v: Variable): Unit =
      if (isBorrowed(v) && label.environment.contains(v)) { owned += ((label.name, label.environment.indexOf(v))) }
  }

  def transform(definition: Definition, owned: mutable.Set[(String, Int)], externs: Map[String, Extern]): Definition = definition match {
    case Definition(label, body) =>
      val borrowed = label.environment.zipWithIndex.collect { case (p, i) if isCounted(p.tpe) && !owned((label.name, i)) => p }
      given Context = Context(label, borrowed.toSet, owned, externs)
      Definition(label, eraseUnused(label.environment, transform(body)))
  }

  def transform(statement: Statement)(using C: Context): Statement = statement match {
    case Jump(label, arguments) =>
      val consumed = ownedArguments(label.name, arguments)
      arguments.zipWithIndex.foreach { case (argument, i) =>
        if (isCounted(argument.tpe) && !C.isBorrowed(argument)) { C.owned += ((label.name, i)) }
      }
      consume(consumed, Set.empty, Jump(label, arguments))

    case Construct(name, tag, arguments, rest) =>
      consume(arguments, freeVariables(rest), Construct(name, tag, arguments, eraseUnused(List(name), transform(rest))))

    case Switch(scrutinee, clauses, default) =>
      val free = freeVariables(statement).toList
      def clause(c: Clause): Clause = c match {
        case Clause(fields, body) if C.isBorrowed(scrutinee) =>
          Clause(fields, eraseUnused(free, transform(body)(using C.borrowing(fields))))
        case Clause(fields, body) =>
          val rest = eraseUnused(free, transform(body))
          Clause(fields, share(fields.filter(freeVariables(rest).contains), rest))
      }
      Switch(scrutinee, clauses.map { case (tag, c) => (tag, clause(c)) }, default.map(clause))

    case New(name, operations, rest) =>
      consume(freeVariables(operations).toList, freeVariables(rest),
        New(name, operations.map(owningClause), eraseUnused(List(name), transform(rest))))

    case Invoke(receiver, tag, arguments) =>
      consume(receiver :: arguments, Set.empty, Invoke(receiver, tag, arguments))

    case Var(name, init, returnTypes, rest) =>
      consume(List(init), freeVariables(rest), Var(name, init, returnTypes, transform(rest)))

    case LoadVar(name, reference, rest) =>
      LoadVar(name, reference, share(List(name).filter(freeVariables(rest).contains), transform(rest)))

    case StoreVar(reference, value, rest) =>
      consume(List(value), freeVariables(rest), StoreVar(reference, value, transform(rest)))

    case PushFrame(frame, rest) =>
      val environment = freeVariables(frame)
      consume(environment.toList, Set.empty, PushFrame(owningClause(frame), transform(rest)(using C.borrowing(environment))))

    case Return(values) =>
      consume(values, Set.empty, Return(values))

    case Reset(prompt, frame, abortive, rest) =>
      val environment = freeVariables(frame)
      consume(environment.toList, Set.empty, Reset(prompt, owningClause(frame), abortive, transform(rest)(using C.borrowing(environment))))

    case Resume(stack, rest) =>
      consume(List(stack), freeVariables(rest), Resume(stack, transform(rest)))

    case Shift(name, prompt, rest) =>
      val borrowedInRest = freeVariables(rest).toList.filter(C.isBorrowed)
      share(borrowedInRest, Shift(name, prompt, eraseUnused(List(name), transform(rest)(using C.owning))))

    case ForeignCall(name, builtin, arguments, rest) =>
      val consumed = ownedArguments(builtin, arguments)
      val borrowed = arguments.diff(consumed).distinct
      consume(consumed, freeVariables(rest) ++ borrowed, ForeignCall(name, builtin, arguments, eraseUnused(name :: borrowed, transform(rest))))

    case ForeignJump(builtin, arguments) =>
      val consumed = ownedArguments(builtin, arguments)
      arguments.diff(consumed).distinct.filter { value => isCounted(value.tpe) && !C.isBorrowed(value) } match {
        case Nil => consume(consumed, Set.empty, statement)
        case owned =>
          val result = Variable(Transformer.freshName("returned"), C.externs(builtin).returnType)
          PushFrame(Clause(List(result), erase(owned, Return(List(result)))), transform(statement)(using C.borrowing(owned)))
      }

    case Coerce(name, value, rest) if isCounted(value.tpe) && isCounted(name.tpe) =>
      consume(List(value), freeVariables(rest), Coerce(name, value, eraseUnused(List(name), transform(rest))))

    case Coerce(name, value, rest) =>
      Coerce(name, value, transform(rest))

    case LiteralInt(name, value, rest) => LiteralInt(name, value, transform(rest))
    case LiteralByte(name, value, rest) => LiteralByte(name, value, transform(rest))
    case LiteralDouble(name, value, rest) => LiteralDouble(name, value, transform(rest))
    case LiteralBool(name, value, rest) => LiteralBool(name, value, transform(rest))
    case LiteralUnit(name, rest) => LiteralUnit(name, transform(rest))
    case LiteralUTF8String(name, utf8, rest) => LiteralUTF8String(name, utf8, transform(rest)(using C.borrowing(List(name))))

    case Hole(span) => Hole(span)

    case Share(_, _) | Erase(_, _) =>
      sys.error("Reference counting is already explicit")
  }

  /** The arguments for the owned parameters of a label or extern. */
  def ownedArguments(name: String, arguments: Environment)(using C: Context): Environment =
    arguments.zipWithIndex.collect { case (argument, i) if C.owned((name, i)) => argument }

  /** A clause of a frame or method: it owns its parameters, and the values it gets from its frame or closure. */
  def owningClause(clause: Clause)(using C: Context): Clause = clause match {
    case Clause(parameters, body) => Clause(parameters, eraseUnused(parameters, transform(body)(using C.owning))(using C.owning))
  }

  /**
   * Shares the values that `statement` consumes, but for the last use of owned ones: a borrowed value
   * each time, an owned value once for every time it occurs again in `values`, and once more if `rest`
   * uses it.
   */
  def consume(values: Environment, rest: collection.Set[Variable], statement: Statement)(using C: Context): Statement =
    share(values.tails.collect {
      case value :: later if C.isBorrowed(value) || later.contains(value) || rest.contains(value) => value
    }.toList, statement)

  def share(values: Environment, statement: Statement)(using C: Context): Statement =
    values.filter { value => isCounted(value.tpe) }.foldRight(statement) { (value, rest) =>
      C.demand(value); Share(value, rest)
    }

  def erase(values: Environment, statement: Statement)(using C: Context): Statement =
    values.filter { value => isCounted(value.tpe) && !C.isBorrowed(value) }.foldRight(statement)(Erase(_, _))

  /** Erases the owned values that `statement` does not use. */
  def eraseUnused(values: Environment, statement: Statement)(using C: Context): Statement = {
    val used = freeVariables(statement)
    erase(values.filterNot(used.contains), statement)
  }
}
