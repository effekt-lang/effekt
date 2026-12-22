package effekt
package machine

import effekt.machine.analysis.*

import scala.collection.immutable.ListSet
import scala.collection.mutable

/**
 * Makes reference counting explicit, by inserting [[Share]], [[Erase]] and [[Consume]].
 *
 * A value of a counted type (see [[isCounted]]) is either owned or borrowed at each point of a statement.
 * An owned value is consumed exactly once. These statements consume the values they are given:
 *
 *   - `jump` (the arguments for the label's owned parameters), `invoke`, `return` and `jump!`,
 *   - `make` and `new` (the values they store), `var` and `storeVar` (the value they store),
 *   - `push` and `reset` (the free variables of their frame), `resume` (the resumption),
 *   - `let!` (its arguments but those for borrowed parameters of the extern), and `coerce` between counted types,
 *   - `erase`, and `consume` (the scrutinee of a switch).
 *
 * An owned value is shared before each such use but its last one, and erased right after it is bound if
 * it is not used at all. A borrowed value is never consumed: it is shared before each such use.
 *
 * Borrowed values are:
 *
 *   - the borrowed parameters of a label, which its caller keeps alive while the label runs,
 *   - in the rest of `push` and `reset`, the free variables of the frame, which the frame owns,
 *   - the fields that a switch on a borrowed value binds.
 *
 * An extern definition marks the parameters it borrows (`borrow`): the caller keeps such an argument alive
 * during the call, and erases it afterwards if it owns it and does not use it any more. An async extern
 * holds the stack until it returns to it, which keeps the values borrowed here alive; the owned ones
 * go into a frame pushed before `jump!`, which erases them when the extern returns to it.
 *
 * A borrowed value stays alive as long as the frames below are not captured, so `shift` shares the
 * borrowed values that its rest uses, which then owns them.
 *
 * A switch on an owned value inspects it without consuming it: each of its clauses consumes it with
 * `consume` (or `erase`, in a default clause), after which the fields are owned. Each clause erases the
 * owned values that other clauses use and it does not.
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

  /** Whether a coercion from one type to the other consumes its value. */
  def isCounted(from: Type, into: Type): Boolean = (from, into) match {
    case (Positive(), Negative()) | (Negative(), Positive()) => true
    case (Positive(), Type.CTpe(CType.Obj)) | (Type.CTpe(CType.Obj), Positive()) => true
    case _ => false
  }

  /** For each label and extern, which of its parameters are owned. */
  type Ownership = Map[String, List[Boolean]]

  def transform(program: Program): Program = program match {
    case Program(declarations, definitions, entry) =>
      // every counted parameter starts borrowed; parameters become owned until no use demands more
      val externs: Ownership = declarations.collect {
        case Extern(name, _, borrowed, _, _, _) => name -> borrowed.map(!_)
      }.toMap
      val asyncReturns = declarations.collect { case Extern(name, _, _, returnType, true, _) => name -> returnType }.toMap
      var ownership: Ownership = externs ++ definitions.map { case Definition(label, _) =>
        label.name -> label.environment.map { p => !isCounted(p.tpe) }
      }.toMap.updated(entry.name, entry.environment.map(_ => true))
      var result: List[Definition] = Nil
      var changed = true
      while (changed) {
        val demands = mutable.Set.empty[(String, Int)]
        result = definitions.map(transform(_, ownership, asyncReturns, demands))
        ownership = demands.foldLeft(ownership) { case (o, (label, i)) => o.updated(label, o(label).updated(i, true)) }
        changed = demands.nonEmpty
      }
      Program(declarations, result, entry)
  }

  /**
   * @param borrowed the values that are borrowed here
   * @param parameters the borrowed parameters of the label, with their positions
   * @param demands owned parameters this finds: of this label, when it consumes them, and of labels it
   *                jumps to, when it passes them an owned value
   */
  case class Context(ownership: Ownership, asyncReturns: Map[String, Type], borrowed: Set[Variable], label: String,
                     parameters: Map[Variable, Int], demands: mutable.Set[(String, Int)]) {
    def isBorrowed(v: Variable): Boolean = borrowed.contains(v)
    def borrowing(vs: Iterable[Variable]): Context = copy(borrowed = borrowed ++ vs.filter(v => isCounted(v.tpe)))
    def owning: Context = copy(borrowed = Set.empty, parameters = Map.empty)
    def demand(v: Variable): Unit = if (isBorrowed(v)) parameters.get(v).foreach { i => demands += ((label, i)) }
  }

  def transform(definition: Definition, ownership: Ownership, asyncReturns: Map[String, Type], demands: mutable.Set[(String, Int)]): Definition = definition match {
    case Definition(label, body) =>
      val parameters = label.environment.zip(ownership(label.name)).zipWithIndex.collect { case ((p, false), i) => p -> i }.toMap
      given Context = Context(ownership, asyncReturns, parameters.keySet, label.name, parameters, demands)
      Definition(label, eraseUnused(label.environment, transform(body)))
  }

  def transform(statement: Statement)(using C: Context): Statement = statement match {
    case Jump(label, arguments) =>
      val owned = C.ownership.getOrElse(label.name, arguments.map(_ => true))
      arguments.zip(owned).zipWithIndex.foreach {
        case ((argument, false), i) if isCounted(argument.tpe) && !C.isBorrowed(argument) => C.demands += ((label.name, i))
        case _ => ()
      }
      consume(arguments.zip(owned).collect { case (argument, true) => argument }, Set.empty, Jump(label, arguments))

    case Construct(name, tag, arguments, rest) =>
      consume(arguments, freeVariables(rest), Construct(name, tag, arguments, eraseUnused(List(name), transform(rest))))

    case Switch(scrutinee, clauses, default) if C.isBorrowed(scrutinee) =>
      val freeInClauses = ListSet.from(clauses.flatMap(freeVariables)) ++ default.map(freeVariables).getOrElse(ListSet.empty)
      def clause(c: Clause): Clause = c match {
        case Clause(fields, body) =>
          Clause(fields, eraseOthers(freeInClauses, c, transform(body)(using C.borrowing(fields))))
      }
      Switch(scrutinee, clauses.map { case (tag, c) => (tag, clause(c)) }, default.map(clause))

    case Switch(scrutinee, clauses, default) =>
      val freeInClauses = ListSet.from(clauses.flatMap(freeVariables)) ++ default.map(freeVariables).getOrElse(ListSet.empty)
      def clause(c: Clause, isDefault: Boolean): Clause = c match {
        case Clause(fields, body) =>
          val rest = eraseOthers(freeInClauses, c, transform(body))
          Clause(fields, if (isDefault) erase(List(scrutinee), rest) else Consume(scrutinee, fields, rest))
      }
      consume(List(scrutinee), freeInClauses, Switch(scrutinee,
        clauses.map { case (tag, c) => (tag, clause(c, isDefault = false)) },
        default.map(clause(_, isDefault = true))))

    case New(name, operations, rest) =>
      consume(freeVariables(operations).toList, freeVariables(rest),
        New(name, operations.map(owningClause), eraseUnused(List(name), transform(rest))))

    case Invoke(receiver, tag, arguments) =>
      consume(receiver :: arguments, Set.empty, Invoke(receiver, tag, arguments))

    case Var(name, init, returnTypes, rest) =>
      consume(List(init), freeVariables(rest), Var(name, init, returnTypes, transform(rest)))

    case LoadVar(name, reference, rest) =>
      LoadVar(name, reference, eraseUnused(List(name), transform(rest)))

    case StoreVar(reference, value, rest) =>
      consume(List(value), freeVariables(rest), StoreVar(reference, value, transform(rest)))

    case PushFrame(frame, rest) =>
      val environment = freeVariables(frame)
      moveInto(environment.toList, PushFrame(owningClause(frame), transform(rest)(using C.borrowing(environment))))

    case Return(values) =>
      consume(values, Set.empty, Return(values))

    case Reset(prompt, frame, abortive, rest) =>
      val environment = freeVariables(frame)
      moveInto(environment.toList, Reset(prompt, owningClause(frame), abortive, transform(rest)(using C.borrowing(environment))))

    case Resume(stack, rest) =>
      consume(List(stack), freeVariables(rest), Resume(stack, transform(rest)))

    case Shift(name, prompt, rest) =>
      val borrowedInRest = freeVariables(rest).toList.filter(C.isBorrowed)
      share(borrowedInRest, Shift(name, prompt, eraseUnused(List(name), transform(rest)(using C.owning))))

    case ForeignCall(name, builtin, arguments, rest) =>
      val owned = C.ownership.getOrElse(builtin, arguments.map(_ => true))
      val (handed, lent) = arguments.zip(owned).partition(_._2) match { case (g, l) => (g.map(_._1), l.map(_._1).distinct) }
      consume(handed, freeVariables(rest) ++ lent, ForeignCall(name, builtin, arguments, eraseUnused(name :: lent, transform(rest))))

    case ForeignJump(builtin, arguments) =>
      val owned = C.ownership.getOrElse(builtin, arguments.map(_ => true))
      val handed = arguments.zip(owned).collect { case (argument, true) => argument }
      // the extern holds the stack until it returns, so what is borrowed here stays alive; what is owned here
      // goes into a frame that erases it when the extern returns to it
      val lent = arguments.zip(owned).collect { case (argument, false) if isCounted(argument.tpe) && !C.isBorrowed(argument) => argument }.distinct
      if (lent.isEmpty) consume(handed, Set.empty, ForeignJump(builtin, arguments))
      else {
        val result = Variable(Transformer.freshName("returned"), C.asyncReturns(builtin))
        val frame = Clause(List(result), lent.foldRight(Return(List(result)): Statement)(Erase(_, _)))
        PushFrame(frame, consume(handed, Set.empty, ForeignJump(builtin, arguments))(using C.borrowing(lent)))
      }

    case Coerce(name, value, rest) if isCounted(value.tpe, name.tpe) =>
      consume(List(value), freeVariables(rest), Coerce(name, value, eraseUnused(List(name), transform(rest))))

    case Coerce(name, value, rest) =>
      Coerce(name, value, transform(rest))

    case LiteralInt(name, value, rest) => LiteralInt(name, value, transform(rest))
    case LiteralByte(name, value, rest) => LiteralByte(name, value, transform(rest))
    case LiteralBool(name, value, rest) => LiteralBool(name, value, transform(rest))
    case LiteralDouble(name, value, rest) => LiteralDouble(name, value, transform(rest))
    case LiteralUTF8String(name, utf8, rest) => LiteralUTF8String(name, utf8, eraseUnused(List(name), transform(rest)))

    case Hole(span) => Hole(span)

    case Share(_, _) | Erase(_, _) | Consume(_, _, _) =>
      sys.error("Reference counting is already explicit")
  }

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

  /** Moves the owned values into a frame, and shares the borrowed ones for it. */
  def moveInto(environment: Environment, statement: Statement)(using C: Context): Statement =
    share(environment.filter(C.isBorrowed), statement)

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

  /** In a clause of a switch, erases the owned values that other clauses use and it does not. */
  def eraseOthers(freeInClauses: ListSet[Variable], clause: Clause, statement: Statement)(using C: Context): Statement = {
    val used = freeVariables(clause)
    erase(freeInClauses.toList.filterNot(used.contains), statement)
  }
}
