package effekt
package machine
package analysis

import scala.collection.immutable.ListSet

// Free variables in order of first occurrence for stability (used by codegen to determine param/arg/env order).
// The variables that only `share`, `erase` and `consume` use come last, so that making reference counting
// explicit keeps the order.
def freeVariables(clauses: List[Clause]): ListSet[Variable] = free(clauses, false) ++ free(clauses, true)

def freeVariables(clause: Clause): ListSet[Variable] = free(clause, false) ++ free(clause, true)

def freeVariables(taggedClause: (Int, Clause)): ListSet[Variable] = freeVariables(taggedClause._2)

def freeVariables(statement: Statement): ListSet[Variable] = free(statement, false) ++ free(statement, true)

private def free(clauses: List[Clause], rc: Boolean): ListSet[Variable] =
  ListSet.from(clauses.flatMap(free(_, rc)))

private def free(clause: Clause, rc: Boolean): ListSet[Variable] =
  clause match {
    case Clause(parameters, body) => free(body, rc) -- parameters.toSet
  }


private def free(statement: Statement, rc: Boolean): ListSet[Variable] =
  statement match {
    case Jump(_, arguments) =>
      ListSet.from(arguments)
    case Construct(name, tag, values, rest) =>
      ListSet.from(values) ++ (free(rest, rc) -- Set(name))
    case Switch(value, clauses, default: Option[Clause]) =>
      ListSet(value) ++ clauses.flatMap { case (_, c) => free(c, rc) } ++ default.map(free(_, rc)).getOrElse(ListSet.empty)
    case New(name, clauses, rest) =>
      free(clauses, rc) ++ (free(rest, rc) -- Set(name))
    case Invoke(value, tag, values) =>
      ListSet(value) ++ ListSet.from(values)
    case Var(name, init, returnTypes, rest) =>
      ListSet(init) ++ (free(rest, rc) -- Set(name))
    case LoadVar(name, ref, rest) =>
      ListSet(ref) ++ (free(rest, rc) -- Set(name))
    case StoreVar(ref, value, rest) =>
      ListSet(ref, value) ++ free(rest, rc)
    case PushFrame(frame, rest) =>
      free(frame, rc) ++ free(rest, rc)
    case Return(values) =>
      ListSet.from(values)
    case Reset(prompt, frame, rest) =>
      free(frame, rc) ++ (free(rest, rc) -- Set(prompt))
    case Resume(value, rest) =>
      ListSet(value) ++ free(rest, rc)
    case Shift(name, prompt, rest) =>
      ListSet(prompt) ++ (free(rest, rc) -- Set(name))
    case LiteralInt(name, value, rest) =>
      free(rest, rc) - name
    case LiteralByte(name, value, rest) =>
      free(rest, rc) - name
    case LiteralDouble(name, value, rest) =>
      free(rest, rc) - name
    case LiteralBool(name, value, rest) =>
      free(rest, rc) - name
    case LiteralUnit(name, rest) =>
      free(rest, rc) - name
    case LiteralUTF8String(name, utf8, rest) =>
      free(rest, rc) - name
    case ForeignCall(name, builtin, arguments, rest) =>
      ListSet.from(arguments) ++ (free(rest, rc) - name)
    case ForeignJump(builtin, arguments) =>
      ListSet.from(arguments)
    case Coerce(name, value, rest) =>
      ListSet(value) ++ (free(rest, rc) - name)
    case Hole(_) => ListSet.empty
    case Share(value, rest) =>
      if rc then ListSet(value) ++ free(rest, rc) else free(rest, rc)
    case Erase(value, rest) =>
      if rc then ListSet(value) ++ free(rest, rc) else free(rest, rc)
    case Consume(value, fields, rest) =>
      if rc then ListSet(value) ++ ListSet.from(fields) ++ free(rest, rc) else free(rest, rc)
  }
