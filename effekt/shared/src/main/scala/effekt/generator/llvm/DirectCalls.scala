package effekt
package generator
package llvm

import effekt.machine

import scala.collection.mutable

/**
 * Decides which `Call`s run as native calls (see [[Transformer]]).
 *
 * A native call puts the caller's frame on the native stack and passes a return address that
 * returns natively. A machine `Call` guarantees that the callee's own code shifts only to prompts it
 * installs, so no captured stack holds that return address. Two conditions remain, on the code the
 * callee reaches by jumps, calls and the bodies of its frames:
 *
 *  - it runs only code it reaches: it calls no closure (`Invoke`) and resumes only stacks it captured
 *    itself (by `Shift` in the same definition);
 *  - it does not reach the caller: then a native call never runs again before it returns, and native
 *    calls nest at most as deep as there are strongly connected components of definitions.
 *
 * The operations of `New` run only when invoked, so they are reached by nothing.
 */
class DirectCalls(component: Map[String, Int], runsUnknownCode: Set[String]) {
  def native(caller: String, callee: String): Boolean =
    !runsUnknownCode(callee) && component.get(caller) != component.get(callee)
}

object DirectCalls {

  def apply(definitions: List[machine.Definition]): DirectCalls = {
    val references = definitions.map { d => d.label.name -> referenced(d.body) }.toMap
    val labels = references.keySet
    val edges = references.map { (name, refs) => name -> refs.filter(labels.contains) }

    // least fixed point
    var unknown = definitions.collect { case d if callsUnknownCode(d.body) => d.label.name }.toSet
    var changed = true
    while (changed) {
      val next = unknown ++ labels.filter { name => edges(name).exists(unknown.contains) }
      changed = next != unknown
      unknown = next
    }

    new DirectCalls(components(edges), unknown)
  }

  /** Whether the statement calls a closure or resumes a stack it did not capture itself. */
  def callsUnknownCode(statement: machine.Statement): Boolean = {
    def go(s: machine.Statement, captured: Set[String]): Boolean = s match {
      case _: machine.Invoke => true
      case machine.Resume(stack, rest) => !captured(stack.name) || go(rest, captured)
      case machine.Shift(name, _, rest) => go(rest, captured + name.name)
      case other => children(other).exists { go(_, captured) }
    }
    go(statement, Set())
  }

  /** The labels the statement jumps to or calls. */
  def referenced(statement: machine.Statement): Set[String] = {
    val found = mutable.Set[String]()
    def go(s: machine.Statement): Unit = {
      s match {
        case machine.Jump(label, _) => found += label.name
        case machine.Call(_, label, _, _) => found += label.name
        case _ => ()
      }
      children(s).foreach(go)
    }
    go(statement)
    found.toSet
  }

  /** The statements that run after this one: its rest, its clauses, and the bodies of its frames. */
  def children(statement: machine.Statement): List[machine.Statement] = statement match {
    case machine.Construct(_, _, _, rest) => List(rest)
    case machine.Switch(_, clauses, default) => clauses.map(_._2.body) ++ default.map(_.body)
    case machine.New(_, _, rest) => List(rest)
    case machine.Var(_, _, _, rest) => List(rest)
    case machine.LoadVar(_, _, rest) => List(rest)
    case machine.StoreVar(_, _, rest) => List(rest)
    case machine.PushFrame(frame, rest) => List(frame.body, rest)
    case machine.Call(_, _, _, rest) => List(rest)
    case machine.Reset(_, frame, rest) => List(frame.body, rest)
    case machine.Resume(_, rest) => List(rest)
    case machine.Shift(_, _, rest) => List(rest)
    case machine.ForeignCall(_, _, _, rest) => List(rest)
    case machine.LiteralInt(_, _, rest) => List(rest)
    case machine.LiteralByte(_, _, rest) => List(rest)
    case machine.LiteralDouble(_, _, rest) => List(rest)
    case machine.LiteralUTF8String(_, _, rest) => List(rest)
    case machine.Coerce(_, _, rest) => List(rest)
    case _: machine.Jump | _: machine.Return | _: machine.Invoke | _: machine.ForeignJump | _: machine.Hole => Nil
  }

  /** The strongly connected component of each label, numbered (Tarjan's algorithm). */
  def components(edges: Map[String, Set[String]]): Map[String, Int] = {
    var counter = 0
    val index = mutable.Map[String, Int]()
    val lowlink = mutable.Map[String, Int]()
    val onStack = mutable.Set[String]()
    val stack = mutable.Stack[String]()
    val result = mutable.Map[String, Int]()
    var components = 0

    def visit(node: String): Unit = {
      index(node) = counter; lowlink(node) = counter; counter += 1
      stack.push(node); onStack += node
      edges(node).foreach { next =>
        if (!index.contains(next)) { visit(next); lowlink(node) = lowlink(node) min lowlink(next) }
        else if (onStack(next)) lowlink(node) = lowlink(node) min index(next)
      }
      if (lowlink(node) == index(node)) {
        var member = ""
        while ({ member = stack.pop(); onStack -= member; result(member) = components; member != node }) ()
        components += 1
      }
    }
    edges.keys.foreach { node => if (!index.contains(node)) visit(node) }
    result.toMap
  }
}
