package effekt
package core
package optimizer

import scala.collection.mutable

/**
 * Removes control operators by evaluating statements on a partially known stack.
 *
 * The top of the stack is known: the frames and delimiters that the program has pushed, but that we have not emitted.
 * Below it is the stack that exists at runtime. Control within the known part disappears:
 *
 *   [[ val x = s; b ]] K                        =  [[ s ]] ((x => b) :: K)
 *   [[ return v ]] ((x => b) :: K)              =  [[ b[x := v] ]] K
 *   [[ reset { p => s } ]] K                    =  [[ s ]] (p :: K)
 *   [[ return v ]] (p :: K)                     =  [[ return v ]] K
 *   [[ shift(p) { k => s } ]] (V :: p :: K)     =  [[ s ]] K                where k = V :: p
 *   [[ resume(k) { s } ]] K                     =  [[ s ]] (k :: K)
 *
 * A shift to a delimiter that only exists at runtime is recorded in the stack: a branch that resumes in tail position does
 * not need it, and one that does not use the continuation aborts.
 *
 * A call to something unknown emits the known frames as `val`s.
 *
 * A `reset` or `shift` either disappears, or stays where the program has it: as soon as the result mentions its prompt or
 * continuation, we keep it and start again. So both are bound around everything that uses them.
 *
 * A local function knows what the stacks of all its calls have in common with the stack of its definition. If they are
 * the same, its calls are jumps. Otherwise it knows the common part and returns to whatever is below it. What the calls
 * have in common only turns out during evaluation, so we repeat it until nothing changes.
 */
object ControlNormalizer {

  def transform(m: ModuleDecl): ModuleDecl = {
    val blocked = this.blocked(m)
    m.copy(definitions = m.definitions.map {
      case d if !usesControl(d) => d
      case d => new Normalizer(blocked).toplevel(d)
    })
  }

  /**
   * The prompts whose shifts are emitted before other code runs, since that code could resume a continuation that contains
   * the prompt, and the machine does not allow a prompt twice on the stack (#1510):
   *   - some shift to it lets its continuation escape, also through a block that closes over it, or
   *   - it occurs other than as the prompt of a shift, or as the argument of a known function.
   *
   * It is also blocked if one of these is:
   *   - the parameter of a known function that it is passed to, and the other way around,
   *   - the prompt of a `reset` that its continuation is used in. Code that captures up to that `reset` then also captures the use,
   *   - a prompt that its shifts may capture although it does not know about them, since the continuation is resumed with a
   *     computation that shifts: `shift(q) { k => reset { p => resume(k) { shift(p) { ... } } } }`. If the continuation is resumed
   *     in an unknown function that takes blocks, then that can be a shift to any prompt.
   *
   * Continuations that do not escape are checked where we emit code, see [[Normalizer.resumes]].
   */
  private def blocked(m: ModuleDecl): Set[Id] = {
    val functions = mutable.Map.empty[Id, BlockLit]
    m.definitions.foreach { case Toplevel.Def(id, b: BlockLit) => functions(id) = b; case _ => () }
    def go(s: Any): Unit = Tree.visit(s) { case Stmt.Def(id, b: BlockLit, rest) => functions(id) = b; go(b.body); go(rest) }
    go(m)

    // if the first is blocked, then also the second
    val implied = mutable.ListBuffer.empty[(Id, Id)]
    val any = Id("any")
    def prompts(bparams: List[BlockParam]): Set[Id] = bparams.collect { case BlockParam(id, BlockType.Prompt(_), _) => id }.toSet

    // what continuations from outside are resumed with, also in the known functions that are used
    def resumed(block: BlockLit): List[Stmt] = {
      val seen = mutable.Set.empty[Id]
      val result = mutable.ListBuffer.empty[Stmt]
      def go(block: BlockLit): Unit = {
        def visit(tree: Any): Unit = Tree.visit(tree) {
          case Stmt.Resume(BlockVar(k, _, _), body) => if block.free.contains(k) then result += body; visit(body)
          case BlockVar(id, _, _) => if seen.add(id) then functions.get(id).foreach(go)
        }
        visit(block.body)
      }
      go(block)
      result.toList
    }
    def mayShift(stmt: Stmt): Boolean = stmt match {
      case Stmt.Return(_) => false
      case _ => true
    }

    // the context has the prompts of the shifts around
    object blocking extends Tree.Query[Set[Id], Set[Id]] {
      def empty = Set.empty
      def combine = _ ++ _
      def unknown(block: BlockLit)(using shifts: Set[Id]): Set[Id] = {
        if block.bparams.nonEmpty && resumed(block).exists(mayShift) then implied ++= shifts.map(_ -> any)
        prompts(block.bparams)
      }
      override def toplevel(using Set[Id]) = { case Toplevel.Def(_, b: BlockLit) => query(b.body) }
      override def stmt(using shifts: Set[Id]) = {
        case shift @ Stmt.Shift(Block.BlockVar(prompt, _, _), BlockParam(k, BlockType.Resume(result, _), _), body) =>
          (if StaticResumptions.Shift(shift, k, result).resumesOnly && !StaticResumptions.escapes(k, body) then Set.empty else Set(prompt)) ++ query(body)(using shifts + prompt)
        case Stmt.Reset(block @ BlockLit(_, _, _, List(p), body)) =>
          val computations = resumed(block)
          if computations.nonEmpty then implied ++= shifts.map(p.id -> _)
          if computations.exists(mayShift) then implied ++= shifts.map(_ -> p.id)
          implied += (any -> p.id)
          query(body)
        case Stmt.Def(_, BlockLit(_, _, _, _, body), rest) => query(body) ++ query(rest)
        case Stmt.App(Block.BlockVar(f, _, _), _, vargs, bargs) if functions.contains(f) =>
          all(vargs, query) ++ all(functions(f).bparams zip bargs, {
            case (p, Block.BlockVar(id, BlockType.Prompt(_), _)) => implied ++= List(p.id -> id, id -> p.id); Set.empty[Id]
            case (_, b) => query(b)
          })
      }
      override def block(using Set[Id]) = {
        case Block.BlockVar(id, BlockType.Prompt(_), _) => Set(id)
        case Block.BlockVar(id, _, _) => functions.get(id).map(unknown).getOrElse(Set.empty)
        case block: BlockLit => unknown(block) ++ query(block.body)
        case Block.New(Implementation(_, operations)) => all(operations, { case Operation(_, tparams, cparams, vparams, bparams, body) => query(BlockLit(tparams, cparams, vparams, bparams, body): Block) })
      }
    }
    var result = blocking.query(m)(using Set.empty)
    var size = -1
    while result.size != size do {
      size = result.size
      result ++= implied.collect { case (a, b) if result(a) => b }
    }
    result
  }

  private def usesControl(d: Toplevel): Boolean = {
    var found = false
    Tree.visit(d) {
      case _: Stmt.Reset | _: Stmt.Shift | _: Stmt.Resume => found = true
    }
    found
  }

  // What names stand for
  // --------------------

  private case class Env(values: Map[Id, Expr], blocks: Map[Id, Entry]) {
    def bindValue(id: Id, value: Expr): Env = copy(values = values.updated(id, value))
    def bindBlock(id: Id, entry: Entry): Env = copy(blocks = blocks.updated(id, entry))
  }

  private enum Entry {
    /** A block of the resulting program. */
    case Variable(id: Id, capt: Option[Captures])
    case Function(definition: Definition)
    /** The prompt [[source]] of the source program, called [[name]] in the resulting program. */
    case Prompt(source: Id, name: BlockVar)
    /** The captured part of the stack is known. */
    case Known(captured: List[Pushed])
    /** The continuation of a shift to a delimiter that only exists at runtime. */
    case Runtime(shift: Captured, name: Id)
  }

  // Stacks
  // ------

  /** @param tpe the types of the values returned to it */
  private sealed trait Stack { def tpe: List[ValueType] }

  /** Pushed by the program, but not emitted. */
  private sealed trait Pushed extends Stack {
    def uid: Int
    def rest: Stack
    def on(stack: Stack): Pushed
  }
  private case class Frame(uid: Int, source: AnyRef, ids: List[Id], tpe: List[ValueType], body: Stmt, env: Env, rest: Stack) extends Pushed {
    def on(stack: Stack): Pushed = copy(rest = stack)
  }
  private case class Delimiter(uid: Int, prompt: Id, tpe: List[ValueType], rest: Stack) extends Pushed {
    def on(stack: Stack): Pushed = copy(rest = stack)
  }

  private sealed trait Base extends Stack
  /**
   * The stack that exists at runtime.
   *
   * @param next the prompt of the topmost delimiter, if there is nothing above it. What is below that delimiter can change
   *             whenever unknown code runs: it can capture up to the delimiter, and resume on another stack.
   */
  private case class Physical(next: Option[Id], tpe: List[ValueType]) extends Base
  /**
   * The stack below [[prompt]], after a shift that is not emitted: at runtime, the stack is still [[inner]].
   *
   * @param captured the known part of the continuation, on top of what the shift captures at runtime
   * @param inPlace whether code may run without emitting the shift, see [[blocked]]
   */
  private case class Captured(uid: Int, prompt: Entry.Prompt, captured: List[Pushed], inner: Base, tpe: List[ValueType], inPlace: Boolean) extends Base

  private def push(entries: List[Pushed], stack: Stack): Stack = entries.foldRight(stack) { (entry, rest) => entry.on(rest) }

  private def split(stack: Stack)(p: Pushed => Boolean): (List[Pushed], Stack) = stack match {
    case entry: Pushed if !p(entry) =>
      val (above, rest) = split(entry.rest)(p)
      (entry :: above, rest)
    case other => (Nil, other)
  }
  private def splitAt(stack: Stack, prompt: Id): (List[Pushed], Stack) = split(stack) {
    case d: Delimiter => d.prompt == prompt
    case _ => false
  }
  /** What there is at runtime. */
  private def runtime(stack: Stack): Physical = stack match {
    case entry: Pushed => runtime(entry.rest)
    case shift: Captured => runtime(shift.inner)
    case physical: Physical => physical
  }
  private def drop(stack: Stack, n: Int): Stack = stack match {
    case entry: Pushed if n > 0 => drop(entry.rest, n - 1)
    case other => other
  }
  private def take(stack: Stack, n: Int): List[Pushed] = stack match {
    case entry: Pushed if n > 0 => entry :: take(entry.rest, n - 1)
    case other => Nil
  }
  private def nextPrompt(stack: Stack): Option[Id] = stack match {
    case delimiter: Delimiter => Some(delimiter.prompt)
    case Physical(next, _) => next
    case _ => None
  }

  /** How many entries at the top of the two stacks are the same; [[Exact]] if all of the stack is. */
  private val Exact = Int.MaxValue
  private def common(stack: Stack, other: Stack): Int = (stack, other) match {
    case (s: Pushed, o: Pushed) if s.uid == o.uid =>
      val n = common(s.rest, o.rest)
      if n == Exact then Exact else n + 1
    case (s: Physical, o: Physical) if s eq o => Exact
    case (s: Captured, o: Captured) if s.uid == o.uid => Exact
    case _ => 0
  }

  /**
   * What a local function knows about the stacks of its calls.
   *
   * @param entries how many entries at the top are the same as where the function is defined; [[Exact]] if all of the stack is
   * @param next the prompt of the delimiter below the known part, if there is one
   */
  private case class Shape(entries: Int, next: Option[Id]) {
    /** @param stack where the function is defined */
    def meet(other: Shape, stack: Stack): Shape = {
      val same = entries min other.entries
      def below(shape: Shape): Option[Id] = if same < shape.entries then nextPrompt(drop(stack, same)) else shape.next
      Shape(same, if same == Exact then None else below(this).filter(below(other).contains))
    }
  }

  /**
   * A local function.
   *
   * @param key identifies it across repetitions
   * @param stack where it is defined
   */
  private class Definition(val key: AnyRef, val name: Id, val function: BlockLit, val stack: Stack)

  private case class Unsupported(msg: String) extends Exception(msg)

  private class Normalizer(blocked: Set[Id]) {

    // the prompts and continuations that the result mentions, so it has to bind them
    private val bound = mutable.Set.empty[Id]
    // the other things we have learned, given what is bound
    private val known = java.util.IdentityHashMap[AnyRef, Shape]()
    // the functions that may resume a continuation, by themselves or through a function they call
    private val resuming = java.util.Collections.newSetFromMap(java.util.IdentityHashMap[AnyRef, java.lang.Boolean]())
    private var changed = false
    private var stale = false

    private val keys = mutable.Map.empty[Id, AnyRef]
    private var uids = 0
    private def fresh(): Int = { uids += 1; uids }

    private def shapeOf(d: Definition): Shape = known.getOrDefault(d.key, Shape(Exact, None))
    private def lower(d: Definition, shape: Shape): Unit = known.get(d.key) match {
      case null => known.put(d.key, shape)
      case before =>
        val after = before.meet(shape, d.stack)
        if after != before then { known.put(d.key, after); changed = true }
    }
    /** Binding a prompt or continuation changes the stacks, so that we have to learn about them again. */
    private def mention(id: Id): Unit = if bound.add(id) then { changed = true; stale = true }

    def toplevel(d: Toplevel): Toplevel = {
      val empty = Env(Map.empty, Map.empty)
      def once(): Toplevel = d match {
        case Toplevel.Def(id, block) => Toplevel.Def(id, this.block(block, empty))
        case Toplevel.Val(id, binding) => Toplevel.Val(id, eval(binding, empty, Physical(None, binding.tpe)))
      }
      try {
        var result = once()
        while changed do {
          if stale then { known.clear(); resuming.clear() }
          changed = false
          stale = false
          result = once()
        }
        annotateCaptures(renameCaptures(result))
      } catch {
        case Unsupported(_) => d
      }
    }

    // Emitting the known part of the stack
    // ------------------------------------

    /** Emits [[stmt]], followed by the rest of the stack. */
    private def emit(stmt: Stmt, stack: Stack): Stmt = stack match {
      case Physical(_, _) => stmt
      case shift: Captured => emitShift(shift, stmt)
      case delimiter: Delimiter => emit(stmt, delimiter.rest)
      case Frame(_, _, ids, tpe, body, env, rest) =>
        val renamed = ids.map(id => Id(id))
        val extended = (ids zip (renamed zip tpe)).foldLeft(env) { case (env, (id, (x, t))) => env.bindValue(id, ValueVar(x, t)) }
        def bind(rest: Stack): Stmt = Stmt.Val(renamed, stmt, eval(body, extended, rest))
        split(rest) { _ => false } match {
          case (above, shift: Captured) if !canWait(shift, stmt) => emitShift(shift, bind(push(above, Physical(None, shift.tpe))))
          case _ => bind(rest)
        }
    }

    /**
     * Whether [[stmt]] may run while a shift is not emitted. It could resume a continuation that contains the prompt, and the
     * machine does not allow a prompt twice on the stack (#1510).
     */
    private def canWait(base: Base, stmt: Stmt): Boolean = base match {
      case Physical(_, _) => !stmt.free.blocks.keySet.exists { id =>
        stmt.free.blocks(id)._1.isInstanceOf[BlockType.Resume] || keys.get(id).exists(resuming.contains)
      }
      case shift: Captured => shift.inPlace && canWait(shift.inner, stmt)
    }

    /**
     * Emits a shift that does not use its continuation.
     *
     *   shift(p) { _ => shift(q) { _ => s } }  =  shift(q) { _ => s }
     *   reset { p => shift(p) { _ => s } }     =  reset { p => s }        if `s` only returns, so that no tail call runs below `p`
     */
    private def emitShift(shift: Captured, body: Stmt): Stmt = {
      val Physical(next, tpe) = runtime(shift)
      if next.contains(shift.prompt.source) && onlyReturns(body) && canWait(shift, body) then body
      else {
        val k = Id("k")
        Stmt.Shift(prompt(shift.prompt), BlockParam(k, BlockType.Resume(tpe, shift.tpe), Set(k)), body)
      }
    }

    private def onlyReturns(stmt: Stmt): Boolean = stmt match {
      case Stmt.Return(_) => true
      case Stmt.Hole(_, _) => true
      case _: (Stmt.Var | Stmt.Region) => false
      case Stmt.Def(_, _, rest) => onlyReturns(rest)
      case other => StaticResumptions.tailPositions(other).exists(_.forall(onlyReturns))
    }

    // Operands
    // --------

    private def expr(e: Expr, env: Env): Expr = e match {
      case Expr.ValueVar(id, tpe) => env.values.getOrElse(id, e)
      case Expr.Literal(_, _) => e
      case Expr.PureApp(b, targs, vargs) => Expr.PureApp(variable(b, env), targs, vargs.map(expr(_, env)))
      case Expr.Make(data, tag, targs, vargs) => Expr.Make(data, tag, targs, vargs.map(expr(_, env)))
      case Expr.Box(b, capt) => Expr.Box(block(b, env), capt)
    }

    private def variable(b: BlockVar, env: Env): BlockVar = env.blocks.get(b.id) match {
      case Some(Entry.Variable(id, capt)) => BlockVar(id, b.annotatedTpe, capt.getOrElse(b.annotatedCapt))
      case None => b
      case Some(_) => throw Unsupported(s"${util.show(b.id)} is not a variable")
    }
    private def renamed(id: Id, env: Env): Id = env.blocks.get(id) match {
      case Some(Entry.Variable(x, _)) => x
      case _ => id
    }
    private def prompt(p: Entry.Prompt): BlockVar = { mention(p.source); p.name }

    private def block(b: Block, env: Env): Block = b match {
      case v: BlockVar => env.blocks.get(v.id) match {
        case Some(Entry.Function(d)) => closure(d)
        case Some(p: Entry.Prompt) => prompt(p)
        case _ => variable(v, env)
      }
      case b: BlockLit => literal(b, env)
      case Block.Unbox(pure) => Block.Unbox(expr(pure, env))
      case Block.New(Implementation(interface, operations)) =>
        Block.New(Implementation(interface, operations.map {
          case Operation(name, tparams, cparams, vparams, bparams, body) =>
            val BlockLit(_, _, vps, bps, stmt) = literal(BlockLit(tparams, cparams, vparams, bparams, body), env)
            Operation(name, tparams, cparams, vps, bps, stmt)
      }))
    }

    /** A block that may run on any stack. */
    private def literal(b: BlockLit, env: Env): BlockLit = {
      bound ++= b.bparams.map(_.id)
      withParameters(b, env) { env => eval(b.body, env, Physical(None, b.body.tpe)) }
    }

    /** A local function used as a value: it may run on any stack. */
    private def closure(d: Definition): Block = {
      lower(d, Shape(0, None))
      d.function.bparams.foreach { p => mention(p.id) }
      reference(d)
    }

    /** A function only takes those prompts that it mentions. */
    private def isTaken(p: BlockParam): Boolean = p.tpe match {
      case BlockType.Prompt(_) => bound.contains(p.id)
      case _ => true
    }
    private def withParameters(b: BlockLit, env: Env)(body: Env => Stmt): BlockLit = {
      val vps = b.vparams.map { p => ValueParam(Id(p.id), p.tpe) }
      val bps = b.bparams.map { p => BlockParam(Id(p.id), p.tpe, p.capt) }
      val withValues = (b.vparams zip vps).foldLeft(env) { case (env, (p, x)) => env.bindValue(p.id, ValueVar(x.id, x.tpe)) }
      val withBlocks = (b.bparams zip bps).foldLeft(withValues) {
        case (env, (BlockParam(id, tpe: BlockType.Prompt, capt), x)) => env.bindBlock(id, Entry.Prompt(id, BlockVar(x.id, tpe, capt)))
        case (env, (p, x)) => env.bindBlock(p.id, Entry.Variable(x.id, None))
      }
      val stmt = body(withBlocks)
      val taken = b.bparams.map(isTaken)
      BlockLit(b.tparams, (b.cparams zip taken).collect { case (c, true) => c }, vps, (bps zip taken).collect { case (p, true) => p }, stmt)
    }

    private def reference(d: Definition): BlockVar = {
      val BlockLit(tparams, cparams, vparams, bparams, _) = d.function
      val (captures, types) = (cparams zip bparams).collect { case (c, p) if isTaken(p) => (c, p.tpe) }.unzip
      BlockVar(d.name, BlockType.Function(tparams, captures, vparams.map(_.tpe), types, runtime(stackIn(d)).tpe), Set(d.name))
    }

    // Local functions
    // ---------------

    /** The stack that the function is evaluated on. Below the common part, it can be any stack that expects the result. */
    private def stackIn(d: Definition): Stack = shapeOf(d) match {
      case Shape(Exact, _) => d.stack
      case Shape(n, next) => push(take(d.stack, n), Physical(next, if n == 0 then d.function.body.tpe else drop(d.stack, n).tpe))
    }

    /** Defines a function, after we know what its calls in [[rest]] have in common. */
    private def define(key: AnyRef, self: Option[Id], name: Id, function: BlockLit, env: Env, stack: Stack)(rest: Definition => Stmt): Stmt = {
      val d = Definition(key, Id(name), function, stack)
      keys(d.name) = key
      val stmt = rest(d)
      if !stmt.free.contains(d.name) then stmt
      else {
        val recursive = self.foldLeft(env) { (env, id) => env.bindBlock(id, Entry.Function(d)) }
        val block = withParameters(function, recursive) { env => eval(function.body, env, stackIn(d)) }
        if !canWait(Physical(None, Nil), block.body) && resuming.add(key) then changed = true
        Stmt.Def(d.name, block, stmt)
      }
    }

    /** Names the frames of the known part of the stack, so that we can use it more than once. */
    private def share(stack: Stack)(code: Stack => Stmt): Stmt = stack match {
      case base: Base => code(base)
      case delimiter: Delimiter => share(delimiter.rest) { rest => code(delimiter.on(rest)) }
      case frame: Frame if isJump(frame) => share(frame.rest) { rest => code(frame.on(rest)) }
      case Frame(uid, source, ids, tpe, body, env, rest) => share(rest) { rest =>
        define(source, None, Id("j"), BlockLit(Nil, Nil, (ids zip tpe).map(ValueParam.apply), Nil, body), env, rest) { d =>
          val jump = Id("jump")
          val callee = BlockVar(jump, BlockType.Function(Nil, Nil, tpe, Nil, Nil), Set.empty)
          code(Frame(uid, source, ids, tpe, Stmt.App(callee, Nil, (ids zip tpe).map(ValueVar.apply), Nil), Env(Map.empty, Map(jump -> Entry.Function(d))), rest))
        }
      }
    }
    private def isJump(frame: Frame): Boolean = frame.body match {
      case Stmt.Return(exprs) => exprs.forall(isAtom)
      case Stmt.App(BlockVar(f, _, _), _, vargs, Nil) => vargs.forall(isAtom)
      case _ => false
    }
    private def isAtom(e: Expr): Boolean = e match {
      case _: (Expr.ValueVar | Expr.Literal) => true
      case _ => false
    }

    private def call(d: Definition, targs: List[ValueType], vargs: List[Expr], bargs: List[Block], env: Env, stack: Stack): Stmt = {
      lower(d, common(stack, d.stack) match {
        case Exact => Shape(Exact, None)
        case n => Shape(n, nextPrompt(drop(stack, n)))
      })
      val blocks = (d.function.bparams zip bargs).collect { case (p, b) if isTaken(p) => block(b, env) }
      val jump = Stmt.App(reference(d), targs, vargs.map(expr(_, env)), blocks)
      shapeOf(d).entries match {
        case Exact => jump
        case n => emit(jump, drop(stack, n))
      }
    }

    // Statements
    // ----------

    private def eval(stmt: Stmt, env: Env, stack: Stack): Stmt = stmt match {
      case Stmt.Def(id, alias: BlockVar, rest) =>
        env.blocks.getOrElse(alias.id, Entry.Variable(alias.id, Some(alias.annotatedCapt))) match {
          case Entry.Variable(x, None) => eval(rest, env.bindBlock(id, Entry.Variable(x, Some(alias.annotatedCapt))), stack)
          case entry => eval(rest, env.bindBlock(id, entry), stack)
        }

      case Stmt.Def(id, function: BlockLit, rest) =>
        share(stack) { stack =>
          define(stmt, Some(id), id, function, env, stack) { d => eval(rest, env.bindBlock(id, Entry.Function(d)), stack) }
        }

      case Stmt.Def(id, block, rest) =>
        val x = Id(id)
        Stmt.Def(x, this.block(block, env), eval(rest, env.bindBlock(id, Entry.Variable(x, Some(Set(x)))), stack))

      case Stmt.Let(id, binding, rest) =>
        bind(List(id), List(expr(binding, env)), env) { env => eval(rest, env, stack) }

      case Stmt.ImpureApp(id, callee, targs, vargs, bargs, rest) =>
        val x = Id(id)
        Stmt.ImpureApp(x, variable(callee, env), targs, vargs.map(expr(_, env)), bargs.map(block(_, env)),
          eval(rest, env.bindValue(id, ValueVar(x, Type.bindingType(stmt.asInstanceOf[Stmt.ImpureApp]))), stack))

      case Stmt.Return(exprs) => returning(exprs.map(expr(_, env)), stack)

      case Stmt.Val(ids, binding, body) =>
        eval(binding, env, Frame(fresh(), stmt, ids, binding.tpe, body, env, stack))

      case Stmt.App(callee, targs, vargs, bargs) =>
        def unknown = emit(Stmt.App(block(callee, env), targs, vargs.map(expr(_, env)), bargs.map(block(_, env))), stack)
        callee match {
          case BlockVar(f, _, _) => env.blocks.get(f) match {
            case Some(Entry.Function(d)) => call(d, targs, vargs, bargs, env, stack)
            case _ => unknown
          }
          case _ => unknown
        }

      case Stmt.Invoke(callee, method, methodTpe, targs, vargs, bargs) =>
        emit(Stmt.Invoke(block(callee, env), method, methodTpe, targs, vargs.map(expr(_, env)), bargs.map(block(_, env))), stack)

      case Stmt.If(cond, thn, els) =>
        share(stack) { stack => Stmt.If(expr(cond, env), eval(thn, env, stack), eval(els, env, stack)) }

      case Stmt.Match(scrutinee, _, clauses, default) =>
        share(stack) { stack =>
          Stmt.Match(expr(scrutinee, env), runtime(stack).tpe, clauses.map { case (tag, clause) =>
            tag -> withParameters(clause, env) { env => eval(clause.body, env, stack) }
          }, default.map(eval(_, env, stack)))
        }

      case Stmt.Region(BlockLit(tparams, cparams, vparams, List(BlockParam(region, tpe, capt)), body)) =>
        val r = Id(region)
        emit(Stmt.Region(BlockLit(tparams, cparams, vparams, List(BlockParam(r, tpe, capt)),
          eval(body, env.bindBlock(region, Entry.Variable(r, None)), Physical(None, stack.tpe)))), stack)
      case Stmt.Region(_) => throw Unsupported("a region without a parameter")

      case Stmt.Var(ref, init, capture, body) =>
        val r = Id(ref)
        emit(Stmt.Var(r, expr(init, env), capture, eval(body, env.bindBlock(ref, Entry.Variable(r, None)), Physical(None, stack.tpe))), stack)

      case Stmt.Alloc(id, init, region, rest) =>
        val x = Id(id)
        Stmt.Alloc(x, expr(init, env), renamed(region, env), eval(rest, env.bindBlock(id, Entry.Variable(x, None)), stack))

      case Stmt.Get(id, tpe, ref, capt, rest) =>
        val x = Id(id)
        Stmt.Get(x, tpe, renamed(ref, env), capt, eval(rest, env.bindValue(id, ValueVar(x, tpe)), stack))

      case Stmt.Put(ref, capt, value, rest) =>
        Stmt.Put(renamed(ref, env), capt, expr(value, env), eval(rest, env, stack))

      case Stmt.Reset(BlockLit(_, cparams, _, List(BlockParam(prompt, tpe @ BlockType.Prompt(answer), capt)), body)) =>
        val p = Id(prompt)
        val inner = env.bindBlock(prompt, Entry.Prompt(prompt, BlockVar(p, tpe, capt)))
        if bound.contains(prompt) then
          emit(Stmt.Reset(BlockLit(Nil, cparams, Nil, List(BlockParam(p, tpe, capt)), eval(body, inner, Physical(Some(prompt), answer)))), stack)
        else eval(body, inner, Delimiter(fresh(), prompt, answer, stack))
      case Stmt.Reset(_) => throw Unsupported("a reset without a prompt")

      case Stmt.Shift(prompt, k, body) => env.blocks.get(prompt.id) match {
        case Some(p: Entry.Prompt) => shift(p, k, body, env, stack)
        case _ => throw Unsupported("a shift to something other than a prompt")
      }

      case Stmt.Resume(k @ BlockVar(id, tpe, _), body) => env.blocks.get(id) match {
        case Some(Entry.Known(captured)) => eval(body, env, restore(captured, stack))
        case Some(Entry.Runtime(shift, name)) => stack match {
          case base: Captured if base.uid == shift.uid && !body.free.contains(id) => eval(body, env, restore(shift.captured, shift.inner))
          case _ =>
            mention(id)
            emit(Stmt.Resume(BlockVar(name, BlockType.Resume(shift.inner.tpe, shift.tpe), Set(name)),
              eval(body, env, restore(shift.captured, Physical(nextPrompt(shift.inner), shift.inner.tpe)))), stack)
        }
        case _ => tpe match {
          case BlockType.Resume(result, _) => emit(Stmt.Resume(variable(k, env), eval(body, env, Physical(None, result))), stack)
          case _ => throw Unsupported("resume without a continuation")
        }
      }

      case Stmt.Hole(_, span) => Stmt.Hole(runtime(stack).tpe, span)
    }

    private def restore(captured: List[Pushed], stack: Stack): Stack = {
      captured.foreach {
        case d: Delimiter if splitAt(stack, d.prompt)._2.isInstanceOf[Delimiter] => throw Unsupported(s"${util.show(d.prompt)} is delimited twice")
        case _ => ()
      }
      push(captured, stack)
    }

    private def bind(ids: List[Id], values: List[Expr], env: Env)(code: Env => Stmt): Stmt = (ids, values) match {
      case (id :: ids, value :: values) if isAtom(value) => bind(ids, values, env.bindValue(id, value))(code)
      case (id :: ids, value :: values) =>
        val x = Id(id)
        Stmt.Let(x, value, bind(ids, values, env.bindValue(id, ValueVar(x, value.tpe)))(code))
      case _ => code(env)
    }

    private def returning(values: List[Expr], stack: Stack): Stmt = stack match {
      case Frame(_, _, ids, _, body, env, rest) => bind(ids, values, env) { env => eval(body, env, rest) }
      case delimiter: Delimiter => returning(values, delimiter.rest)
      case base: Base => emit(Stmt.Return(values), base)
    }

    private def shift(prompt: Entry.Prompt, k: BlockParam, body: Stmt, env: Env, stack: Stack): Stmt = {
      val BlockType.Resume(_, answer) = k.tpe: @unchecked
      val (resumes, others) = occurrences(k.id, body)
      val x = Id(k.id)
      def emitted(stack: Stack, entry: Entry): Stmt =
        val stmt = Stmt.Shift(this.prompt(prompt), BlockParam(x, BlockType.Resume(stack.tpe, answer), Set(x)), eval(body, env.bindBlock(k.id, entry), Physical(None, answer)))
        emit(stmt, stack)

      // the continuation is used as a value, so everything it captures has to exist
      if others > 0 then emitted(stack, Entry.Variable(x, Some(Set(x))))
      else (if resumes > 1 then share(stack) else (code: Stack => Stmt) => code(stack)) { stack =>
        splitAt(stack, prompt.source) match {
          case (above, delimiter: Delimiter) => eval(body, env.bindBlock(k.id, Entry.Known(above :+ delimiter)), delimiter.rest)
          case (captured, base: Base) =>
            val shift = Captured(fresh(), prompt, captured, base, answer, !blocked(prompt.source))
            if bound.contains(k.id) then emitted(base, Entry.Runtime(shift, x))
            else eval(body, env.bindBlock(k.id, Entry.Runtime(shift, x)), shift)
          case _ => throw Unsupported("unreachable")
        }
      }
    }

    /** How often [[k]] is resumed, and how often it occurs otherwise. */
    private def occurrences(k: Id, stmt: Stmt): (Int, Int) = {
      var resumes = 0
      var others = 0
      def visit(tree: Any): Unit = Tree.visit(tree) {
        case Stmt.Resume(BlockVar(id, _, _), body) if id == k => resumes += 1; visit(body)
        case BlockVar(id, _, _) if id == k => others += 1
      }
      visit(stmt)
      (resumes, others)
    }
  }

  // Captures
  // --------

  /** Block parameters and variables have fresh names. Renames their captures alike. */
  private def renameCaptures(d: Toplevel): Toplevel = {
    object rename extends Tree.Rewrite {
      private var names = Map.empty[Id, Id]
      private def within[T](renamed: Iterable[(Id, Id)])(f: => T): T = {
        val before = names
        names ++= renamed
        try f finally names = before
      }
      override def rewrite(id: Id): Id = names.getOrElse(id, id)
      override def rewrite(b: BlockLit): BlockLit = within(b.cparams zip b.bparams.map(_.id)) { super.rewrite(b) }
      override def rewrite(o: Operation): Operation = within(o.cparams zip o.bparams.map(_.id)) { super.rewrite(o) }
      override def rewrite(s: Stmt): Stmt = s match {
        case Stmt.Var(_, _, capture, _) => within(List(capture -> Id(capture))) { super.rewrite(s) }
        case other => super.rewrite(other)
      }
    }
    rename.rewrite(d)
  }

  /** Local definitions are annotated with their own name as capture. Replaces it by what they capture. */
  private def annotateCaptures(d: Toplevel): Toplevel = {
    // numbered in the order they are bound, so what is bound inside of a definition has a higher number
    val bound = mutable.Map.empty[Id, Int]
    // what a definition captures, where definitions outside of it still stand for what they capture
    val direct = mutable.Map.empty[Id, Captures]

    def bind(ids: Iterable[Id]): Unit = ids.foreach { id => bound.getOrElseUpdate(id, bound.size) }
    def resolve(capt: Captures)(isInside: Id => Boolean): Captures = {
      val seen = mutable.Set.empty[Id]
      var result = Set.empty[Id]
      def go(capt: Captures): Unit = capt.foreach { c =>
        if !isInside(c) then result += c
        else if seen.add(c) then direct.get(c).foreach(go)
      }
      go(capt)
      result
    }

    object collect extends Tree.Rewrite {
      override def rewrite(s: Stmt): Stmt = s match {
        case Stmt.Def(id, block, rest) =>
          bind(List(id))
          val first = bound.size
          rewrite(block)
          direct(id) = resolve(block.capt) { c => bound.get(c).exists(_ >= first) }
          rewrite(rest)
          s
        case Stmt.Shift(_, k, _) => bind(k.capt); super.rewrite(s)
        case Stmt.Var(_, _, capture, _) => bind(List(capture)); super.rewrite(s)
        case other => super.rewrite(other)
      }
      override def rewrite(b: BlockLit): BlockLit = { bind(b.cparams); super.rewrite(b) }
      override def rewrite(o: Operation): Operation = { bind(o.cparams); super.rewrite(o) }
    }
    collect.rewrite(d)

    val resolved = mutable.Map.empty[Id, Captures]
    object replace extends Tree.Rewrite {
      override def rewrite(b: BlockVar): BlockVar = b match {
        case BlockVar(id, tpe, capt) if capt.exists(direct.contains) =>
          BlockVar(id, tpe, capt.flatMap { c => if direct.contains(c) then resolved.getOrElseUpdate(c, resolve(Set(c))(direct.contains)) else Set(c) })
        case other => other
      }
    }
    replace.rewrite(d)
  }
}
