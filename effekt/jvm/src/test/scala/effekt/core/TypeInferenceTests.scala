package effekt
package core

import effekt.core.Type.*
import effekt.util.messages.{ DebugMessaging, ErrorReporter }
import effekt.util.DB

class TypeInferenceTests extends CoreTests {

  val SomeC: Id    = Id("Some")
  val NoneC: Id    = Id("None")
  val OptionId: Id = Id("Option")
  val f: Id        = Id("f")
  val r: Id        = Id("r")
  val value: Id    = Id("value")
  val g: Id        = Id("g")
  val x: Id        = Id("x")
  val y: Id        = Id("y")
  val A: Id        = Id("A")
  val B: Id        = Id("B")
  val C: Id        = Id("C")
  val infixPlus      = Id("infixPlus")

  def OptionT(tpe: core.ValueType): core.ValueType.Data =
    core.ValueType.Data(OptionId, List(tpe))

  test("infer Make type") {

    // Some[Int](42)
    val option = Make(OptionT(TInt), SomeC, List(), List(Literal(42, TInt)))

    // Option[Int]
    val expected = OptionT(TInt)

    assertEquals(option.tpe, expected)
  }

  test("names are used with the type of their binder") {
    def thunk(result: ValueType) = BlockType.Function(Nil, Nil, Nil, Nil, List(result))
    def check(block: Block) = checkNames(captures = false)(ModuleDecl("test", Nil, Nil, Nil, List(Toplevel.Def(Id("main"), block)), Nil))

    // { (x: Int) => return x }
    def value(used: ValueType) =
      Block.BlockLit(Nil, Nil, List(ValueParam(x, TInt)), Nil, Stmt.Return(List(ValueVar(x, used))))
    // { () {f: () => Int} => f() }
    def block(used: ValueType) =
      Block.BlockLit(Nil, List(f), Nil, List(BlockParam(f, thunk(TInt), Set(f))),
        Stmt.App(Block.BlockVar(f, thunk(used), Set(f)), Nil, Nil, Nil))

    check(value(TInt))
    check(block(TInt))
    intercept[TypeError] { check(value(TString)) }
    intercept[TypeError] { check(block(TString)) }
    // not bound
    intercept[TypeError] { check(Block.BlockLit(Nil, Nil, Nil, Nil, Stmt.Return(List(ValueVar(y, TInt))))) }
  }

  test("shift and resume with multiple values") {
    val p = Id("p")
    val k = Id("k")
    val prompt: Block.BlockVar = Block.BlockVar(p, BlockType.Prompt(List(TInt), Set.empty), Set(p))
    val resumption = BlockType.Resume(List(TInt, TBoolean), Set(p), List(TInt), Set.empty)

    // shift(p) { {k: Resume[(Int, Bool) @ {p}, Int @ {}]} => resume(k) { return 1, true } }
    val resumed = Stmt.Return(List(Literal(1, TInt), Literal(true, TBoolean)))
    val resume = Stmt.Resume(Block.BlockVar(k, resumption, Set.empty), resumed)
    val shift = Stmt.Shift(prompt, BlockParam(k, resumption, Set.empty), resume)

    assertEquals(resume.tpe, List(TInt))
    assertEquals(shift.tpe, List(TInt, TBoolean))
    assertEquals(typecheck(shift).tpe, List(TInt, TBoolean))

    // resuming with the wrong number of values
    intercept[TypeError] {
      typecheck(Stmt.Resume(Block.BlockVar(k, resumption, Set.empty), Stmt.Return(List(Literal(1, TInt)))))
    }
  }

  test("reset and shift with multiple answers") {
    val p = Id("p")
    val k = Id("k")
    val answer = List(TInt, TBoolean)
    val promptParam = BlockParam(p, BlockType.Prompt(answer, Set.empty), Set(p))
    val prompt: Block.BlockVar = Block.BlockVar(p, BlockType.Prompt(answer, Set.empty), Set(p))
    val resumption = BlockType.Resume(List(TInt), Set(p), answer, Set.empty)

    // reset { {p: Prompt[(Int, Bool) @ {}]} => val x = shift(p) { {k} => resume(k) { return 1 } }; return x, true }
    val shift = Stmt.Shift(prompt, BlockParam(k, resumption, Set.empty),
      Stmt.Resume(Block.BlockVar(k, resumption, Set.empty), Stmt.Return(List(Literal(1, TInt)))))
    val body = Stmt.Val(List(x), shift, Stmt.Return(List(ValueVar(x, TInt), Literal(true, TBoolean))))
    val reset = Stmt.Reset(Block.BlockLit(Nil, List(p), Nil, List(promptParam), body))

    assertEquals(shift.tpe, List(TInt))
    assertEquals(reset.tpe, answer)
    assertEquals(typecheck(reset).tpe, answer)

    // the shift body must compute the answer of the prompt
    intercept[TypeError] {
      val wrong = BlockType.Resume(List(TInt), Set(p), List(TInt), Set.empty)
      typecheck(Stmt.Shift(prompt, BlockParam(k, wrong, Set.empty),
        Stmt.Resume(Block.BlockVar(k, wrong, Set.empty), Stmt.Return(List(Literal(1, TInt))))))
    }
  }

  test("captures of reset, shift, and resume") {
    val p = Id("p")
    val pc = Id("pc")
    val k = Id("k")
    val f = Id("f")
    val g = Id("g")
    val below = Set(Id("io"))
    val prompt: Block.BlockVar = Block.BlockVar(p, BlockType.Prompt(List(TInt), below), Set(pc))
    val resumption = BlockType.Resume(List(TInt), Set(pc, g), List(TInt), below)

    def call(f: Id, capt: Captures): Stmt = Stmt.App(Block.BlockVar(f, BlockType.Function(Nil, Nil, Nil, Nil, List(TInt)), capt), Nil, Nil, Nil)

    // reset { {p @ pc: Prompt[Int @ {io}]} =>
    //   shift(p) { {k: Resume[Int @ {pc, g}, Int @ {io}]} => val x = f() /* uses io */; resume(k) { g() } }
    // }
    val resume = Stmt.Resume(Block.BlockVar(k, resumption, below), call(g, Set(g)))
    val shift = Stmt.Shift(prompt, BlockParam(k, resumption, below), Stmt.Val(List(x), call(f, below), resume))
    val reset = Stmt.Reset(Block.BlockLit(Nil, List(pc), Nil, List(BlockParam(p, prompt.annotatedTpe, Set(pc))), shift))

    // `g` is available where `k` was captured
    assertEquals(resume.capt, below)
    assertEquals(typecheck(resume).capt, below)
    // `io` is available on the stack below the prompt
    assertEquals(shift.capt, Set(pc, g))
    assertEquals(typecheck(shift).capt, Set(pc, g))
    assertEquals(reset.capt, below + g)
    assertEquals(typecheck(reset).capt, below + g)
  }

  /** The program has a type, but it only checks if we ignore captures. */
  def assertWrongCaptures(block: Block)(using munit.Location) = {
    val program = ModuleDecl("test", Nil, Nil, Nil, List(Toplevel.Def(Id("main"), block)), Nil)
    program.typecheck()
    intercept[TypeError] { program.typecheck(captures = true) }
  }
  def assertChecks(block: Block) =
    ModuleDecl("test", Nil, Nil, Nil, List(Toplevel.Def(Id("main"), block)), Nil).typecheck(captures = true)

  test("shift and resume only use what is available") {
    val p = Id("p")
    val k = Id("k")
    val thunk = BlockType.Function(Nil, Nil, Nil, Nil, List(TInt))

    // { {f: () => Int, g: () => Int} =>
    //   reset { {p: Prompt[Int @ below]} =>
    //     shift(p) { {k: Resume[Int @ used, Int @ below]} => val x = f(); resume(k) { g() } }
    //   }
    // }
    def program(used: Captures, below: Captures) = {
      def call(f: Id): Stmt = Stmt.App(Block.BlockVar(f, thunk, Set(f)), Nil, Nil, Nil)
      val prompt = BlockType.Prompt(List(TInt), below)
      val resumption = BlockType.Resume(List(TInt), used, List(TInt), below)
      val shift = Stmt.Shift(Block.BlockVar(p, prompt, Set(p)), BlockParam(k, resumption, below),
        Stmt.Val(List(x), call(f), Stmt.Resume(Block.BlockVar(k, resumption, below), call(g))))
      val reset = Stmt.Reset(Block.BlockLit(Nil, List(p), Nil, List(BlockParam(p, prompt, Set(p))), shift))
      Block.BlockLit(Nil, List(f, g), Nil, List(BlockParam(f, thunk, Set(f)), BlockParam(g, thunk, Set(g))), reset)
    }
    assertChecks(program(used = Set(p, g), below = Set(f, g)))
    assertWrongCaptures(program(used = Set(p), below = Set(f, g)))
    assertWrongCaptures(program(used = Set(p, g), below = Set(g)))
    // the captures of the prompt are not in scope outside of `reset`
    assertWrongCaptures(program(used = Set(p, g), below = Set(f, g, p)))
  }

  test("each use of a let chooses its captures") {
    val a = Id("a")
    val b = Id("b")
    val c = Id("c")
    val old = Id("old")
    val thunk = BlockType.Function(Nil, Nil, Nil, Nil, List(TInt))
    def boxed(capt: Captures) = ValueType.Boxed(thunk, capt)
    def use(capt: Captures) = Expr.ValueVar(x, boxed(capt))
    val take = BlockType.Function(Nil, Nil, List(boxed(Set(a)), boxed(Set(b))), Nil, List(TInt))

    // { {a, b, f: (() => Int at {a}, () => Int at {b}) => Int} =>
    //   let x[cparams] = box {annotated} { () => return 42 }
    //   f(x, x)
    // }
    def program(cparams: List[Id], annotated: Captures) =
      Block.BlockLit(Nil, List(a, b, f), Nil, List(BlockParam(a, thunk, Set(a)), BlockParam(b, thunk, Set(b)), BlockParam(f, take, Set(f))),
        Stmt.Let(x, cparams, Expr.Box(Block.BlockLit(Nil, Nil, Nil, Nil, Stmt.Return(List(Literal(42, TInt)))), annotated),
          Stmt.App(Block.BlockVar(f, take, Set(f)), Nil, List(use(Set(a)), use(Set(b))), Nil)))

    assertChecks(program(List(c), Set(c)))
    assertWrongCaptures(program(Nil, Set(a)))
    assertWrongCaptures(program(Nil, Set(a, b)))
    assertWrongCaptures(program(List(c), Set(a, c)))
    // every other capture has to be in scope
    assertWrongCaptures(program(Nil, Set(old)))
    assertWrongCaptures(program(List(c), Set(c, old)))
  }

  test("captures of region allocations") {
    val rc = Id("rc")
    // var x in r @ rc = 42; get y = !x @ rc; return y
    val alloc = Stmt.Alloc(x, Expr.Literal(42, TInt), r, Set(rc),
      Stmt.Get(y, TInt, x, Set(rc),
        Stmt.Return(List(Expr.ValueVar(y, TInt)))))
    val region = Stmt.Region(Block.BlockLit(Nil, List(rc), Nil, List(BlockParam(r, TRegion, Set(rc))), alloc))

    assertEquals(alloc.capt, Set(rc))
    assertEquals(typecheck(alloc).capt, Set(rc))
    assertEquals(region.capt, Set.empty)
    assertEquals(typecheck(region).capt, Set.empty)
  }

  test("type equality") {
    assertEquals(Type.equals(TInt, TInt), true)
    assertEquals(Type.equals(TInt, TBoolean), false)
    assertEquals(Type.equals(TInt, TBottom), false)
    assertEquals(Type.equals(TBottom, TInt), false)
    assertEquals(Type.equals(TBottom, TBottom), true)

    assertEquals(Type.equals(OptionT(TInt), OptionT(TInt)), true)
    assertEquals(Type.equals(OptionT(TInt), OptionT(TBoolean)), false)

    assertEquals(Type.equals(Set(f, g), Set(g, f)), true)

    // () => A
    def thunk(id: Id) = BlockType.Function(Nil, Nil, Nil, Nil, List(ValueType.Var(id)))

    // [A](A) {f: () => A } => () => A at {f}
    val polyA = BlockType.Function(A :: Nil, f :: Nil,
      ValueType.Var(A) :: Nil,
      thunk(A) :: Nil,
      List(ValueType.Boxed(thunk(A), Set(f))))

    val polyB1 = BlockType.Function(B :: Nil, f :: Nil,
      ValueType.Var(B) :: Nil,
      thunk(B) :: Nil,
      List(ValueType.Boxed(thunk(B), Set(f))))

    val polyB2 = BlockType.Function(B :: Nil, g :: Nil,
      ValueType.Var(B) :: Nil,
      thunk(B) :: Nil,
      List(ValueType.Boxed(thunk(B), Set(g))))

    assertEquals(Type.equals(polyA, polyB1), true)
    assertEquals(Type.equals(polyB1, polyB2), true)
    assertEquals(Type.equals(polyA, polyB2), true)

    val polyB3 = BlockType.Function(B :: Nil, f :: g :: Nil,
      ValueType.Var(B) :: Nil,
      thunk(B) :: thunk(B) :: Nil,
      List(ValueType.Boxed(thunk(B), Set(g))))

    val polyB4 = BlockType.Function(B :: Nil, f :: g :: Nil,
      ValueType.Var(B) :: Nil,
      thunk(B) :: thunk(B) :: Nil,
      List(ValueType.Boxed(thunk(B), Set(f, g))))

    assertEquals(Type.equals(polyA, polyB3), false)

    // TODO since right now we ignore captures, these are equal (but should not!)
    assertEquals(Type.equals(polyB3, polyB4), true)
  }

  test("compatibility") {
    Free.mergeValues(DB.empty, DB.empty)
    Free.mergeValues(DB(f -> TInt), DB.empty)
    Free.mergeValues(DB(f -> TInt), DB(f -> TInt))
    Free.mergeValues(DB(f -> TInt), DB(f -> TInt, g -> TByte))

    intercept[TypeError] {
      Free.mergeValues(DB(f -> TInt), DB(f -> TBoolean, g -> TByte))
    }
  }

  test("typechecking") {

    given DeclarationContext(List(
      Declaration.Data(OptionId, A :: Nil,
        Constructor(SomeC, Nil, Field(value, ValueType.Var(A)) :: Nil) ::
        Constructor(NoneC, Nil, Nil) :: Nil)
    ), Nil)

    val ex1 = Stmt.Val(List(x),
      Stmt.Return(List(Expr.Literal(42, TInt))),
      Stmt.Return(List(Expr.ValueVar(x, TInt))))

    assertEquals(ex1.tpe, List(TInt))
    assertEquals(ex1.capt, Set.empty)
    assertEquals(ex1.free, Free.value(x, TInt).withoutValue(x, TInt))

    // we can even type check open terms:
    val ex2 = Stmt.Return(List(Expr.ValueVar(x, TInt)))
    assertEquals(typecheck(ex2),
      Typing(List(TInt), Set.empty, Constraints.empty))

    assertEquals(ex2.free, Free.value(x, TInt))

    val add: Block.BlockVar = Block.BlockVar(infixPlus, BlockType.Function(Nil, Nil, List(TInt, TInt), Nil, List(TInt)), Set.empty)

    val ex3 = Stmt.Val(List(x),
      Stmt.Return(List(Expr.Literal(42, TInt))),
      Stmt.Return(List(Expr.PureApp(add, Nil, Expr.ValueVar(x, TInt) :: Expr.ValueVar(x, TInt) :: Nil))))

    val result3 = typecheck(ex3)
    assertEquals(result3.tpe, List(TInt))
    assertEquals(result3.capt, Set.empty)
    assert(ex3.free.freeIds == Set(add.id))

    // [A](Option[A], A): A
    val orElse: Block.BlockVar = Block.BlockVar(f, BlockType.Function(A :: Nil, Nil, List(OptionT(ValueType.Var(A)), ValueType.Var(A)), Nil, List(ValueType.Var(A))), Set.empty)

    shouldTypeCheckAs(TInt, Expr.PureApp(orElse, TInt :: Nil, Expr.ValueVar(x, OptionT(TInt)) :: Expr.ValueVar(y, TInt) :: Nil))

    // swapped arguments
    intercept[TypeError] {
      val res = typecheck(Expr.PureApp(orElse, TInt :: Nil, Expr.ValueVar(y, TInt) :: Expr.ValueVar(x, OptionT(TInt)) :: Nil))
      res.check()
    }
    // too few arguments
    intercept[TypeError] {
      val res = typecheck(Expr.PureApp(orElse, TInt :: Nil, Expr.ValueVar(x, OptionT(TInt)) :: Nil))
      res.check()
    }

    val ex4: Expr.Make = Make(OptionT(TInt), SomeC, List(), List(Literal(42, TInt)))
    assertSameType(ex4.tpe, OptionT(TInt))
    assertEquals(ex4.typing.constraints, Vector(ex4))

    val ex5: Expr.Make = Make(OptionT(TInt), NoneC, List(), List())
    assertSameType(ex5.tpe, OptionT(TInt))
    assertEquals(ex5.typing.constraints, Vector(ex5))
  }

  val ex6 = Stmt.Region(Block.BlockLit(Nil, r :: Nil, Nil, BlockParam(r, TRegion, Set(r)) :: Nil,
    Stmt.Alloc(x, Expr.Literal(42, TInt), r, Set(r),
      Stmt.Get(y, TInt, x, Set(r),
        Stmt.Return(List(Expr.ValueVar(y, TInt)))))))

  println(ex6.tpe)

  inline def assertSameType(got: ValueType, expected: ValueType)(using DeclarationContext): Unit =
    assertEquals(Type.equals(got, expected), true)

  inline def shouldTypeCheckAs(expected: ValueType, expr: Expr)(using DeclarationContext): Unit =
    expr.typing.check()
    assertSameType(expr.tpe, expected)
}
