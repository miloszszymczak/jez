package jez

import jez.core.*
import jez.core.Expr.*
import jez.lower.BuildMode

class OptimizerSuite extends ProgramChecks:

  test("shared type information keeps locals separate across functions and programs") {
    def early(name: String, tpe: Type, value: Expr) =
      Function(name, List(Param("x", tpe)), tpe, Let("y", Local("x"), If(BoolConst(true), Return(Local("y"), tpe), value)))
    val text = early("text", Type.Text, TextConst("unused"))
    val number = early("number", Type.Int32, Int32Const(0))
    val start = Function("start", Nil, Type.Int64, IntConst(0))
    for functions <- List(List(text, number), List(number, text)) do
      val p = Program(start :: functions, "start")
      val exits = Exits.remove(Loops.simplify(p))
      assertEquals(Leftovers.returns(exits), Nil)
      assertEquals(Checker.check(Counting.insert(exits)), Nil)
  }

  test("ownership propagates up a chain regardless of visit order") {
    val params = List(Param("x", Type.Text))
    def forward(name: String, to: String) = Function(name, params, Type.Text, Call(to, List(Local("x"))))
    val functions = List(forward("a", "b"), forward("b", "c"), Function("c", params, Type.Text, Local("x")))
    val start = Function("start", Nil, Type.Int64, IntConst(0))
    for order <- functions.permutations do
      val p = Program(start :: order, "start")
      // All three functions can transfer the reference without a Keep or Drop.
      assertEquals(Counting.insert(p), p)
  }

  test("mutually recursive calls transfer ownership and leave borrowed siblings alive") {
    val source =
      """fn even(xs: Vector[String], n: Int): Vector[String] =
        |  if (n == 0) xs else odd(xs, n - 1)
        |fn odd(xs: Vector[String], n: Int): Vector[String] = even(xs, n - 1)
        |fn main(): Unit = {
        |  vl words = Vector("a", "b")
        |  print(even(words, 1000))
        |  print(words.size)
        |}""".stripMargin
    for mode <- BuildMode.values do assertEquals(run(source, mode), Outcome(0, "Vector(a, b)\n2\n", ""))
  }

  test("only read-only helpers allow the fast loop, including through a wrapper") {
    val one = Int32Const(1)
    val array = Local("xs")
    val params = List(Param("xs", Type.Array(Type.Int32)))
    val index = If(Binary(BinaryOp.UnsignedLess, Local("i"), Length(array)), Local("i"), Stop("bounds"))
    val body = Let("index", index, SetElement(array, Local("index"), Call("wrapper", List(array))))
    val next = Assign("counter", Binary(BinaryOp.WrappingAdd, Local("counter"), one))
    val loop = While(Binary(BinaryOp.SignedLess, Local("counter"), one), Then(Let("i", Local("counter"), body), next))()
    val original = LetMutable("counter", Int32Const(0), loop)
    def optimized(helper: Expr): Expr =
      val functions = List(
        Function("update", params, Type.Unit, original),
        Function("wrapper", params, Type.Int32, Call("helper", List(array))),
        Function("helper", params, Type.Int32, helper)
      )
      Loops.simplify(Program(functions, "update")).functions.head.body
    optimized(Length(array)) match
      case If(_, fast, fallback) =>
        assertEquals(fallback, original)
        def contains(expr: Expr, part: Expr): Boolean = expr == part || expr.parts.exists(contains(_, part))
        assert(!contains(fast, Stop("bounds")))
        assert(contains(fast, Call("wrapper", List(array))))
      case other => fail(s"missing guarded loop in $other")
    assertEquals(optimized(Then(Resize(array, one), one)), original)
    assertEquals(optimized(Call("wrapper", List(array))), original)
  }

  test("loop helpers preserve negative indexes, empty ranges, in-place updates and failures") {
    val source =
      """fn twice(x: Int): Int = 2 * x
        |fn update(a: Array[Int], start: Int, end: Int): Unit =
        |  for (i : start until end) a[i] = twice(a[i])
        |fn main(): Unit = {
        |  vl a = Array(3, 5, 7)
        |  update(a, 0, 3)
        |  update(a, -1, 0)
        |  update(a, 8, 7)
        |  print(a.toVector)
        |  update(a, 1, 4)
        |}""".stripMargin
    for mode <- BuildMode.values do
      val usual = run(source, mode, without = Set(Pass.Loops))
      assertEquals(usual.status, 1)
      assertEquals(usual.output, "Vector(6, 10, 28)\n")
      assert(usual.errors.contains("there is no element 3"), usual)
      assertEquals(run(source, mode), usual)
  }

  test("a helper that replaces a row prevents hoisting the row read") {
    val source =
      """fn change(rows: Array[Array[Int]], i: Int): Unit =
        |  if (i == 1) rows[0] = Array(4, 5, 6)
        |fn main(): Unit = {
        |  vl rows = Array(Array(1, 2, 3))
        |  mt sum = 0
        |  for (i : 0 until 3) {
        |    change(rows, i)
        |    sum += rows[0][i]
        |  }
        |  print(sum)
        |}""".stripMargin
    for mode <- BuildMode.values do assertEquals(run(source, mode), Outcome(0, "12\n", ""))
  }
