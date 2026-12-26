package jez

import jez.core.{Expr, Function, Leftovers, Param, Pass, Program, Type}
import jez.lower.BuildMode

/** What a program does can't depend on the steps of the compiler that make it faster. Set
  * `JEZ_WITHOUT=all` to run any other suite without them.
  */
class PassSuite extends ProgramChecks:

  private val choices: List[Set[Pass]] = Set.empty[Pass] :: Pass.values.toSet :: Pass.values.toList.map(Set(_))

  /** Runs a program with each choice of steps, and expects the same each time. */
  private def testChoices(name: String, source: String, error: String = "")(expected: String*): Unit = test(name) {
    val outcome = if error.isEmpty then Outcome(0, lines(expected), "") else Outcome(1, lines(expected), s"$error\n")
    for mode <- BuildMode.values; without <- choices do
      val found = run(source, mode, without = without)
      // A program that stops doesn't free what it has.
      val message = if error.isEmpty then found.errors else found.errors.linesIterator.filterNot(_.endsWith(" objects not freed")).map(_ + "\n").mkString
      assertEquals(found.copy(errors = message), outcome, s"$mode without $without")
  }

  private val say = "fn say[T](what: String, x: T): T = { print(what); x }\n"

  testChoices(
    "arguments, defaults and the object come in their order",
    say +
      """class Box(mt x: Int) { fn plus(a: Int, b: Int = say("default", 100)): Int = x + a + b }
        |fn text(a: Int, b: => Int): String = if (a > 0) "$a" else "$b $b"
        |fn main(): Unit = {
        |  print(say("object", Box(1)).plus(a = say("a", 2)))
        |  print(say("object", Box(1)).plus(b = say("b", 2), a = say("a", 3)))
        |  mt x = 1
        |  vl triple = (x, { x = 5; x }, x)
        |  print(triple)
        |  vl array = Array(1, 2)
        |  array[say("index", 1)] = say("value", 7)
        |  print(array[0] + { array[0] = 9; array[0] })
        |  print(text(1, say("never", 1)) + text(0, say("twice", 2)))
        |  print(say("left", false) && say("right", true))
        |  print(say("left", true) || say("right", true))
        |}""".stripMargin
  )("object", "a", "default", "103", "object", "b", "a", "6", "(1, 5, 5)", "index", "value", "10", "twice", "twice", "12 2", "left", "false", "left", "true")

  testChoices(
    "steps of collections, eager and lazy",
    say +
      """fn main(): Unit = {
        |  print(Vector(1, 2).map(x => say("a$x", x)).filter(x => say("b$x", x > 1)).sum)
        |  print(Vector(1, 2).lazy.map(x => say("a$x", x)).filter(x => say("b$x", x > 1)).sum)
        |  print(Vector(1, 2, 3).lazy.map(x => say("c$x", x)).exists(x => x == 2))
        |  mt count = 0
        |  for (x : Vector(1, 2).map(x => say("d$x", x))) { count += 1; print("$x is $count") }
        |}""".stripMargin
  )("a1", "a2", "b1", "b2", "2", "a1", "b1", "a2", "b2", "2", "c1", "c2", "true", "d1", "d2", "1 is 1", "2 is 2")

  testChoices(
    "the first of two failures",
    "fn main(): Unit = print(Vector(1, 0).map(x => 10 / x).map(x => Array(1)[x]).sum)",
    error = "test.jez:1:47: division by zero"
  )()

  testChoices(
    "a failure in the middle of a loop over an array",
    """fn main(): Unit = {
      |  vl a = Array(1, 2, 3)
      |  for (i : 0 until 5) { a[i] = a[i] * 2; print(a[i]) }
      |}""".stripMargin,
    error = "test.jez:3:32: there is no element 3, because the size is 3"
  )("2", "4", "6")

  testChoices(
    "values that change while others hold them",
    """record Item(name: String, tags: Vector[Int])
      |enum Tree {
      |  case Leaf
      |  case Node(left: Tree, key: Int, right: Tree)
      |}
      |fn insert(t: Tree, k: Int): Tree = t match {
      |  case Leaf          => Node(Leaf, k, Leaf)
      |  case Node(l, x, r) => if (k < x) Node(insert(l, k), x, r) else if (k > x) Node(l, x, insert(r, k)) else t
      |}
      |fn keys(t: Tree): List[Int] = t match {
      |  case Leaf          => Nil
      |  case Node(l, x, r) => keys(l) + (x :: keys(r))
      |}
      |fn main(): Unit = {
      |  mt one = Item("a", Vector(1, 2))
      |  vl old = one
      |  for (i : 0 until 3) one = one.copy(tags = one.tags.append(i))
      |  print((old, one))
      |  mt tree: Tree = Leaf
      |  for (k : Vector(5, 2, 8)) tree = insert(tree, k)
      |  vl before = tree
      |  for (k : Vector(1, 3, 8, 9)) tree = insert(tree, k)
      |  print((keys(before), keys(tree)))
      |}""".stripMargin
  )("(Item(a, Vector(1, 2)), Item(a, Vector(1, 2, 0, 1, 2)))", "(List(2, 5, 8), List(1, 2, 3, 5, 8, 9))")

  testChoices(
    "weak references live as long as variables",
    """class Node(vl name: String) { weak mt parent: Node+ = None }
      |fn inside(child: Node): Unit = {
      |  vl root = Node("root")
      |  child.parent = Some(root)
      |  print(child.parent.map(p => p.name))
      |}
      |fn main(): Unit = {
      |  vl child = Node("child")
      |  inside(child)
      |  print(child.parent.map(p => p.name))
      |}""".stripMargin
  )("Some(root)", "None")

  testChoices(
    "work in Futures",
    """fn main(): Unit = {
      |  vl c = Channel[Int](2)
      |  vl job = Future { for (i : 1 to 5) c.send(i); c.close(); "sent" }
      |  mt sum = 0
      |  mt next = c.receive()
      |  while (next.nonEmpty) { sum += next.getOrElse(0); next = c.receive() }
      |  print((sum, job.await(), (1 to 1000).toVector.parallel.map(x => x * 2).sum))
      |}""".stripMargin
  )("(15, sent, 1001000)")

  test("circles that are never freed, and those with a weak side") {
    def left(field: String) =
      s"""class Button(mt action: (() => Unit)+ = None) { mt count = 0 }
         |class Child(vl name: String) { $field mt parent: Parent+ = None }
         |class Parent(vl child: Child) { child.parent = Some(this) }
         |fn main(): Unit = {
         |  vl button = Button()
         |  button.action = Some(() => button.count += 1)
         |  Parent(Child("a"))
         |  print(button.count)
         |}""".stripMargin
    // The function value is a part of the button.
    assertEquals(run(left(""), BuildMode.Development), Outcome(0, "0\n", "3 objects not freed\n"))
    assertEquals(run(left("weak"), BuildMode.Development), Outcome(0, "0\n", "1 objects not freed\n"))
  }

  private def program(body: Expr, result: Type = Type.Int64, params: List[Param] = Nil): Program =
    Program(List(Function("main", params, result, body)), "main")

  test("what a step leaves behind") {
    val one = Expr.IntConst(1)
    assertEquals(Leftovers.returns(program(Expr.If(Expr.BoolConst(true), Expr.Return(one, Type.Int64), one))), List("function 'main' still has a 'Return'"))
    def opened(body: Expr) = Leftovers.rooms(program(Expr.Open("data", 0, Nil, body, Some("...1"))))
    val free = Expr.Then(Expr.FreeRoom("...1", 16), one)
    assertEquals(opened(free), Nil)
    assertEquals(opened(Expr.If(Expr.BoolConst(true), free, free)), Nil)
    assertEquals(opened(one), List("in function 'main': '...1' is used up 0 times"))
    assertEquals(opened(Expr.Then(free, free)), List("in function 'main': '...1' is used up 2 times"))
    assertEquals(opened(Expr.If(Expr.BoolConst(true), free, one)), List("in function 'main': only one branch uses up '...1'"))
    assertEquals(opened(Expr.Then(Expr.While(Expr.BoolConst(true), free)(), free)), List("in function 'main': a loop uses up '...1'"))
  }

  test("whole numbers that get too big, against exact ones") {
    val random = scala.util.Random(3)
    for (name, low, high) <- List(("Int", BigInt(Int.MinValue), BigInt(Int.MaxValue)), ("Long", BigInt(Long.MinValue), BigInt(Long.MaxValue))) do
      val special = List(low, low + 1, high, high - 1, BigInt(0), BigInt(1), BigInt(-1), BigInt(2), high / 2 + 1)
      def any() = if random.nextInt(3) == 0 then BigInt(high.bitLength + 1, random) + low else special(random.nextInt(special.size))
      val pairs = (for a <- special; b <- special yield (a, b)) ++ List.fill(200)((any(), any()))
      val expected = pairs.map { (a, b) =>
        List(a + b, a - b, a * b).map { exact =>
          val wrapped = if name == "Int" then BigInt(exact.toInt) else BigInt(exact.toLong)
          s"$wrapped ${if wrapped == exact then s"Some($exact)" else "None"} ${exact.max(low).min(high)}"
        }.mkString(" ")
      }
      val shown = List("Add", "Subtract", "Multiply").flatMap(op => List("wrapping", "checked", "saturating").map(kind => s"$${$kind$op(a, b)}")).mkString(" ")
      val source =
        s"""import jez.math.*
           |fn main(): Unit = for (i : 0 until ${pairs.size}) {
           |  vl p = input().getOrElse("").split(" ").map(t => t.to$name.getOrElse(0))
           |  vl (a, b) = (p[0], p[1])
           |  print("$shown")
           |  if (checkedAdd(a, b).nonEmpty && !(a + b == wrappingAdd(a, b) && Vector(a, b).sum == a + b)) print("another sum")
           |}""".stripMargin
      for mode <- BuildMode.values do
        assertEquals(run(source, mode, input = pairs.map((a, b) => s"$a $b\n").mkString.getBytes), Outcome(0, lines(expected), ""), s"$name $mode")
      // A calculation of the program, one that the library does, and one with a function value
      for what <- List("a + b", "Vector(a, b).sum", "Vector(a, b).reduce((x, y) => x + y)") do
        val source = s"fn main(): Unit = {\n  vl (a, b): ($name, $name) = ($high, 1)\n  print($what)\n}"
        assertEquals(run(source, BuildMode.Release), Outcome(0, s"$low\n", ""), what)
        val stopped = run(source, BuildMode.Development)
        assert(stopped.status == 1 && stopped.errors.startsWith("test.jez:3:") && stopped.errors.contains(s"the result doesn't fit in $name"), stopped)
  }
