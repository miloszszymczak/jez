package jez

import jez.core.*
import jez.core.Expr.*
import jez.lower.BuildMode

/** Loops that only borrow the elements of a `Vector`, a `Set` or a `Map`, and functions that have to borrow an argument. */
class BorrowSuite extends ProgramChecks:

  /** The most references that a round of an innermost loop of the program itself makes. */
  private def references(source: String): List[String] =
    val report = Report()
    val executable = java.nio.file.Files.createTempFile("jez-test", "")
    try assertEquals(Compiler(report = Some(report), verifies = true).compile("test.jez", source, BuildMode.Release, executable), Right(()))
    finally java.nio.file.Files.deleteIfExists(executable): Unit
    report.lines.filter(_.contains("new reference"))

  /** Development builds also notice memory that is freed twice, never, or too early. */
  private def testLoops(name: String, body: String)(expected: String*)(using munit.Location): Unit =
    testProgram(name, body)(expected*)
    test(s"$name, with a check of each access to memory") {
      val outcome = run(body, BuildMode.Development, options = List("-fsanitize=address", "-DJEZ_FINDS_LATE_READS"))
      assertEquals(outcome, Outcome(0, lines(expected), ""))
    }

  test("loops over what can't change count nothing") {
    val source =
      """record Order(city: String, amount: Int)
        |fn main(): Unit = {
        |  vl words = input().getOrElse("").split(" ")
        |  vl orders = words.map(w => Order(w, w.size))
        |  vl seen = MtSet[String]()
        |  vl counts = MtMap[String, Int]()
        |  for (w : words) seen.add(w)
        |  for (w : words) counts[w] = 1
        |  for (w : words) counts[w] += 1
        |  for (i : 0 until words.size) counts[words[i]] = i
        |  for (o : orders) if (o.amount > 1) counts[o.city] = o.amount
        |  for (w : words.toSet) counts[w] = 2
        |  for ((w, n) : counts.toMap) if (n > 1) seen.add(w)
        |  print("${seen.size} ${counts.size}")
        |}""".stripMargin
    assertEquals(references(source), Nil)
    // Someone else can change this one, so the loop has to hold on to the key.
    assertEquals(references(source.replace("counts.toMap)", "counts)")).length, 1)
  }

  testLoops(
    "elements that the loop gives to somebody else",
    """class Box(mt value: String)
      |fn longer(xs: Vector[String], n: Int): Vector[String] = xs.append("n$n").updated(0, "first")
      |fn main(): Unit = {
      |  vl words = (0 until 5).toVector.map(i => "word $i")
      |  vl box = Box("")
      |  mt last = ""
      |  vl kept = MtVector[String]()
      |  vl later = MtVector[() => String]()
      |  for (w : words) {
      |    box.value = w
      |    last = w
      |    kept.add(w)
      |    later.add(() => w + "!")
      |  }
      |  print("${box.value} $last ${kept.size} ${later[1]()} ${later[4]()}")
      |  vl rows = Vector(words, Vector("x"))
      |  vl changed = MtVector[Vector[String]]()
      |  for (row : rows) changed.add(longer(row, row.size))
      |  print(rows)
      |  print(changed)
      |  for (row : rows, w : row) if (w == "x" || w.endsWith("3")) kept.add(w)
      |  print(kept.size)
      |  vl found = MtMap[String, Vector[String]]()
      |  for ((w, n) : words.map(w => (w, w.size)).toMap) found[w] = found.get(w).getOrElse(Vector()).append(w)
      |  print(found.size)
      |  for (w : words.toSet) found.remove(w)
      |  print(found.size)
      |}""".stripMargin
  )(
    "word 4 word 4 5 word 1! word 4!",
    "Vector(Vector(word 0, word 1, word 2, word 3, word 4), Vector(x))",
    "MtVector(Vector(first, word 1, word 2, word 3, word 4, n5), Vector(first, n1))",
    "7",
    "5",
    "0"
  )

  testLoops(
    "a loop whose collection gets another value meanwhile",
    """fn walk(xs: Vector[String], all: MtVector[Vector[String]]): String = {
      |  mt result = ""
      |  for (x : xs) {
      |    all.clear()
      |    all.add(Vector("other ${all.size}"))
      |    result += x
      |  }
      |  result
      |}
      |fn main(): Unit = {
      |  mt words = (0 until 4).toVector.map(i => "w$i")
      |  mt text = ""
      |  for (w : words) {
      |    words = Vector("new $w")
      |    text += w
      |  }
      |  print("$text $words")
      |  mt i = 0
      |  while (i < 3) {
      |    vl first = words[0]
      |    words = words.append("more $i").updated(0, "$first.")
      |    text = first
      |    i += 1
      |  }
      |  print("$text $words")
      |  vl all = MtVector[Vector[String]]()
      |  all.add((0 until 3).toVector.map(i => "a$i"))
      |  print(walk(all[0], all))
      |  mt table = (0 until 3).toVector.map(i => ("k$i", "v$i")).toMap
      |  for ((k, v) : table) table = table.removed(k).updated(v, k)
      |  print(table.size)
      |}""".stripMargin
  )("w0w1w2w3 Vector(new w3)", "new w3.. Vector(new w3..., more 0, more 1, more 2)", "a0a1a2", "3")

  testLoops(
    "elements for other threads and for a lazy result",
    """import jez.stream.*
      |fn main(): Unit = {
      |  vl words = (0 until 200).toVector.map(i => "word ${i % 7}")
      |  vl sizes = (0 until 8).toVector.parallel.map { part =>
      |    vl counts = MtMap[String, Int]()
      |    for (w : words) counts[w] = part
      |    for (w : words) counts[w] += 1
      |    counts.size
      |  }
      |  print(sizes.sum)
      |  vl started = MtVector[Future[String]]()
      |  for (w : words.take(20)) started.add(Future(w + "?"))
      |  mt total = 0
      |  for (one : started) total += one.await().size
      |  print(total)
      |  mt chosen = words.lazy.filter(_ == "none")
      |  for (w : words.take(3)) chosen = words.lazy.map(x => x + w)
      |  print(chosen.take(2).toVector)
      |}""".stripMargin
  )("56", "140", "Vector(word 0word 2, word 1word 2)")

  testLoops(
    "objects with weak references",
    """class Node(vl name: String) {
      |  weak mt next: Node+ = None
      |}
      |fn main(): Unit = {
      |  mt nodes = (0 until 3).toVector.map(i => Node("n$i"))
      |  mt last: Node+ = None
      |  for (node : nodes) {
      |    node.next = last
      |    last = Some(node)
      |  }
      |  for (node : nodes) {
      |    nodes = Vector()
      |    last = None
      |    print("${node.name} ${node.next.map(_.name)}")
      |  }
      |}""".stripMargin
  )("n0 None", "n1 Some(n0)", "n2 Some(n1)")

  // Trees

  private val text = Type.Text
  private val box = Layout("Box", List(List(Type.Text)), boxed = true)
  private val start = Function("start", Nil, Type.Int64, IntConst(0))

  private def program(functions: Function*): Program = Program(start :: functions.toList, "start", List(box))

  test("a function that has to borrow makes a reference where it keeps the argument") {
    val made = Make("Box", 0, List(Local("x")))
    def function(isLent: Boolean) = Function("keep", List(Param("x", text, isLent)), Type.Data("Box"), made)
    def counted(isLent: Boolean) = Counting.insert(program(function(isLent)))
    assertEquals(counted(false).functions.last, function(false))
    assertEquals(counted(true).functions.last.body, Make("Box", 0, List(Keep(Local("x")))))
    for isLent <- List(true, false) do assertEquals(Leftovers.borrowed(counted(isLent)), Nil)
  }

  test("a loop by recursion can't promise to borrow what it makes") {
    val again = Call("again", List(Call("jez_make", Nil)))
    val function = Function("again", List(Param("x", text, isLent = true)), Type.Unit, If(Binary(BinaryOp.Equal, ByteLength(Local("x")), Int32Const(0)), UnitConst, again))
    val all = program(function).copy(externals = List(External("jez_make", Nil, text)))
    val problem = intercept[IllegalArgumentException](Counting.insert(all))
    assertEquals(problem.getMessage, "'again' calls itself, so it can't borrow its argument 1")
    val _ = Counting.insert(all.copy(functions = List(start, function.copy(params = List(Param("x", text))))))
  }

  test("mistakes with something borrowed") {
    val lent = List(Param("x", text, isLent = true))
    val boxed = List(Param("x", Type.Data("Box"), isLent = true))
    val taker = Function("taker", List(Param("y", text)), Type.Unit, Drop(Local("y")))
    def problems(params: List[Param], result: Type, body: Expr) = Leftovers.borrowed(program(taker, Function("f", params, result, body)))
    def f(problem: String) = List(s"in function 'f': $problem something that is only borrowed")
    assertEquals(problems(lent, Type.Unit, Drop(Local("x"))), f("a 'Drop' gives up"))
    assertEquals(problems(lent, Type.Unit, Let("z", Local("x"), Drop(Local("z")))), f("a 'Drop' gives up"))
    assertEquals(problems(lent, text, Local("x")), f("it returns"))
    assertEquals(problems(lent, text, Keep(Local("x"))), Nil)
    assertEquals(problems(boxed, text, Field(Local("x"), 0, 0)), f("it returns"))
    assertEquals(problems(boxed, Type.Unit, Open("x", 0, Nil, UnitConst, None)), f("an 'Open' takes apart"))
    assertEquals(problems(lent, Type.Unit, Call("taker", List(Local("x")))), f("'taker' takes over"))
    assertEquals(problems(lent, Type.Unit, Call("taker", List(Keep(Local("x"))))), Nil)
    assertEquals(problems(lent, Type.Data("Box"), Make("Box", 0, List(If(BoolConst(true), Keep(Local("x")), Local("x"))))), f("new data holds"))
    assertEquals(problems(lent, Type.Unit, LetMutable("m", Keep(Local("x")), Assign("m", Local("x")))), f("'m' holds"))
  }
