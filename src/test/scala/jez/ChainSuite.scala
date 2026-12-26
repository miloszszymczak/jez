package jez

import jez.lower.{BuildMode, Lowering}
import jez.typed.Typer

/** Checks chains such as `xs.map(f).filter(g).sum`, which the compiler turns into one loop if nobody can notice. */
class ChainSuite extends ProgramChecks:

  private def program(body: String): String =
    s"""import jez.random.Random
       |class Counter(mt n: Int) {
       |  fn next(): Int = { n += 1; n }
       |}
       |trait Shape { fn area: Double }
       |record Square(side: Double) extends Shape { fn area: Double = side * side }
       |record Box(a: Double, b: Double) extends Shape { fn area: Double = a * b }
       |fn seen(x: Int): Int = { print("seen $$x"); x }
       |fn twice[T](xs: Vector[T], f: T => T): Vector[T] = xs.map(x => f(x)).map(x => f(x)).filter(_ => true)
       |fn main(): Unit = {
       |vl xs = Vector(1, 2, 3, 4, 5, 6)
       |$body
       |}""".stripMargin

  private def testBody(name: String, body: String)(expected: String*)(using munit.Location): Unit =
    testProgram(name, program(body.stripMargin))(expected*)

  testBody(
    "side effects keep their order",
    """print(xs.take(2).map(x => seen(x)).map(x => seen(x * 10)).sum)
      |xs.take(2).map(_ + 1).foreach(x => print("each $x"))
      |xs.take(2).map(x => seen(x)).foreach(x => print("each $x"))
      |print(xs.map(x => seen(x)).filter(_ > 1).take(1))"""
  )(
    List("seen 1", "seen 2", "seen 10", "seen 20", "30", "each 2", "each 3", "seen 1", "seen 2", "each 1", "each 2") ++
      (1 to 6).map(x => s"seen $x") :+ "Vector(2)" *
  )

  testBody(
    "data that changes",
    """vl counter = Counter(0)
      |print(xs.map(_ => counter.next()).map(_ + counter.n))
      |vl counters = Vector(Counter(1), Counter(2))
      |print(counters.map(c => c.next()).map(_ + counters[1].n).sum)
      |vl places = Array(1, 2, 3)
      |(0 until 3).map(i => places[i]).foreach { x => if (x < 3) places[x] = 100 }
      |print(places.toVector)
      |vl grown = MtVector(1, 2, 3)
      |grown.map(_ * 2).foreach { x => grown.add(x) }
      |print(grown.toVector)
      |mt offset = 1
      |print(xs.map(_ + offset).foldLeft({ offset = 100; offset }, (a, b) => a + b))
      |vl random = Random(5)
      |vl again = Random(5)
      |vl numbers = xs.map(_ => random.int(0 until 100)).map(_ + random.int(0 until 100))
      |vl first = xs.map(_ => again.int(0 until 100))
      |print(numbers == first.map(_ + again.int(0 until 100)))"""
  )("Vector(7, 8, 9, 10, 11, 12)", "11", "Vector(1, 100, 100)", "Vector(1, 2, 3, 2, 4, 6)", "127", "true")

  testBody(
    "loops that end early",
    """print(xs.map(_ * 2).filter(_ > 3).take(2))
      |print("${xs.map(_ * 2).exists(_ == 4)} ${xs.map(_ * 2).forall(_ < 4)} ${xs.map(_ * 2).find(_ > 7)} ${xs.filter(_ > 9).headOption}")
      |print((0 until 10).flatMap(x => 0 until x).map(_ + 1).takeWhile(_ < 3))
      |print((0 until 5).flatMap(x => List(x, x)).filter(_ % 2 == 0).take(3))
      |print("${xs.map(_ + 1).filter(_ > 3).contains(5)} ${xs.map(_ + 1).filter(_ > 3).indexOf(6)} ${xs.map(_ + 1).filter(_ > 3).dropWhile(_ < 6)}")"""
  )("Vector(4, 6)", "true false Some(8) None", "Vector(1, 1, 2, 1, 2)", "Vector(0, 0, 2)", "true Some(2) Vector(6, 7)")

  testBody(
    "kinds of collections",
    """print(List(3, 1, 2).map(_ * 2).filter(_ > 2).toList)
      |print(Set(1, 2, 3).map(_ / 2).map(_ + 1).toVector.sorted)
      |print(Map("a" -> 1, "b" -> 2).filter(p => p[1] > 1).map(p => (p[0], p[1] * 2)))
      |print((10 to 1 by -3).map(_ + 1).filter(_ % 2 == 0))
      |print((5 until 1).map(_ + 1).toVector.size + (5 until 1).map(_ + 1).filter(_ > 0).size)
      |print(MtVector(1, 2, 3).map(_ + 1).filter(_ > 2).toVector)
      |print(MtList(1, 2, 3).map(_ + 1).map(_ * 2).sum)
      |print(Array(1, 2, 3).map(_ + 1).map(_ * 2).toVector)
      |print(SortedMap("b" -> 2, "a" -> 1).toVector.map(_[1]).filter(_ > 0).map(_ * 3))"""
  )("List(6, 4)", "Vector(1, 2)", "Map(b -> 4)", "Vector(8, 2)", "0", "Vector(3, 4)", "18", "Vector(4, 6, 8)", "Vector(3, 6)")

  testBody(
    "texts, records and traits",
    """print(xs.map(x => "n$x").filter(_ != "n3").map(_ + "!").join(", "))
      |print(xs.map(x => (x, "v$x")).filter(p => p[0] > 4).toMap)
      |print(xs.map(x => Vector(x, x)).map(_.size).sum)
      |vl shapes: Vector[Shape] = Vector(Square(2.0), Box(1.0, 3.0))
      |print(shapes.map(_.area).filter(_ > 0.0).sum)
      |print(twice(xs, _ * 3))
      |print(twice(Vector("a", "b"), _ + "."))
      |print(xs.map(x => Counter(x)).map(c => c.next() + c.next()).sum)"""
  )("n1!, n2!, n4!, n5!, n6!", "Map(5 -> v5, 6 -> v6)", "12", "7.0", "Vector(9, 18, 27, 36, 45, 54)", "Vector(a.., b..)", "60")

  testBody(
    "other methods at the end",
    """vl large = xs.map(_ + 1).filter(_ > 2)
      |print("${xs.map(_ + 1).filter(_ > 2) == large} ${xs.map(_ + 1).filter(_ > 2).size} ${xs.map(_ + 1).filter(_ > 2).last}")
      |print("${xs.map(_ + 1).filter(_ > 2).groupBy(_ % 2)} ${xs.map(_ + 1).map(_ % 3).distinct}")
      |print(xs.map(_ + 1).filter(_ > 3).zip(xs.map(_ * 2)))
      |print("${xs.map(_ + 1).filter(_ > 1).zipWithIndex.map(p => p[0] * p[1]).sum} ${xs.filter(_ > 2).map(_ * 2).count(_ > 6)}")
      |print("${xs.map(_ + 1).filter(_ > 3).reduce(_ + _)} ${xs.map(_ + 1).filter(_ > 3).max} ${xs.map(-_).filter(_ < -1).sorted} ${xs.filter(_ > 2).map(_ + 1)[1]}")
      |print("${xs.map(_ + 1).filter(_ > 3).append(1)} ${xs.map(_ + 1).filter(_ > 3) + xs.take(1)} ${xs.map(_ + 1).filter(_ > 3).partition(_ > 5)}")
      |print(xs.map(x => xs.map(_ * x).filter(_ % 2 == 0).sum).filter(_ > 20).sum)
      |mt total = 0
      |for (x : xs.map(_ + 1).filter(_ % 2 == 0)) total += x
      |print(total)"""
  )(
    "true 5 7",
    "Map(1 -> Vector(3, 5, 7), 0 -> Vector(4, 6)) Vector(2, 0, 1)",
    "Vector((4, 2), (5, 4), (6, 6), (7, 8))",
    "85 3",
    "22 7 Vector(-6, -5, -4, -3, -2) 5",
    "Vector(4, 5, 6, 7, 1) Vector(4, 5, 6, 7, 1) (Vector(6, 7), Vector(4, 5))",
    "348",
    "12"
  )

  testBody(
    "steps in the middle",
    """vl k = 3
      |print(xs.map(_ * 2).take(4).map(_ + 1).filter(_ > 3))
      |print("${xs.filter(_ > 1).take(k).flatMap(x => List(x, x * 10)).take(5).sum} ${xs.map(_ + 1).take(-1).size} ${xs.map(_ + 1).take(0).map(_ + 1).headOption}")
      |print("${xs.map(_ + 1).drop(2).map(_ * 2)} ${xs.map(_ + 1).drop(-1).filter(_ > 6)} ${xs.map(_ + 1).drop(9).map(_ * 2)}")
      |print(xs.map(_ + 1).dropWhile(_ < 4).takeWhile(_ != 6).map(_ * 2))
      |print(xs.map(_ * 3).zipWithIndex.map(p => p[0] * p[1]))
      |print(xs.map(x => "n$x").zipWithIndex.filter(p => p[1] % 2 == 0).map(p => "${p[0]}:${p[1]}").join(" "))
      |print((0 until 1000).map(_ * 2).filter(_ % 3 == 0).take(3).toVector)
      |mt n = 2
      |print(xs.map(_ + 1).take(n).foldLeft({ n = 5; n }, (a, b) => a + b))
      |print(xs.map(x => seen(x)).take(2).map(_ + 1).sum)"""
  )(
    "Vector(5, 7, 9)",
    "59 0 None",
    "Vector(8, 10, 12, 14) Vector(7) Vector()",
    "Vector(8, 10)",
    "Vector(0, 6, 18, 36, 60, 90)",
    "n1:0 n3:2 n5:4",
    "Vector(0, 6, 12)",
    "10",
    "seen 1", "seen 2", "seen 3", "seen 4", "seen 5", "seen 6",
    "5"
  )

  testBody(
    "loops over chains",
    """for (x : xs.map(_ + 1).filter(_ % 2 == 0)) print(x)
      |mt offset = 1
      |for (x : xs.take(3).map(_ + offset).map(_ * 2)) { print(x); offset = 100 }
      |for (x : xs.take(2).map(x => seen(x)).map(_ * 2)) print("each $x")
      |mt pairs = ""
      |for (x : xs.filter(_ > 4).map(_ * 10), y : (0 until 5).map(_ + x).filter(_ % 2 == 1).take(1)) pairs += "$x-$y "
      |print(pairs)
      |vl places = Array(1, 2, 3)
      |for (x : (0 until 3).map(places[_])) places[2] = places[2] + x
      |print(places.toVector)
      |mt values = Vector(1, 2)
      |for (x : values.map(_ + 1).filter(_ > 0)) values = values.append(x)
      |print(values)
      |for ((name, i) : Vector("a", "b").map(_ + "!").zipWithIndex if i > 0) print("$name $i")
      |vl counter = Counter(0)
      |for (x : xs.map(_ => counter.next()).filter(_ < 3)) print("$x of ${counter.n}")"""
  )(
    "2", "4", "6", "4", "6", "8", "seen 1", "seen 2", "each 2", "each 4", "50-51 60-61 ",
    "Vector(1, 2, 9)", "Vector(1, 2, 2, 3)", "b! 1", "1 of 6", "2 of 6"
  )

  testBody(
    "lazy steps",
    """print(xs.lazy.map(x => seen(x)).filter(_ > 1).take(1).toVector)
      |vl steps = xs.lazy.map(x => seen(x) * 10).filter(_ > 10)
      |print(steps)
      |print("${steps.headOption} ${steps.isEmpty}")
      |for (x : steps.takeWhile(_ < 30)) print("each $x")
      |print("${Vector(1, 2, 0).lazy.map(12 / _).exists(_ == 6)} ${steps.take(0).size}")
      |vl grown = MtVector(1, 2)
      |vl later = grown.lazy.map(_ + 1)
      |grown.add(3)
      |print("${later.toVector} ${later == xs.lazy.take(2).map(_ + 1)}")"""
  )(
    "seen 1", "seen 2", "Vector(2)", "Lazy(...)", "seen 1", "seen 2", "seen 1", "seen 2", "Some(20) false",
    "seen 1", "seen 2", "each 20", "seen 3", "true 0", "Vector(2, 3) true"
  )

  testBody(
    "stored lazy steps",
    """vl steps = List(3, 1, 2).lazy.flatMap(x => 0 until x)
      |vl numbered = steps.zipWithIndex
      |print("${steps.toList} ${steps.drop(4).toVector} ${steps.dropWhile(_ < 2).toVector} ${steps.take(2).sum}")
      |print("${numbered.last} ${numbered.zip(steps).drop(4).toVector} ${steps.map(x => "n$x").join("-")}")
      |print("${steps.sorted} ${steps.max} ${steps.parallel.map(_ + 1)} ${steps.toSet.size}")
      |print("${Map("a" -> 1, "b" -> 2).lazy.filter(_[1] > 1).map(_[0]).toList} ${(5 to 1 by -2).lazy.toVector}")"""
  )(
    "List(0, 1, 2, 0, 0, 1) Vector(0, 1) Vector(2, 0, 0, 1) 1",
    "(1, 5) Vector(((0, 4), 0), ((1, 5), 1)) n0-n1-n2-n0-n0-n1",
    "Vector(0, 0, 0, 1, 1, 2) 2 Vector(1, 2, 3, 1, 1, 2) 3",
    "List(b) Vector(5, 3, 1)"
  )

  testBody(
    "lazy values without an end",
    """vl all = Lazy.iterate(1, x => x + 1)
      |print("${all.head} ${all.find(_ > 9)} ${all.exists(_ == 5)} ${all.contains(7)} ${all.indexOf(4)}")
      |print(all.filter(n => (2 until n).lazy.takeWhile(d => d * d <= n).forall(n % _ != 0)).drop(1).take(6).toVector)
      |print(Lazy.unfold((0, 1), s => if (s[0] > 20) None else Some((s[0], (s[1], s[0] + s[1])))).toVector)
      |vl counter = Counter(0)
      |print("${Lazy.repeat(() => counter.next()).drop(2).take(2).toVector} ${counter.n}")
      |print(Vector("a", "b").lazy.zip(all).toVector)"""
  )("1 Some(10) true true Some(3)", "Vector(2, 3, 5, 7, 11, 13)", "Vector(0, 1, 1, 2, 3, 5, 8, 13)", "Vector(3, 4) 4", "Vector((a, 1), (b, 2))")

  // If the compiler looked twice at what comes before each chain, this would take it 2^20 times as long.
  testBody("a long chain", "print(xs" + ".map(_ + 1).distinct" * 20 + ")")("Vector(21, 22, 23, 24, 25, 26)")

  test("steps that stop the program") {
    val start = "vl few = Vector(1, 2, 0, 4)\n"
    for
      (body, message) <- List(
        "few.map(12 / _).foreach(x => print(x))" -> "division by zero",
        "print(few.map(12 / _).exists(_ == 6))" -> "division by zero",
        "print(xs.map(few[_]).map(_ + 1).sum)" -> "there is no element 4, because the size is 4"
      )
      mode <- BuildMode.values
    do
      val outcome = run(program(start + body), mode)
      assertEquals((outcome.status, outcome.output), (1, ""), body)
      assert(outcome.errors.contains(message), outcome.errors)
  }

  test("the first failure is that of the first step") {
    val divide = "xs.map(x => 10 / (x - 2))"
    def last(body: String, mode: BuildMode) =
      val outcome = run(program(body), mode)
      (outcome.status, outcome.output, outcome.errors.linesIterator.next())
    // The index is wrong for the first element, and the division for the second one.
    val first = "vl few = Array(1)\n" -> "division by zero"
    for
      (chain, apart) <- List(
        s"print($divide.map(x => few[x]).sum)" -> s"vl a = $divide\nprint(a.map(x => few[x]).sum)",
        s"print($divide.map(x => few[x]).toVector)" -> s"vl a = $divide\nprint(a.map(x => few[x]).toVector)",
        s"print($divide.foldLeft(0, (a, b) => a + few[b]))" -> s"vl a = $divide\nprint(a.foldLeft(0, (a, b) => a + few[b]))",
        s"print($divide.filter(x => few[x] > 0).take(1))" -> s"vl a = $divide\nprint(a.filter(x => few[x] > 0).take(1))",
        s"print($divide.exists(x => few[x] > 0))" -> s"vl a = $divide\nprint(a.exists(x => few[x] > 0))",
        s"for (x : $divide.map(x => few[x])) print(x)" -> s"vl a = $divide\nfor (x : a.map(x => few[x])) print(x)"
      )
      mode <- BuildMode.values
    do
      val (found, expected) = (last(first._1 + chain, mode), last(first._1 + apart, mode))
      assert(found._3.endsWith(first._2), s"$chain, $mode: $found")
      // The code that is apart has a line more, which has the division.
      assertEquals(found.copy(_3 = ""), expected.copy(_3 = ""), s"$chain, $mode")
      assertEquals(found._3.split(":")(1), expected._3.split(":")(1), s"$chain, $mode")
    // With lazy steps, the first element goes all the way first.
    for mode <- BuildMode.values do
      assert(last(s"${first._1}print(${divide.replace("xs", "xs.lazy")}.map(x => few[x]).sum)", mode)._3.contains("there is no element -10"))
  }

  /** What the compiler decides about each method that comes after a step. */
  private def decisions(body: String, mode: BuildMode): List[Boolean] =
    val loaded = Loader.load("test.jez", program(body), Packages.none)
    val found = for
      checked <- loaded.files.flatMap(Typer.checkAll)
      decisions <- Lowering.decisions(checked, mode, loaded.sources)
    yield decisions
    found.fold(problems => fail(problems.toString), identity)

  test("what becomes one loop") {
    val start = "vl places = Array(1, 2, 3)\nvl counter = Counter(0)\n"
    def isJoined(chain: String, mode: BuildMode): Boolean =
      val found = decisions(s"$start$chain", mode)
      assert(found.nonEmpty, chain)
      found.last
    val calculating = List(
      "xs.map(_ + 1).sum", "xs.filter(_ > 1).size", "xs.map(x => \"$x\").join(\",\")", "xs.map(_ % 3).map(places[_]).sum",
      "xs.map(_ + counter.n).foldLeft(0, (a, b) => a + b)", "(0 until 9).flatMap(x => 0 until x).toVector", "xs.map(_.toDouble).filter(_ > 0.5).map(_ * 2.0)",
      "xs.filter(_ > 1).reduce(_ + _)", "xs.map(_ % 3).max", "xs.map(_ % 3).minOption", "xs.map(_ % 3).take(2).map(_ % 2)", "xs.filter(_ > 1).zipWithIndex.map(_[1])"
    )
    for chain <- calculating do assert(isJoined(s"print($chain)", BuildMode.Release), chain)
    for chain <- List("xs.filter(_ > 1).size", "xs.map(x => \"$x\").join(\",\")", "xs.map(_ % 3).max", "xs.map(_ + 1).size", "xs.map(_ + 1).toVector", "xs.map(_ + 1).filter(_ > 1)") do
      assert(isJoined(s"print($chain)", BuildMode.Development), chain)
    // Two steps that can stop the program stay apart, and so do a step and what comes at the end.
    for chain <- List("xs.map(places[_]).map(places[_])", "xs.map(places[_]).map(12 / _).sum", "xs.map(places[_]).foldLeft(0, (a, b) => a / b)"); mode <- BuildMode.values do
      assert(!isJoined(s"print($chain)", mode), s"$chain, $mode")
    // In a development build, '+' can stop the program, and that would come too late or not at all.
    for chain <- List("print(xs.map(_ + 1).sum)", "xs.map(_ + 1).foreach(x => print(x))", "print(xs.map(_ + 1).exists(_ == 3))", "print(xs.map(_ + 1).take(2).sum)", "for (x : xs.map(_ + 1)) print(x)") do
      assert(isJoined(chain, BuildMode.Release), chain)
      assert(!isJoined(chain, BuildMode.Development), chain)
    val noticed = List(
      "xs.map(x => seen(x)).foreach(x => print(x))", "print(xs.map(_ => counter.next()).map(_ + 1).sum)", "print(xs.map(places[_]).exists(_ == 1))",
      "print(xs.map(_ => Random.int(0 until 9)).filter(_ > 3))", "(0 until 3).map(i => places[i]).foreach(i => places[0] = i)"
    )
    for chain <- noticed; mode <- BuildMode.values do assert(!isJoined(chain, mode), s"$chain, $mode")
  }
