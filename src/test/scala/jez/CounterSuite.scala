package jez

import scala.collection.mutable

import jez.lower.BuildMode

class CounterSuite extends ProgramChecks:

  private def program(body: String): String = s"import jez.collections.Counter\nfn main(): Unit = {\n$body\n}"

  private def testBody(name: String, body: String)(expected: String*)(using munit.Location): Unit =
    testProgram(name, program(body))(expected*)

  testBody(
    "count values",
    """vl words = Counter.from("the cat and the dog and the bird".split(" "))
      |print("${words["the"]} ${words["cat"]} ${words["fish"]}")
      |print("${words.size} ${words.total} ${words.contains("dog")} ${words.contains("fish")} ${words.isEmpty}")
      |print("${words.mostCommon(2)} ${words.mostCommon(0)} ${words.mostCommon(-1)} ${words.mostCommon(9).size}")
      |print("${words.keys == Set("the", "cat", "and", "dog", "bird")} ${words.toMap["and"]}")
      |vl none = Counter[Int]()
      |print("$none ${none.isEmpty} ${none.total} ${none.mostCommon(3)} ${none[1]}")""".stripMargin
  )(
    "3 1 0",
    "5 8 true false false",
    "Vector((the, 3), (and, 2)) Vector() Vector() 5",
    "true 2",
    "Counter() true 0 Vector() 0"
  )

  testBody(
    "differences at the limits",
    """vl least = Counter[Int]().add(1, -2147483648)
      |print("${least - least} ${least - Counter[Int]()} ${Counter[Int]().add(1, -1) - least} ${Counter[Int]().add(1, -1).add(2, 5) - least.add(3)}")
      |print(least - Counter[Int]().add(1, -2147483647))""".stripMargin
  )("Counter() Counter(1 -> -2147483648) Counter(1 -> 2147483647) Counter(1 -> 2147483647, 2 -> 5, 3 -> -1)", "Counter(1 -> -1)")

  test("a difference that is too big stops a development build, and wraps around in a release build") {
    for (text, wrapped) <- List("Counter[Int]() - least" -> "Counter(1 -> -2147483648)", "least - Counter[Int]().add(1)" -> "Counter(1 -> 2147483647)") do
      val source = program(s"vl least = Counter[Int]().add(1, -2147483648)\nprint($text)")
      val checked = run(source, BuildMode.Development)
      assertEquals((checked.status, checked.output), (1, ""), text)
      assertEquals(run(source, BuildMode.Release).output, s"$wrapped\n", text)
  }

  testBody(
    "add and remove",
    """vl stock = Counter[String]().add("apple")
      |print(stock.add("apple", -2))
      |print(stock.add("apple", -1))
      |print(stock.add("pear", 0))
      |print(stock.add("apple", times = 4).add("pear").removed("apple").removed("plum"))
      |print(stock)""".stripMargin
  )("Counter(apple -> -1)", "Counter()", "Counter(apple -> 1)", "Counter(pear -> 1)", "Counter(apple -> 1)")

  testBody(
    "combine two counters",
    """vl a = Counter[Char]().add('x', 2).add('y')
      |vl b = Counter[Char]().add('x', 3).add('z', -1)
      |for (c : List(a + b, a - b, b - a, a.union(b), a.intersect(b), b.union(a), b.intersect(a)))
      |  print("${c['x']} ${c['y']} ${c['z']} ${c.size}")
      |print("${(a + a)['x']} ${a - a} ${a.union(a) == a} ${a.intersect(a) == a}")
      |mt c = a
      |c += c
      |c -= a
      |print("${c == a} $a")""".stripMargin
  )(
    "5 1 -1 3", "-1 1 1 3", "1 -1 -1 3", "3 1 0 2", "2 0 -1 2", "3 1 0 2", "2 0 -1 2",
    "4 Counter() true true", "true Counter(x -> 2, y -> 1)"
  )

  testBody(
    "use it as a collection",
    """vl c = Counter.from(List(1, 1, 1, 2, 3, 3))
      |mt sum = 0
      |for ((value, count) : c) sum += value * count
      |print("$sum ${c.map((value, count) => value * count)} ${c.exists((value, count) => count == 2)}")
      |print("${c.filter((value, count) => count > 1).add(1)} ${c.partition(_[1] == 1)}")
      |print("${c == Counter.from(Vector(3, 2, 1, 3, 1, 1))} ${c == c.add(2)} ${Set(c, Counter.from(Set(5)), c).size}")
      |for ((value, count) : c) printch("$value:$count ")
      |print()""".stripMargin
  )(
    "11 Vector(3, 2, 6) true",
    "Counter(1 -> 4, 3 -> 2) (Counter(2 -> 1), Counter(1 -> 3, 3 -> 2))",
    "true false 2",
    "1:3 2:1 3:2 "
  )

  test("a count that is too big stops a development build") {
    val programs = List(
      "Counter[Int]().add(7, 2147483647).add(7)",
      "Counter[Int]() - Counter[Int]().add(7, -2147483647).add(7, -1)",
      "Counter[Int]().add(7, 2147483647).add(8).total"
    )
    for code <- programs do
      val outcome = run(program(s"print($code)"), BuildMode.Development)
      assertEquals((outcome.status, outcome.output), (1, ""), code)
      assert(outcome.errors.startsWith("test.jez:3:") && outcome.errors.contains("the result doesn't fit in Int"), outcome.errors)
  }

  // The program keeps three counters and changes them step by step. Every other
  // version that it made on the way must stay as it was.
  test("random operations, compared with a map in Scala") {
    val random = scala.util.Random(1)
    type Counts = Map[Int, Int]
    def merged(a: Counts, b: Counts)(f: (Int, Int) => Int): Counts =
      (a.keySet ++ b.keySet).map(key => key -> f(a.getOrElse(key, 0), b.getOrElse(key, 0))).filter(_._2 != 0).toMap
    val now = mutable.ArrayBuffer.fill[Counts](3)(Map.empty)
    val versions = mutable.ArrayBuffer.empty[Counts]
    val steps = (1 to 600).toList.map { _ =>
      val (target, a, b) = (random.nextInt(3), random.nextInt(3), random.nextInt(3))
      val (value, times) = (random.nextInt(40), random.nextInt(9) - 4)
      val (code, result) = random.nextInt(12) match
        case 0 => s"c$a + c$b" -> merged(now(a), now(b))(_ + _)
        case 1 => s"c$a - c$b" -> merged(now(a), now(b))(_ - _)
        case 2 => s"c$a.union(c$b)" -> merged(now(a), now(b))(_ max _)
        case 3 => s"c$a.intersect(c$b)" -> merged(now(a), now(b))(_ min _)
        case 4 => s"c$a.removed($value)" -> (now(a) - value)
        case 5 => s"c$a.filter((value, count) => value < 35 && count < 50 && count > -50)" -> now(a).filter((value, count) => value < 35 && count.abs < 50)
        case _ => s"c$a.add($value, $times)" -> merged(now(a), Map(value -> times))(_ + _)
      now(target) = result
      versions += result
      s"c$target = $code\nversions.add(c$target)"
    }
    // Several functions, because a very long one takes long to compile.
    val parts = steps.grouped(50).toList.zipWithIndex.map { (some, index) =>
      s"""fn part$index(start: Vector[Counter[Int]], versions: MtVector[Counter[Int]]): Vector[Counter[Int]] = {
         |mt c0 = start[0]
         |mt c1 = start[1]
         |mt c2 = start[2]
         |${some.mkString("\n")}
         |Vector(c0, c1, c2)
         |}""".stripMargin
    }
    val source =
      s"""import jez.collections.Counter
         |${parts.mkString("\n")}
         |fn main(): Unit = {
         |mt state = Vector(Counter[Int](), Counter[Int](), Counter[Int]())
         |vl versions = MtVector[Counter[Int]]()
         |${parts.indices.map(index => s"state = part$index(state, versions)").mkString("\n")}
         |for (c : versions) print("$${c.size} $${c.total} $${c.toVector.sorted(x => x)}")
         |}""".stripMargin
    val expected = versions.toList.map { counts =>
      s"${counts.size} ${counts.values.sum} ${counts.toList.sorted.map((value, count) => s"($value, $count)").mkString("Vector(", ", ", ")")}"
    }
    for mode <- BuildMode.values do assertEquals(run(source, mode), Outcome(0, lines(expected), ""), mode)
  }

  test("the most common values, for few and for many of them") {
    val random = scala.util.Random(3)
    // Many counts are equal or below 0, and a removed value that comes back is the last one.
    val changes = List.fill(3000)((random.nextInt(700), random.nextInt(9) - 4))
    val counts = mutable.ArrayBuffer.empty[(Int, Int)]
    for (value, times) <- changes do
      counts.indexWhere(_._1 == value) match
        case -1 => if times != 0 then counts += value -> times
        case at =>
          val sum = counts(at)._2 + times
          if sum != 0 then counts(at) = value -> sum
          else
            // The last entry moves to the free place.
            counts(at) = counts.last
            counts.dropRightInPlace(1)
    val sizes = List(1, 2, 3, 10, counts.size / 16, counts.size / 16 + 1, counts.size, counts.size + 5)
    val source = program(
      s"""mt counter = Counter[Int]()
         |for (_ : 0 until ${changes.size}) {
         |  vl p = input().getOrElse("").split(" ").map(_.toInt.getOrElse(0))
         |  counter = counter.add(p[0], p[1])
         |}
         |for (k : List(${sizes.mkString(", ")})) print(counter.mostCommon(k).map((v, n) => "$$v:$$n").join(" "))
         |vl edges = Counter[Int]().add(1, -2147483648).add(2, 2147483647).add(3, -1) + Counter.from(10 until 60)
         |print(edges.mostCommon(2))""".stripMargin
    )
    val expected = sizes.map(k => counts.sortBy(-_._2).take(k).map((v, n) => s"$v:$n").mkString(" ")) :+ "Vector((2, 2147483647), (10, 1))"
    for mode <- BuildMode.values do
      assertEquals(run(source, mode, input = changes.map((value, times) => s"$value $times\n").mkString.getBytes), Outcome(0, lines(expected), ""), mode)
  }
