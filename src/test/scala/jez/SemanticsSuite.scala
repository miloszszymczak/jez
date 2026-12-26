package jez

import jez.lower.BuildMode

class SemanticsSuite extends ProgramChecks:
  testProgram(
    "a projected argument is evaluated before a later reassignment",
    """record R(x: Int)
      |record Box(inner: R, text: String)
      |fn first(a: R, b: Int): Int = a.x
      |fn nested(a: Box, b: Int): Int = a.inner.x
      |fn main(): Unit = {
      |  mt r = R(1)
      |  print(first(r, { r = R(2); 0 }))
      |  print(r.x)
      |  mt box = Box(R(3), "before")
      |  print(nested(box, { box = Box(R(4), "after"); 0 }))
      |  print(box.text)
      |}""".stripMargin
  )("1", "2", "3", "after")

  testMistakes(
    "a lazy factory cannot smuggle a mutable capture into a Future",
    """fn main(): Unit = {
      |  vl a = Array(3)
      |  vl l = Vector(1).lazy.map(i => a[0] + i)
      |  vl job = Future { l.sum }
      |  print(job.await())
      |}""".stripMargin
  )("test.jez:4:12: a Future can't use 'l', because the content of Array[Int] can change")

  testMistakes(
    "a Channel takes no lazy with a mutable capture",
    """fn main(): Unit = {
      |  vl a = Array(3)
      |  vl c = Channel[Lazy[Int]](1)
      |  c.send(Vector(1).lazy.map(i => a[0] + i))
      |}""".stripMargin
  )("test.jez:3:10: a Channel can't take Lazy[Int], because the content of Array[Int] can change")

  testMistakes(
    "a Shared gives back no lazy that reads its data later",
    """fn main(): Unit = {
      |  vl s = Shared(MtVector(1))
      |  vl l = s.use { v => Vector(1).lazy.map(i => v[0] + i) }
      |  print(l.sum)
      |}""".stripMargin
  )("test.jez:3:10: a 'use' of a Shared can't give back Lazy[Int], because the content of MtVector[Int] can change")

  testProgram(
    "lazy values without mutable captures go through Shared and channels",
    """fn main(): Unit = {
      |  vl n = 5
      |  vl s = Shared(Vector(1, 2))
      |  vl c = Channel[Lazy[Int]](1)
      |  vl job = Future { c.receive().map(l => l.sum) }
      |  c.send(s.use { v => v.lazy.map(i => n + i) })
      |  print(job.await())
      |}""".stripMargin
  )("Some(13)")

  testProgram(
    "lazy snapshots and immutable captures can cross threads",
    """fn main(): Unit = {
      |  vl a = Array(3)
      |  vl n = 1
      |  vl l = a.lazy.map(i => n + i)
      |  a[0] = 9
      |  vl job = Future { l.sum }
      |  print(job.await())
      |}""".stripMargin
  )("4")

  testProgram(
    "range size, indexing and lazy traversal agree across zero and at the limits",
    """fn main(): Unit = {
      |  vl r = -2000000000 to 2000000000 by 2000000000
      |  print((r.size, r[2], r.lazy.toVector, r.toVector))
      |  vl back = 2147483647 to -2147483648 by -2147483648
      |  print((back.size, back.lazy.toVector))
      |  vl a = -2L to 2L by 3L
      |  vl b = 2L until -2L by -3L
      |  print((a.size, a[1], b.size, b[1]))
      |  vl wide = 9223372036854775807L to -9223372036854775808L by -9223372036854775808L
      |  print((wide.size, wide.lazy.toVector))
      |  print((0L to 2147483646L).size)
      |  print((-2147483648 to 2147483647).lazy.take(2).toVector)
      |}""".stripMargin
  )(
    "(3, 2000000000, Vector(-2000000000, 0, 2000000000), Vector(-2000000000, 0, 2000000000))",
    "(2, Vector(2147483647, -1))", "(2, 1, 2, -1)", "(2, Vector(9223372036854775807, -1))",
    "2147483647", "Vector(-2147483648, -2147483647)"
  )

  test("an oversized range cannot report a wrapped size") {
    for mode <- BuildMode.values; range <- List("-2147483648 to 2147483647", "-9223372036854775808L to 9223372036854775807L") do
      val out = run(s"fn main(): Unit = print(($range).size)", mode)
      assertEquals(out.status, 1)
      assert(out.errors.contains("too many numbers"), out.errors)
  }

  test("ranges do what exact numbers do") {
    val random = scala.util.Random(26)
    for (name, suffix, low, high) <- List(("Int", "", BigInt(Int.MinValue), BigInt(Int.MaxValue)), ("Long", "L", BigInt(Long.MinValue), BigInt(Long.MaxValue))) do
      def fits(n: BigInt) = n >= low && n <= high
      def near(base: BigInt): BigInt = (base + random.nextInt(9) - 4).max(low).min(high)
      def any(): BigInt = near(List(low, high, BigInt(0), low / 2, high / 2, high / 3)(random.nextInt(6)))
      // Those with up to 40 numbers, with a step of any size.
      val cases = Iterator.continually {
        val (from, count, isWhole) = (any(), random.nextInt(40), random.nextBoolean())
        val by = List(any(), BigInt(random.nextInt(9) - 4), (high - low) / (count + 1) * (if random.nextBoolean() then 1 else -1))(random.nextInt(3)).max(low).min(high)
        val to = List(any(), near((from + by * count).max(low).min(high)))(random.nextInt(2))
        (from, to, by, isWhole)
      }.filter((from, to, by, _) => by != 0 && (to - from) / by < 40).take(300).toList
      def exact(from: BigInt, to: BigInt, by: BigInt, isWhole: Boolean): List[BigInt] =
        Iterator.iterate(from)(_ + by).takeWhile(n => if by > 0 then n < to || isWhole && n == to else n > to || isWhole && n == to).toList
      val expected = cases.map { one =>
        val all = exact.tupled(one)
        assert(all.forall(fits))
        s"${all.size} ${all.mkString("Vector(", ", ", ")")} true"
      }
      // The numbers come from the input, so that the compiler can't work anything out before.
      val source =
        s"""fn show(r: ${if name == "Int" then "Range" else "LongRange"}): Unit = {
           |  vl seen = MtVector[$name]()
           |  for (n : r) seen.add(n)
           |  vl all = r.toVector
           |  print("${"$"}{r.size} ${"$"}all ${"$"}{seen.toVector == all && r.lazy.toVector == all && r.map(n => n) == all && (0 until r.size).toVector.map(i => r[i]) == all}")
           |}
           |fn main(): Unit = for (row : 0 until ${cases.size}) {
           |  vl p = input().getOrElse("").split(" ").map(t => t.to$name.getOrElse(0$suffix))
           |  if (p[3] == 1$suffix) show(p[0] to p[1] by p[2]) else show(p[0] until p[1] by p[2])
           |}""".stripMargin
      val input = cases.map((from, to, by, isWhole) => s"$from $to $by ${if isWhole then 1 else 0}\n").mkString
      for mode <- BuildMode.values do
        val out = run(source, mode, input = input.getBytes)
        assertEquals(out.errors, "")
        for ((one, right), found) <- cases.zip(expected).zipAll(out.output.linesIterator.toList, ((BigInt(0), BigInt(0), BigInt(0), false), ""), "") do assertEquals(found, right, s"$name $one $mode")
  }

  testProgram(
    "NaN keys use reflexive equality through collections and records",
    """import jez.collections.BiMap
      |record Key(n: Double, pair: (Float, Half))
      |fn main(): Unit = {
      |  vl n = 0.0 / 0.0
      |  vl m = Map(n -> 1)
      |  print((n == n, m.get(-n), m == m, m.updated(-n, 2).size, m.removed(-n).size))
      |  print((Set(n, -n).size, SortedSet(n, -n).size, Set(0.0, -0.0).size))
      |  vl k = Key(n, (n.toFloat, n.toHalf))
      |  vl other = Key(-n, ((-n).toFloat, (-n).toHalf))
      |  print(Map(Vector(k) -> 7).get(Vector(other)))
      |  print(Set(List(n), List(-n)).size)
      |  print(BiMap.from(Vector(n -> 1, -n -> 1)).size)
      |  print(Map(Map(1 -> n) -> 8).get(Map(1 -> -n)))
      |}""".stripMargin
  )("(false, Some(1), true, 1, 0)", "(1, 1, 1)", "Some(7)", "1", "1", "Some(8)")

  testProgram(
    "NaN keys in grouping and joins",
    """record Left(k: Double, a: Int)
      |record Right(k: Double, b: Int)
      |fn main(): Unit = {
      |  vl n = 0.0 / 0.0
      |  vl left = Vector(Left(n, 1), Left(-n, 2), Left(0.0, 3), Left(-0.0, 4), Left(1.0, 5))
      |  print(left.groupBy(l => l.k).toVector.map(p => (p[1].size, p[1].map(l => l.a))).sorted(p => p[1][0]))
      |  print(left.map(l => l.k).distinct.size)
      |  vl lefts = left.toDataset
      |  vl rights = Dataset(Right(-n, 10), Right(0.0, 20), Right(7.0, 30))
      |  print(lefts.groupBy(k).agg(sum(a) as total).map(total).toVector.sorted)
      |  print(lefts.join(rights, _.k == _.k).map((a, b)).toVector.sorted(p => p[0]))
      |  print(lefts.leftJoin(rights, _.k == _.k).size)
      |}""".stripMargin
  )("Vector((2, Vector(1, 2)), (2, Vector(3, 4)), (1, Vector(5)))", "3", "Vector(3, 5, 7)", "Vector((1, 10), (2, 10), (3, 20), (4, 20))", "5")

  test("a text in another one, also with many repetitions") {
    val random = scala.util.Random(7)
    def text(letters: Int, size: Int) = List.fill(size)(('a' + random.nextInt(letters)).toChar).mkString
    val small = List.fill(400)((text(1 + random.nextInt(3), random.nextInt(60)), text(1 + random.nextInt(3), 1 + random.nextInt(6))))
    // Long enough for the steady way
    val large = List.tabulate(60) { i =>
      val part = "a" * (50 + i) + (if i % 2 == 0 then "b" else "ab" * 5)
      ("a" * 3000 + text(2, 2000) + (if i % 3 == 0 then "" else part) + "a" * 100, part)
    } ++ List(("ab" * 5000 + "abb", "ab" * 200 + "b"), ("a" * 20000, "a" * 9999 + "b"), ("é" * 9000 + "e", "é" * 500 + "e"))
    val cases = small ++ large
    val source =
      s"""fn main(): Unit = for (_ : 0 until ${cases.size}) {
         |  vl p = input().getOrElse("").split(" ")
         |  print("$${p[0].indexOf(p[1])} $${p[0].replace(p[1], "-").size}")
         |}""".stripMargin
    val expected = cases.map((text, part) => s"${if text.contains(part) then s"Some(${text.indexOf(part)})" else "None"} ${text.replace(part, "-").length}")
    for mode <- BuildMode.values do assertEquals(run(source, mode, input = cases.map((text, part) => s"$text $part\n").mkString.getBytes("UTF-8")), Outcome(0, lines(expected), ""), mode)
  }

  test("sorted maps and sets with the same content are equal, however they were made") {
    val source =
      """fn main(): Unit = for (n : List(0, 1, 15, 16, 17, 80, 81, 1000, 5000)) {
        |  vl straight = (0 until n).toVector.map(i => (i, "v$i")).toSortedMap
        |  mt slow = SortedMap[Int, String]()
        |  for (i : 0 until n) slow = slow.updated((n - 1 - i) * 7 % n, "")
        |  for (i : 0 until n) slow = slow.updated(i, "v$i")
        |  vl wrong = (0 until n).toVector.count(i => straight == slow.updated(i, "x"))
        |  vl moved = (0 until n).toVector.count(i => straight == slow.removed(i).updated(-1, "v$i"))
        |  print("${straight == slow} $wrong $moved ${straight == slow.updated(n, "")} ${straight.keys == slow.keys} ${straight.keys == slow.updated(n, "").keys}")
        |}""".stripMargin
    for mode <- BuildMode.values do assertEquals(run(source, mode), Outcome(0, "true 0 0 false true false\n" * 9, ""), mode)
  }

  test("a value of a map changes in place, also if the map changes meanwhile") {
    val source =
      """fn change(m: MtMap[String, Int], what: Int): Int = {
        |  if (what == 1) m.remove("a")
        |  if (what == 2) { m.remove("a"); m["z"] = 5 }
        |  if (what == 3) for (i : 0 until 1000) m["k$i"] = i
        |  if (what == 4) m.clear()
        |  10
        |}
        |fn key(): String = { print("key"); "a" }
        |fn main(): Unit = {
        |  for (what : 0 until 5) {
        |    vl m = MtMap("a" -> 1, "b" -> 2, "c" -> 3)
        |    m["a"] += change(m, what)
        |    print("${m["a"]} ${m.size} ${m.get("b")} ${m.get("c")} ${m.get("z")}")
        |  }
        |  vl texts = MtMap("a" -> "x")
        |  texts[key()] += "y"
        |  vl kept = texts.toMap
        |  texts["a"] += "z"
        |  print("$texts $kept")
        |  vl numbers = MtMap(1 -> 1)
        |  numbers[2] += 1
        |}""".stripMargin
    val expected = List("11 3 Some(2) Some(3) None", "11 3 Some(2) Some(3) None", "11 4 Some(2) Some(3) Some(5)", "11 1003 Some(2) Some(3) None", "11 1 None None None", "key", "MtMap(a -> xyz) Map(a -> xy)")
    for mode <- BuildMode.values do
      val outcome = run(source, mode)
      assertEquals((outcome.status, outcome.output), (1, lines(expected)), mode)
      assertEquals(outcome.errors.linesIterator.next(), "test.jez:21:3: there is no key '2'")
  }
