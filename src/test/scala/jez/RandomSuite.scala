package jez

import jez.lower.BuildMode

class RandomSuite extends ProgramChecks:

  private def program(body: String): String = s"import jez.random.Random\nfn main(): Unit = {\n$body\n}"

  private def testBody(name: String, body: String)(expected: String*)(using munit.Location): Unit =
    testProgram(name, program(body))(expected*)

  /** ChaCha8Rand, written after c2sp.org/chacha8rand without a thought for speed. */
  private def reference(seed: Array[Int]): Iterator[Long] =
    def quarter(s: Array[Int], a: Int, b: Int, c: Int, d: Int): Unit =
      def step(x: Int, y: Int, z: Int, turn: Int): Unit =
        s(x) += s(y)
        s(z) = Integer.rotateLeft(s(z) ^ s(x), turn)
      step(a, b, d, 16)
      step(c, d, b, 12)
      step(a, b, d, 8)
      step(c, d, b, 7)
    def block(key: Array[Int], counter: Int): Array[Int] =
      val s = Array(0x61707865, 0x3320646e, 0x79622d32, 0x6b206574) ++ key ++ Array(counter, 0, 0, 0)
      for _ <- 1 to 4 do
        for i <- 0 until 4 do quarter(s, i, 4 + i, 8 + i, 12 + i)
        for i <- 0 until 4 do quarter(s, i, 4 + (i + 1) % 4, 8 + (i + 2) % 4, 12 + (i + 3) % 4)
      for i <- 0 until 8 do s(4 + i) += key(i)
      s
    Iterator.unfold(seed) { key =>
      val words = (0 until 16).map(block(key, _)).grouped(4).flatMap(blocks => (0 until 16).flatMap(i => blocks.map(_(i)))).toArray
      Some((words.dropRight(8).grouped(2).map(pair => (pair(1).toLong << 32) | (pair(0) & 0xffffffffL)).toList, words.takeRight(8)))
    }.flatten

  test("the numbers are those of ChaCha8Rand") {
    val sample = "ABCDEFGHIJKLMNOPQRSTUVWXYZ123456".getBytes.grouped(4).map(b => b.reverse.foldLeft(0)((sum, byte) => (sum << 8) | byte)).toArray
    // The first numbers of the sample in the specification.
    assertEquals(reference(sample).take(4).toList, List(0xb773b6063d4616a5L, 0x1160af22a66abc3cL, 0x8c2599d9418d287cL, 0x7ee07e037edc5cd6L))
    val seeds = List(0L, 42L, -1L, 1234567890123456789L)
    val source = program(s"for (seed : List(${seeds.map(s => s"${s}L").mkString(", ")})) { vl r = Random(seed); for (i : 0 until 400) print(r.long()) }")
    val expected = seeds.flatMap(seed => reference(Array(seed.toInt, (seed >>> 32).toInt, 0, 0, 0, 0, 0, 0)).take(400).map(_.toString))
    for mode <- BuildMode.values do assertEquals(run(source, mode), Outcome(0, lines(expected), ""), mode)
  }

  // Programs can rely on what a seed gives, so this must never change.
  testBody(
    "what a seed gives",
    """vl r = Random(42)
      |print("${r.long()} ${r.int(1 to 6)} ${r.int(10 to 0 by -5)} ${r.double()} ${r.double(5, 6)} ${r.bool()} ${r.normal()}")
      |print(r.shuffled(1 to 10))
      |print(r.sample(List("a", "b", "c"), 2))
      |print(r.pick(Vector(1.5, 2.5)))""".stripMargin
  )(
    "-2704365565457256414 2 10 0.9066015510366493 5.778070278608752 true -0.4266504407878822",
    "Vector(1, 8, 7, 9, 10, 4, 5, 2, 6, 3)", "Vector(a, c)", "1.5"
  )

  testBody(
    "limits",
    """vl r = Random(1)
      |vl all = -2147483648 to 2147483647
      |vl wide = (0 until 1000).map(i => r.int(all))
      |print("${wide.exists(_ < -1000000000)} ${wide.exists(_ > 1000000000)} ${wide.distinct.size > 990}")
      |print("${r.int(5 to 5)} ${r.int(2147483647 to 2147483647)} ${r.int(3 until 4)}")
      |print((0 until 200).map(i => r.int(1 to 10 by 3)).toSet.toVector.sorted)
      |print((0 until 200).map(i => r.int(10 to 1 by -4)).toSet.toVector.sorted)
      |print((0 until 100).forall(i => !r.bool(0.0) && r.bool(1.0)))
      |print((0 until 1000).map(i => r.double(-2, 3)).forall(x => x >= -2.0 && x < 3.0))
      |vl next = 1.0000000000000002
      |print((0 until 100).forall(i => r.double(1.0, next) == 1.0))
      |vl huge = (0 until 100).map(i => r.double(-1.7e308, 1.7e308))
      |print("${huge.exists(_ < -1e307)} ${huge.exists(_ > 1e307)}")
      |print("${r.normal(3, 0)} ${r.shuffled(List[Int]())} ${r.sample(List(1), 0)} ${r.sample(Set(7), 1)}")
      |vl xs = Array("a", "b", "c", "d", "e")
      |vl mixed = r.shuffled(xs)
      |print("$xs ${mixed.sorted}")""".stripMargin
  )(
    "true true true", "5 2147483647 3", "Vector(1, 4, 7, 10)", "Vector(2, 6, 10)", "true", "true", "true", "true true",
    "3.0 Vector() Vector() Vector(7)", "Array(a, b, c, d, e) Vector(a, b, c, d, e)"
  )

  // The seed is fixed, so these results don't change. The limits are far outside of what chance gives.
  testBody(
    "every result is equally likely",
    """vl r = Random(7)
      |vl total = 120000
      |vl isEven = (xs: Vector[String], kinds: Int) => {
      |  vl counts = xs.groupBy(x => x).toVector.map((key, some) => some.size.toDouble)
      |  vl expected = total.toDouble / kinds.toDouble
      |  counts.size == kinds && counts.map(n => (n - expected) * (n - expected) / expected).sum < kinds.toDouble + 40.0
      |}
      |print(isEven((0 until total).toVector.map(i => r.int(1 to 6).toString), 6))
      |print(isEven((0 until total).toVector.map(i => r.double(0, 10).toLong.toString), 10))
      |print(isEven((0 until total).toVector.map(i => r.bool().toString), 2))
      |print(isEven((0 until total).toVector.map(i => r.pick(List(1, 2, 3)).toString), 3))
      |print(isEven((0 until total).toVector.map(i => r.shuffled(1 to 4).toString), 24))
      |print(isEven((0 until total).toVector.map(i => r.sample(1 to 5, 2).toString), 20))
      |// With 3 * 2^29 numbers, a simple remainder would make the lower half twice as likely.
      |print(isEven((0 until total).toVector.map(i => (r.int(0 until 1610612736) / 536870912).toString), 3))
      |vl normal = (0 until total).toVector.map(i => r.normal(10, 2))
      |vl mean = normal.sum / total.toDouble
      |vl spread = normal.map(x => (x - mean) * (x - mean)).sum / total.toDouble
      |print("${mean > 9.97 && mean < 10.03} ${spread > 3.9 && spread < 4.1}")
      |vl inside = normal.count(x => x > 8.0 && x < 12.0).toDouble / total.toDouble
      |print(inside > 0.677 && inside < 0.689)
      |print("${normal.count(x => x > 16.0) > 100} ${normal.count(x => x > 16.0) < 230}")""".stripMargin
  )("true", "true", "true", "true", "true", "true", "true", "true true", "true", "true true")

  test("the shared generator starts differently each time") {
    val source = program("print(\"${Random.long()} ${Random.int(1 to 6) < 7} ${Random.double() < 1.0} ${Random.normal(1, 0)} ${Random.shuffled(List(1, 1))} ${Random.sample(List(2), 1)} ${Random.pick(List(3))} ${Random.bool(1)}\")")
    val results = BuildMode.values.toList.map(run(source, _))
    for result <- results do
      assertEquals((result.status, result.errors), (0, ""))
      assert(result.output.endsWith(" true true 1.0 Vector(1, 1) Vector(2) 3 true\n"), result.output)
    assertEquals(results.map(_.output).distinct.size, results.size)
  }

  test("wrong use stops the program") {
    val programs = List(
      "int(1 to 0)" -> "'int' needs a range with at least one number",
      "double(1, 1)" -> "'double' needs a range, but got 1.0 to 1.0",
      "bool(1.5)" -> "a chance must be from 0 to 1, not 1.5",
      "normal(0, -1)" -> "a deviation must be at least 0, not -1.0",
      "pick(List[Int]())" -> "'pick' needs at least one element",
      "sample(1 to 3, 4)" -> "can't take a sample of 4 from 3",
      "sample(1 to 3, -1)" -> "can't take a sample of -1 from 3"
    )
    for (code, message) <- programs; receiver <- List("Random", "Random(1)") do
      val outcome = run(program(s"print($receiver.$code)"), BuildMode.Release)
      assertEquals((outcome.status, outcome.output, outcome.errors.linesIterator.next()), (1, "", s"test.jez:3:7: $message"), code)
  }

  test("a small sample is the start of a shuffle, like a large one") {
    val source = program(
      """|vl items = (0 until 1000).toVector
         |print((0 until 200).toVector.count(count => Random(count.toLong).sample(items, count) != Random(count.toLong).shuffled(items).take(count)))""".stripMargin
    )
    for mode <- BuildMode.values do assertEquals(run(source, mode), Outcome(0, "0\n", ""))
  }
