package jez

import jez.lower.BuildMode

/** Sorting by several keys and grouping have faster ways for some types. They must give the same as the general ones. */
class DatasetKeysSuite extends WorkerChecks:

  private val sorting =
    """record Row(id: Int, small: Int, long: Long, large: ULong, price: Double, float: Float, letter: Char, short: String, long_text: String, odd: String, cents: Decimal, byte: Byte)
      |fn row(i: Int, n: Int): Row = {
      |  vl m = ((i.toLong * 2654435761L) >>> 5 & 1048575L).toInt
      |  vl prices = Vector(0.0, -0.0, 1.5, -1.5, 0.0 / 0.0, 1.0 / 0.0, -1.0 / 0.0, 1e-300, 0.1)
      |  vl longs = Vector(0L, -1L, 9223372036854775807L, -9223372036854775807L - 1L, 77L)
      |  vl odds = Vector("", "\u0000", "a", "a\u0000", "a\u0000\u0000", "a\u0000b", "ż", "żó", "😀", "b")
      |  vl larges: Vector[ULong] = Vector(0, 18446744073709551615, 9223372036854775808, 5)
      |  Row(i, m % 7 - 3, longs[m % 5], larges[m % 4], prices[m % 9], (m % 5).toFloat / 3, "azż語"[m % 4], "shop ${m % 11}", "a long text with number ${m % 6} and more ${m % 5}", odds[m % 10], Decimal(m % 4), (m % 200).toByte)
      |}
      |fn check(name: String, sorted: Dataset[Row], other: Dataset[Row]): Unit = {
      |  vl (left, right) = (sorted.map(id).toVector, other.map(id).toVector)
      |  if (left != right) print("$name differs for ${left.size} rows")
      |}
      |fn checkAll(n: Int, down: Bool): Unit = {
      |  vl rows = (0 until n).map(row(_, n)).toDataset
      |  check("short", rows.sorted(short), rows.top(n, short))
      |  check("desc short", rows.sorted(desc(short)), rows.top(n, desc(short)))
      |  check("odd", rows.sorted(odd), rows.top(n, odd))
      |  check("desc odd", rows.sorted(desc(odd)), rows.top(n, desc(odd)))
      |  check("long text", rows.sorted(long_text), rows.top(n, long_text))
      |  check("two numbers", rows.sorted(small, desc(byte)), rows.top(n, small, desc(byte)))
      |  check("two longs", rows.sorted(long, large), rows.top(n, long, large))
      |  check("long, then text", rows.sorted(desc(long), short), rows.top(n, desc(long), short))
      |  check("decimals", rows.sorted(price, desc(float), small), rows.top(n, price, desc(float), small))
      |  check("price and texts", rows.sorted(desc(price), short, odd), rows.top(n, desc(price), short, odd))
      |  check("texts", rows.sorted(short, desc(odd), small), rows.top(n, short, desc(odd), small))
      |  check("many", rows.sorted(letter, small, desc(short), byte, long), rows.top(n, letter, small, desc(short), byte, long))
      |  check("long text and more", rows.sorted(small, long_text, desc(id)), rows.top(n, small, long_text, desc(id)))
      |  check("Decimal later", rows.sorted(short, cents, small), rows.top(n, short, cents, small))
      |  check("Decimal first", rows.sorted(cents, short), rows.top(n, cents, short))
      |  check("one value", rows.sorted(x => (1, "same")), rows)
      |  if (down) {
      |    check("reversed", rows.sorted(short, desc(small), reverse = down), rows.top(n, desc(short), small))
      |    check("reversed texts", rows.sorted(odd, reverse = down), rows.top(n, desc(odd)))
      |  }
      |  else check("not reversed", rows.sorted(short, desc(small), reverse = down), rows.top(n, short, desc(small)))
      |}
      |""".stripMargin

  private val grouping =
    """record Row(id: Int, key: Int, shop: String, price: Double, day: Int, big: Long)
      |fn check(name: String, all: Dataset[(Int, Int, Double, Int, Int, String, String, Long, Double)], exact: Dataset[(Int, Int, Double, Int, Int, String, String, Long)]): Unit = {
      |  vl left = all.map(x => (x[0], x[1], "${x[2]}", x[3], x[4], x[5], x[6], x[7])).toVector
      |  vl right = exact.map(x => (x[0], x[1], "${x[2]}", x[3], x[4], x[5], x[6], x[7])).toVector
      |  if (left != right) print("$name differs") else print("$name ${right.size} ${right[0]}")
      |}
      |// The sum of decimal numbers keeps the first one from merging the groups of threads.
      |fn checkAll(name: String, rows: Dataset[Row]): Unit = {
      |  check(name, rows.groupBy(key).agg(key, count(), min(price), max(day), first(id), last(shop), min(shop), sum(big), sum(price)), rows.groupBy(key).agg(key, count(), min(price), max(day), first(id), last(shop), min(shop), sum(big)))
      |  print(rows.groupBy(shop).agg(shop, count()).toVector == rows.groupBy(shop).agg(shop, count(), sum(price)).map(x => (x[0], x[1])).toVector)
      |  print(rows.agg(count(), first(id), last(id), min(shop), max(big)))
      |}
      |fn row(i: Int, key: Int): Row = {
      |  vl prices = Vector(0.5, 0.0, -0.0, 0.0 / 0.0, 7.25)
      |  Row(i, key, "shop ${i % 97 * 31 % 97}", prices[i % 5], i * 13 % 365, i.toLong * 1000003L)
      |}
      |""".stripMargin

  private val groups = grouping +
    """fn main(): Unit = {
      |  checkAll("few", (0 until 300000).map(i => row(i, i * 31 % 10)).toDataset)
      |  checkAll("one is common", (0 until 300000).map(i => row(i, if (i % 10 < 9) 7 else i * 31 % 5000)).toDataset)
      |  // The first rows have few groups, and others have too many to merge.
      |  checkAll("many later", (0 until 300000).map(i => row(i, if (i < 100000) i % 3 else i)).toDataset)
      |  checkAll("sorted", (0 until 300000).map(i => row(i, i / 1000)).toDataset.filter(day != 5))
      |}""".stripMargin

  /** `raced` is a smaller program for the search for races, which takes longer. */
  private def testSame(name: String, program: String, raced: String)(check: String => Unit)(using munit.Location): Unit =
    test(name) {
      for mode <- BuildMode.values do
        val outcomes = runWith(program, mode, List(1, 2, 8))
        assertEquals((outcomes.head.status, outcomes.head.errors), (0, ""), mode)
        check(outcomes.head.output)
        for outcome <- outcomes.tail do assertEquals(outcome, outcomes.head, mode)
    }
    test(s"$name has no races") {
      val outcomes = runWith(raced, BuildMode.Release, List(1, 4), List("-fsanitize=thread"))
      assertEquals(outcomes.last, outcomes.head)
      assertEquals(outcomes.head.errors, "")
    }

  testSame(
    "several keys",
    sorting + "fn main(): Unit = {\n  for (n : Vector(0, 1, 2, 255, 256, 3000)) { checkAll(n, true); checkAll(n, false) }\n  checkAll(12000, true)\n  print(\"done\")\n}",
    sorting.replaceAll("(?s)fn checkAll.*", "") +
      """fn main(): Unit = {
        |  vl rows = (0 until 12000).map(row(_, 12000)).toDataset
        |  check("texts", rows.sorted(short, desc(odd), small), rows.top(12000, short, desc(odd), small))
        |  check("long text and more", rows.sorted(small, long_text, desc(id)), rows.top(12000, small, long_text, desc(id)))
        |  check("short", rows.sorted(short), rows.top(12000, short))
        |}""".stripMargin
  )(assertEquals(_, "done\n"))

  testSame(
    "groups of several threads",
    groups,
    groups
  ) { output =>
    assert(!output.contains("differs") && !output.contains("false"), output)
    assertEquals(output.linesIterator.length, 12)
  }

  testProgram(
    "a sum that is too large for a moment",
    """fn main(): Unit = {
      |  vl rows = (0 until 200000).toDataset.map(i => (i % 2, if (i < 100000) 20000 else -20000))
      |  print(rows.groupBy(x => x[0]).agg(max(x => x[1]), sum(x => x[1] / 2)).toVector)
      |}""".stripMargin
  )("Vector((20000, 0), (20000, 0))")
