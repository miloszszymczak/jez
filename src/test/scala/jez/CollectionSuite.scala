package jez

import jez.lower.BuildMode

/** Runs programs with collections, optional values, tuples, slices, and the methods of strings and characters. */
class CollectionSuite extends ProgramChecks:

  /** The code becomes the body of `main`, next to a few types. */
  private def program(body: String): String =
    s"""record Person(name: String, age: Int)
       |record Version(major: Int, minor: Int) extends Ordered[Version] {
       |  fn compare(other: Version): Int = if (major != other.major) major - other.major else minor - other.minor
       |}
       |class Box(mt value: Int)
       |fn main(): Unit = {
       |$body
       |}""".stripMargin

  private def testBody(name: String, body: String)(expected: String*)(using munit.Location): Unit =
    testProgram(name, program(body))(expected*)

  /** Both kinds of build must stop with this message, for code in one line. */
  private def testStop(body: String)(message: String)(using munit.Location): Unit =
    test(s"stop: $body") {
      for mode <- BuildMode.values do
        val outcome = run(program(body), mode)
        assertEquals((outcome.status, outcome.errors.linesIterator.next()), (1, s"test.jez:7:$message"), mode)
    }

  testBody(
    "methods with a function",
    """vl xs = Vector(3, 1, 2)
      |vl offset = 10
      |print("${xs.map(_ + offset)} ${xs.map(x => "n$x")} ${xs.flatMap(x => List(x, x))} ${xs.filter(_ > 1)}")
      |xs.foreach(printch)
      |print()
      |print("${xs.foldLeft("") { (text, x) => text + x.toString }} ${xs.reduce(_ + _)}")
      |print("${xs.exists(_ == 2)} ${xs.forall(_ > 1)} ${xs.count(_ > 1)} ${xs.find(_ < 3)} ${xs.find(_ > 5)}")
      |print("${xs.takeWhile(_ != 2)} ${xs.dropWhile(_ != 1)} ${xs.partition(_ > 1)}")
      |vl groups = List("one", "two", "three", "four").groupBy(_.size)
      |print("${groups[3]} ${groups[5]} ${groups[4]} ${groups.size}")""".stripMargin
  )(
    "Vector(13, 11, 12) Vector(n3, n1, n2) Vector(3, 3, 1, 1, 2, 2) Vector(3, 2)",
    "312",
    "312 6",
    "true false 2 Some(1) None",
    "Vector(3, 1) Vector(1, 2) (Vector(3, 2), Vector(1))",
    "List(one, two) List(three) List(four) 3"
  )

  testBody(
    "methods without a function",
    """vl xs = List(3, 1, 2, 1)
      |print("${xs.contains(5)} ${xs.indexOf(1)} ${xs.indexOf(9)} ${xs.isEmpty} ${xs.nonEmpty} ${xs.size}")
      |print("${xs.head} ${xs.last} ${xs.tail} ${xs.take(2)} ${xs.drop(2)} ${xs.take(9)} ${xs.drop(9)} ${xs.take(-1)} ${xs.drop(-1)}")
      |print("${xs.reversed} ${xs.distinct} ${xs.sum} ${xs.min} ${xs.max} ${List(0.5, 2).sum}")
      |vl none: List[Int] = Nil
      |print("$none ${none.headOption} ${none.minOption} ${none.maxOption} ${none.sum} ${xs.headOption} ${xs.minOption} ${xs.maxOption}")
      |print("${xs.zip(Array("a", "b"))} ${xs.zipWithIndex}")
      |print("${xs.join} ${xs.join(", ")} ${none.join("-")}|")
      |print("${xs.updated(0, 9)} ${xs.updated(-1, 9)} ${xs.append(4)} ${xs + Vector(7, 8)} $xs")
      |print("${xs.toVector} ${xs.toArray} ${xs.toSet.size} ${xs.map(x => (x, x * x)).toMap[3]} ${(1 to 3).toList}")""".stripMargin
  )(
    "false Some(1) None false true 4",
    "3 1 List(1, 2, 1) List(3, 1) List(2, 1) List(3, 1, 2, 1) List() List() List(3, 1, 2, 1)",
    "List(1, 2, 1, 3) List(3, 1, 2) 7 1 3 2.5",
    "List() None None None 0 Some(3) Some(1) Some(3)",
    "List((3, a), (1, b)) List((3, 0), (1, 1), (2, 2), (1, 3))",
    "3121 3, 1, 2, 1 |",
    "List(9, 1, 2, 1) List(3, 1, 2, 9) List(3, 1, 2, 1, 4) List(3, 1, 2, 1, 7, 8) List(3, 1, 2, 1)",
    "Vector(3, 1, 2, 1) Array(3, 1, 2, 1) 3 9 List(1, 2, 3)"
  )

  // All values are worked out before the text is written.
  testProgram(
    "show the latest content of a collection in a string",
    """fn change(ages: MtMap[String, Int], seen: MtSet[Int], list: MtList[Int], queue: MtPriorityQueue[Int]): Int = {
      |  ages["Ann"] = 31
      |  seen.remove(1)
      |  list.add(3)
      |  queue.removeHead()
      |}
      |fn main(): Unit = {
      |  vl xs = MtVector(1, 2, 3)
      |  print("$xs ${xs.removeAt(0)} $xs")
      |  vl text = "${xs.size} $xs ${xs.removeAt(0)} ${xs.size}"
      |  xs.add(4)
      |  print(text)
      |  vl ages = MtMap("Ann" -> 30)
      |  vl seen = MtSet(1)
      |  vl list = MtList(1, 2)
      |  vl queue = MtPriorityQueue[Int]()
      |  queue.add(5)
      |  print("$ages $seen $list $queue ${change(ages, seen, list, queue)}")
      |}""".stripMargin
  )(
    "MtVector(2, 3) 1 MtVector(2, 3)",
    "2 MtVector(3) 2 1",
    "MtMap(Ann -> 31) MtSet() MtList(1, 2, 3) MtPriorityQueue() 5"
  )

  testBody(
    "use a priority queue",
    """vl people = MtPriorityQueue[Person](_.age)
      |for (person : List(Person("Ann", 30), Person("Bob", 20), Person("Cid", 40), Person("Dan", 10))) people.add(person)
      |print("${people.size} ${people.head.name} ${people.removeHead().name} ${people.removeHead().name} ${people.removeHead().name}")
      |print(people)
      |print("${people.removeHeadOption()} ${people.removeHeadOption()} ${people.headOption} ${people.isEmpty}")
      |vl largest = MtPriorityQueue[Int](reverse = true)
      |(1 to 5).foreach(n => largest.add(n))
      |print("${largest.head} ${largest.sum} ${largest.map(_ * 2).sorted} ${largest.contains(3)} ${largest.toVector.sorted}")
      |for (n : largest) if (n < 5) largest.removeHead()
      |print(largest)
      |vl versions: MtPriorityQueue[Version] = MtPriorityQueue()
      |versions.add(Version(2, 1))
      |versions.add(Version(1, 9))
      |print(versions.head)
      |versions.clear()
      |print(versions)
      |vl equal = MtPriorityQueue[String](_.size)
      |for (i : 10 until 100) equal.add("$i")
      |equal.add("a")
      |equal.add("abc")
      |print("${equal.removeHead()} ${equal.removeHead().size} ${equal.size}")""".stripMargin
  )(
    "4 Dan Dan Bob Ann",
    "MtPriorityQueue(Person(Cid, 40))",
    "Some(Person(Cid, 40)) None None true",
    "5 15 Vector(2, 4, 6, 8, 10) true Vector(1, 2, 3, 4, 5)",
    "MtPriorityQueue(1)",
    "Version(1, 9)",
    "MtPriorityQueue()",
    "a 2 90"
  )

  // Each queue goes through random changes together with a sorted vector.
  testProgram(
    "keep a priority queue in order",
    """record Item(name: String, level: Int)
      |fn different(range: Int, reverse: Bool, steps: Int, growing: Int): Int = {
      |  vl queue = MtPriorityQueue[Item](_.level, reverse = reverse)
      |  vl plain = MtPriorityQueue[Int](reverse = reverse)
      |  mt sorted = Vector[Int]()
      |  mt next = 7L
      |  mt result = 0
      |  for (step : 0 until steps) {
      |    next = next * 48271L % 2147483647L
      |    vl choice = (next / 7L % 100L).toInt
      |    vl level = (next / 1000L % range.toLong).toInt
      |    if (choice < growing) {
      |      queue.add(Item("item $step", level))
      |      plain.add(level)
      |      sorted = sorted.append(level).sorted(reverse = reverse)
      |    }
      |    else if (sorted.nonEmpty) {
      |      if (choice % 3 == 0 && (queue.head.level != sorted.head || plain.head != sorted.head)) result += 1
      |      vl item = queue.removeHead()
      |      if (item.level != sorted.head || !item.name.startsWith("item ") || plain.removeHead() != sorted.head) result += 1
      |      sorted = sorted.drop(1)
      |    }
      |    if (queue.size != sorted.size) result += 1
      |  }
      |  if (plain.toVector.sorted(reverse = reverse) != sorted) result += 1
      |  while (sorted.nonEmpty) {
      |    if (queue.removeHead().level != sorted.head || plain.removeHeadOption() != Some(sorted.head)) result += 1
      |    sorted = sorted.drop(1)
      |  }
      |  if (queue.nonEmpty || plain.headOption != None) result += 1
      |  queue.add(Item("last", 1))
      |  queue.clear()
      |  if (queue.size != 0) result += 1
      |  result
      |}
      |
      |fn main(): Unit = {
      |  for (range : Vector(1, 2, 20, 1000000), reverse : Vector(false, true), growing : Vector(48, 60, 90)) {
      |    vl found = different(range, reverse, 2000, growing)
      |    if (found > 0) print("$range $reverse $growing: $found")
      |  }
      |  print("done")
      |}""".stripMargin
  )("done")

  testStop("MtPriorityQueue[Int]().head")("1: 'head' needs at least one element")
  testStop("MtPriorityQueue[Int]().removeHead()")("1: 'removeHead' needs at least one element")

  testBody(
    "sort",
    """vl people = List(Person("Ann", 30), Person("Bob", 20), Person("Cid", 30), Person("Dan", 20))
      |print(people.sorted(_.age).map(_.name))
      |print(people.sorted(_.age, reverse = true).map(_.name))
      |print(people.sorted(_.age).reversed.map(_.name))
      |print(people.sorted(_.age, reverse = true).reversed.map(_.name))
      |print(people.sorted(p => (p.age, p.name), reverse = true).map(_.name))
      |vl versions = Vector(Version(2, 1), Version(1, 9), Version(2, 0))
      |print("${versions.sorted} ${versions.max} ${versions[0] > versions[2]}")
      |print("${Array(2, 3, 1).sorted(reverse = true)} ${Array("b", "a").sorted} ${List(2, 3, 1).sorted.reversed}")
      |vl many = Array.tabulate(1000) { i => i * 7919 % 1009 }
      |vl sorted = many.sorted
      |print("${(1 until 1000).forall(i => sorted[i - 1] <= sorted[i])} ${sorted.sum == many.sum}")
      |vl pairs = many.zipWithIndex.map(p => (p[0] % 10, p[1]))
      |vl twoSteps = { vl once = pairs.sorted(_[0]); once.reversed }
      |print("${pairs.sorted(_[0]).reversed == twoSteps} ${pairs.sorted(_[0]) == pairs.sorted}")
      |vl notNumber = 0.0 / 0.0
      |print(List(2.5, notNumber, 1.5).sorted)""".stripMargin
  )(
    "List(Bob, Dan, Ann, Cid)",
    "List(Ann, Cid, Bob, Dan)",
    "List(Cid, Ann, Dan, Bob)",
    "List(Dan, Bob, Cid, Ann)",
    "List(Cid, Ann, Dan, Bob)",
    "Vector(Version(1, 9), Version(2, 0), Version(2, 1)) Version(2, 1) true",
    "Array(3, 2, 1) Array(a, b) List(3, 2, 1)",
    "true true",
    "true true",
    "List(1.5, 2.5, NaN)"
  )

  // Sorting by a pair compares whole texts, while texts alone are sorted by 8 bytes at once.
  testProgram(
    "sort texts of all kinds",
    """import jez.random.Random
      |fn wrong(xs: Vector[String]): Int = {
      |  vl things = xs.zipWithIndex
      |  vl up = things.sorted(p => (p[0], 0))
      |  vl down = things.sorted(p => (p[0], 0), reverse = true)
      |  mt result = 0
      |  if (things.sorted(_[0]) != up) result += 1
      |  if (things.sorted(_[0], reverse = true) != down) result += 1
      |  if (things.sorted(_[0]).reversed != up.reversed) result += 1
      |  if (things.sorted(_[0], reverse = true).reversed != down.reversed) result += 1
      |  if (xs.sorted != up.map(_[0])) result += 1
      |  if (xs.sorted(reverse = true) != down.map(_[0])) result += 1
      |  if (xs.toSortedSet.toVector != up.map(_[0]).distinct) result += 1
      |  if (xs.toDataset.sorted.toVector != up.map(_[0])) result += 1
      |  if (xs.toDataset.sorted(reverse = true).toVector != down.map(_[0])) result += 1
      |  if (things.toDataset.sorted(_[0]).toVector != up) result += 1
      |  if (things.toDataset.sorted(desc(_[0])).toVector != down) result += 1
      |  result
      |}
      |
      |fn text(r: Random, letters: Vector[String], size: Int): String = {
      |  mt result = ""
      |  for (_ : 0 until r.int(0 to size)) result += r.pick(letters)
      |  result
      |}
      |
      |fn main(): Unit = {
      |  vl r = Random(7)
      |  vl long = (0 until 130).map(_ => "aaaaaaaa").join("")
      |  for (size : List(0, 1, 2, 7, 8, 15, 16, 17, 40, 300, 12000)) {
      |    vl all = (0 until size).toVector
      |    vl kinds = List(
      |      all.map(_ => text(r, Vector("a", "b"), 3)),
      |      all.map(_ => text(r, Vector("a", "b"), 20)),
      |      all.map(_ => text(r, Vector("a", "\u0000"), 18)),
      |      all.map(_ => text(r, Vector("z", "ż", "🐢", "~", "\u007F"), 9)),
      |      all.map(_ => "https://example.org/" + text(r, Vector("1", "2", "3"), 12)),
      |      all.map(_ => "same text"),
      |      all.map(_ => "same start of 16" + r.pick(Vector("", "x", "\u0000"))),
      |      all.map(i => "${(i * 7919 % 12007) + 100000}"),
      |      all.map(i => "${100000 + i}"),
      |      all.map(i => "${100000 - i}"),
      |      // Whole parts, which one thread sorts, start with the same 8 bytes.
      |      all.map(i => "group ${9 - i / 3000} " + text(r, Vector("x", "y"), 12)),
      |      all.map(i => "group ${9 - i % 4} " + text(r, Vector("x", "y"), 12))
      |    )
      |    for ((kind, i) : kinds.zipWithIndex) if (wrong(kind) > 0) print("$size, $i: ${wrong(kind)}")
      |  }
      |  // Each 8 bytes set only a few texts apart from the others.
      |  vl deep = (0 until 2600).toVector.map(i => long[:8 * (i * 7 % 130)] + r.pick(Vector("", "b", "a")))
      |  print(wrong(deep))
      |}""".stripMargin
  )("0")

  testProgram(
    "sort numbers with few or many bits that differ",
    """import jez.random.Random
      |fn wrong[T: Ordered](xs: Vector[T]): Int = {
      |  vl up = xs.zipWithIndex.sorted(p => (p[0], 0))
      |  vl down = xs.zipWithIndex.sorted(p => (p[0], 0), reverse = true)
      |  mt result = 0
      |  if (xs.zipWithIndex.sorted(_[0]) != up) result += 1
      |  if (xs.zipWithIndex.sorted(_[0], reverse = true) != down) result += 1
      |  if (xs.zipWithIndex.toDataset.sorted(_[0]).toVector != up) result += 1
      |  if (xs.zipWithIndex.toDataset.sorted(desc(_[0])).toVector != down) result += 1
      |  if (xs.sorted != up.map(_[0])) result += 1
      |  if (xs.sorted(reverse = true) != down.map(_[0])) result += 1
      |  result
      |}
      |
      |fn main(): Unit = {
      |  vl r = Random(9)
      |  vl least = -9223372036854775807L - 1L
      |  mt result = 0
      |  for (size : List(2, 30, 200, 12000)) {
      |    vl longs = (0 until size).toVector.map(_ => r.long())
      |    result += wrong(longs) + wrong(longs.map(_ >> 20)) + wrong(longs.map(n => n >> 40 << 40)) + wrong(longs.map(n => (n & 1L) + 5L))
      |    result += wrong(longs.map(n => if (n % 3L == 0L) least else if (n % 3L == 1L) 9223372036854775807L else n))
      |    result += wrong(longs.map(n => n & 0xFFFF | 1L << 62)) + wrong(longs.map(n => (n >> 63) * 1000L))
      |    result += wrong(longs.map(n => (n & 255L).toByte)) + wrong(longs.map(n => (n & 0xFFFFFFFFL).toUInt)) + wrong(longs.map(n => (n >> 56).toSByte))
      |    result += wrong(longs.map(n => (n >> 32).toInt)) + wrong(longs.map(n => (n >> 50).toDouble)) + wrong(longs.map(_ => r.normal().toFloat))
      |  }
      |  print(result)
      |}""".stripMargin
  )("0")

  // Sorting by a pair compares elements, while numbers alone are sorted by their bits. Both must give the same.
  testProgram(
    "sort numbers of all kinds",
    """fn different[T: Ordered](xs: Vector[T]): Int = {
      |  vl things = xs.zipWithIndex.map(p => (p[0], "n${p[1]}"))
      |  vl up = things.sorted(p => (p[0], 0))
      |  vl down = things.sorted(p => (p[0], 0), reverse = true)
      |  mt result = 0
      |  if ("${things.sorted(_[0])}" != "$up") result += 1
      |  if ("${things.sorted(_[0], reverse = true)}" != "$down") result += 1
      |  if ("${things.sorted(_[0]).reversed}" != "${up.reversed}") result += 1
      |  if ("${things.sorted(_[0], reverse = true).reversed}" != "${down.reversed}") result += 1
      |  if ("${xs.sorted}" != "${up.map(_[0])}") result += 1
      |  if ("${xs.sorted(reverse = true)}" != "${down.map(_[0])}") result += 1
      |  if ("${xs.sorted.reversed}" != "${up.map(_[0]).reversed}") result += 1
      |  if ("${xs.sorted(reverse = true).reversed}" != "${down.map(_[0]).reversed}") result += 1
      |  result
      |}
      |
      |fn main(): Unit = {
      |  mt numbers = Vector(0, -1, 2147483647, -2147483647 - 1)
      |  mt next = 1L
      |  for (_ : 0 until 700) {
      |    next = next * 48271L % 2147483647L
      |    numbers = numbers.append(next.toInt - 1073741824)
      |  }
      |  for (size : Vector(0, 1, 2, 11, 47, 48, 49, 95, 96, 97, 700)) {
      |    vl some = numbers.take(size)
      |    vl longs = some.map(n => n.toLong * 4000000000L)
      |    vl doubles = some.map(n => if (n % 5 == 0) -0.0 else if (n % 7 == 0) 0.0 else if (n % 11 == 0) 0.0 / 0.0 else if (n % 13 == 0) n.toDouble / 0.0 else n.toDouble / 1000.0)
      |    vl counts = Vector(different(some), different(some.map(_ % 10)), different(some.map(_ % 300)), different(longs), different(doubles), different(doubles.map(_.toFloat)), different(some.map(n => (n & 1023).toChar)))
      |    if (counts.sum > 0) print("$size: $counts")
      |  }
      |  print("${numbers.sorted.take(2)} ${numbers.sorted[-1]}")
      |  vl grown = MtVector[String]()
      |  for (i : 0 until 20000) grown.add("$i")
      |  print("${(0 until 20000).forall(i => grown[i] == i.toString)}")
      |}""".stripMargin
  )("Vector(-2147483648, -1073693553) 2147483647", "true")

  testBody(
    "indexes from the end and slices",
    """vl xs = Vector(0, 1, 2, 3, 4)
      |print("${xs[-1]} ${xs[1:4]} ${xs[:3]} ${xs[2:]} ${xs[::2]} ${xs[::-1]} ${xs[-2:]} ${xs[:-1]} ${xs[3:1]} ${xs[3:0:-1]} ${xs[:]}")
      |print("${xs[2:99]} ${xs[-99:2]} ${xs[99::-2]} ${List(1, 2, 3)[1:]} ${Array(1, 2, 3)[-2]} ${List(1, 2, 3)[-3]} ${(0 to 10)[2:4]}")
      |vl text = "Zażółć"
      |print("${text[0]} ${text[-1]} ${text[1:4]} ${text[::-1]} ${text[::2]} ${text[10:]}|")
      |vl changing = Array(1, 2, 3)
      |changing[-1] = 9
      |changing[-3] += 5
      |print("$changing ${(1 to 9 by 2)[-1]}")""".stripMargin
  )(
    "4 Vector(1, 2, 3) Vector(0, 1, 2) Vector(2, 3, 4) Vector(0, 2, 4) Vector(4, 3, 2, 1, 0) Vector(3, 4) Vector(0, 1, 2, 3) Vector() Vector(3, 2, 1) Vector(0, 1, 2, 3, 4)",
    "Vector(2, 3, 4) Vector(0, 1) Vector(4, 2, 0) List(2, 3) 2 1 Vector(2, 3)",
    "Z ć ażó ćłóżaZ Zżł |",
    "Array(6, 2, 9) 9"
  )

  testBody(
    "maps and sets",
    """vl ages = Map("Ann" -> 31)
      |vl older = ages.updated("Ann", 32).updated("Bob", 25)
      |print("$ages ${older["Ann"]} ${older.size} ${older.get("Bob")} ${older.get("Eve")} ${older.contains("Eve")}")
      |print("${older.removed("Ann")} ${older.removed("Eve") == older} ${older == Map("Bob" -> 25, "Ann" -> 32)} ${older == ages}")
      |for ((name, age) : ages) print("$name is $age")
      |print("${ages.map { case (name, age) => (name.size, age) }} ${ages.map(_[1])} ${ages.filter { case (_, age) => age > 40 }}")
      |vl ids = Set(1, 2, 2)
      |print("${ids.size} ${ids.append(7).contains(7)} ${ids.contains(7)} ${ids.removed(1)} ${ids == Set(2, 1)} ${(ids + List(3, 4)).size} ${ids.sum}")
      |vl boxes = Set(Box(1), Box(1))
      |print("${boxes.size} ${Set((1, "a"), (1, "a"), (2, "a")).size} ${Set(0.0, -0.0).size} ${Set(Set(1, 2), Set(2, 1)).size}")
      |vl nested = Map(List(1, 2) -> Map(1 -> "x"))
      |print("$nested ${nested[List(1, 2)][1]}")""".stripMargin
  )(
    "Map(Ann -> 31) 32 2 Some(25) None false",
    "Map(Bob -> 25) true true false",
    "Ann is 31",
    "Map(3 -> 31) Vector(31) Map()",
    "2 true false Set(2) true 4 3",
    "2 2 1 1",
    "Map(List(1, 2) -> Map(1 -> x)) x"
  )

  testBody(
    "collections that change",
    """vl xs = MtVector(1, 2, 3)
      |vl same = xs
      |xs.add(4)
      |xs.insert(0, 0)
      |xs.insert(5, 9)
      |xs.insert(-1, 8)
      |xs.remove(2)
      |xs.remove(77)
      |print("$same ${xs.removeAt(-1)} ${xs.removeAt(0)}")
      |xs[0] = 7
      |xs[-1] += 5
      |vl bigger = xs.append(5)
      |print("$xs $bigger ${xs.size} ${xs == same} ${xs[1:]}")
      |xs.clear()
      |print(xs)
      |vl list = MtList(1, 2, 3)
      |list.add(4)
      |list.insert(0, 0)
      |list.insert(2, 5)
      |list.insert(6, 6)
      |list.remove(3)
      |list[1] = 50
      |print("${list.removeAt(0)} ${list.removeAt(-1)} $list ${list.map(_ + 1)} ${list[-1]} ${list.last}")
      |list.add(8)
      |list.clear()
      |list.add(9)
      |print(list)
      |vl words = MtMap[String, Int]()
      |for (word : "a b a c a".split(" ")) words[word] = (words.get(word) match { case Some(n) => n; case None => 0 }) + 1
      |words["a"] += 10
      |words.remove("b")
      |print("${words["a"]} ${words.contains("b")} ${words.size}")
      |vl seen = MtSet(1)
      |seen.add(2)
      |seen.add(2)
      |seen.remove(1)
      |print("$seen ${seen.append(3).size}")
      |seen.clear()
      |print(seen)""".stripMargin
  )(
    "MtVector(1, 3, 4, 8) 9 0",
    "MtVector(7, 3, 4, 13) MtVector(7, 3, 4, 13, 5) 4 true MtVector(3, 4, 13)",
    "MtVector()",
    "0 6 MtList(50, 5, 2, 4) MtList(51, 6, 3, 5) 4 4",
    "MtList(9)",
    "13 false 2",
    "MtSet(2) 2",
    "MtSet()"
  )

  testBody(
    "compare the elements of sets",
    """vl a = Set(1, 2, 3)
      |vl b = MtSet(3, 4)
      |print("${a.intersect(b)} ${b.intersect(a)} ${a.intersect(List(2, 2, 9))} ${a.intersect(Nil)}")
      |print("${a.diff(b)} ${b.diff(a)} ${a.diff(a)} ${a.diff(1 to 2)} $a $b")
      |print("${a.isSubsetOf(1 to 5)} ${a.isSubsetOf(b)} ${Set(3).isSubsetOf(b)} ${b.isSubsetOf(List(3, 4, 4))} ${Set[Int]().isSubsetOf(b)}")
      |print(a.isSubsetOf(List(1, 1, 2)))""".stripMargin
  )("Set(3) MtSet(3) Set(2) Set()", "Set(1, 2) MtSet(4) Set() Set(3) Set(1, 2, 3) MtSet(3, 4)", "true false true true true", "false")

  testBody(
    "change a collection while going through it",
    """vl xs = MtVector("a", "b")
      |for (x : xs) if (xs.size < 5) xs.add(x + "!")
      |print(xs)
      |for (x : xs) { xs.clear(); print(x) }
      |vl list = MtList("a", "b", "c")
      |for (x : list) { list.remove(x); printch(x) }
      |print(list)
      |vl table = MtMap("a" -> "x")
      |for ((k, v) : table) { table.remove(k); table["$k$v"] = v; if (table.contains("axxx")) table.clear(); print("$k$v") }""".stripMargin
  )("MtVector(a, b, a!, b!, a!!)", "a", "abcMtList()", "ax")

  testBody(
    "large tables",
    """vl squares = MtMap[Int, Long]()
      |for (i : 0 until 20000) squares[i * 7] = i.toLong * i.toLong
      |for (i : 0 until 20000 by 3) squares.remove(i * 7)
      |print("${squares.size} ${squares.contains(21)} ${squares[7]} ${squares[139993]}")
      |print((0 until 20000).forall(i => squares.contains(i * 7) == (i % 3 != 0)))
      |mt all = Set[String]()
      |for (i : 0 until 3000) all = all.append("key ${i % 1000}")
      |vl before = all
      |all = all.removed("key 5")
      |print("${all.size} ${before.size} ${all.contains("key 999")} ${all.contains("key 5")} ${before.contains("key 5")}")""".stripMargin
  )("13333 false 1 399960001", "true", "999 1000 true false true")

  // An array with a place for every possible key says what the maps must hold.
  testBody(
    "add and remove many keys",
    """for (range : List(10, 200, 5000)) {
      |  vl expected = Array.fill(range, -1)
      |  vl numbers = MtMap[Int, Int]()
      |  vl texts = MtMap[String, Int]()
      |  mt next = 1L
      |  mt wrong = 0
      |  for (i : 0 until 60000) {
      |    next = (next * 1103515245 + 12345) % 2147483648L
      |    vl number = next.toInt
      |    vl key = (number >>> 8) % range
      |    // Most keys are added for a while, and then most are removed.
      |    if ((number >>> 4) % 8 < (if (i / 10000 % 2 == 0) 6 else 2)) {
      |      expected[key] = i
      |      numbers[key] = i
      |      texts["key $key"] = i
      |    } else {
      |      expected[key] = -1
      |      numbers.remove(key)
      |      texts.remove("key $key")
      |    }
      |    vl other = (number >>> 12) % range
      |    vl found = expected[other]
      |    vl wanted = if (found < 0) None else Some(found)
      |    if (numbers.get(other) != wanted || texts.get("key $other") != wanted) wrong += 1
      |  }
      |  vl left = expected.count(_ >= 0)
      |  print("$wrong ${numbers.size == left} ${texts.size == left} ${numbers.forall(pair => expected[pair[0]] == pair[1])}")
      |}""".stripMargin
  )("0 true true true", "0 true true true", "0 true true true")

  testBody(
    "optional values and tuples",
    """vl some: Int+ = Some(5)
      |vl none: Int+ = None
      |print("$some $none ${some == Some(5)} ${some == none}")
      |vl (n, name) = (1, "one")
      |vl pair = name -> n
      |print("$pair ${pair[0]} ${pair == ("one", 1)} ${("a", 2, 'c')}")
      |pair match {
      |  case ("two", _) => print("two")
      |  case (text, 1)  => print("$text is one")
      |  case _          => print("other")
      |}
      |vl xs = 1 :: 2 :: Nil
      |xs match {
      |  case first :: second :: Nil => print("$first $second")
      |  case _                      => print("other")
      |}
      |print("${0 :: xs} ${xs == List(1, 2)}")""".stripMargin
  )("Some(5) None true false", "(one, 1) one true (a, 2, c)", "one is one", "1 2", "List(0, 1, 2) true")

  testBody(
    "ranges",
    """vl days = 1 to 7
      |print("$days ${10 to 0 by -5} ${5 until 5} ${days == (1 until 8)} ${(1 to 5 by 3) == (1 to 4 by 3)} ${days.size} ${days.contains(8)}")
      |print("${days.map(_ * 2)} ${days.sum} ${days.reversed.take(2)} ${days.last}")
      |print("${for (i : 1 to 3) yield i * i} ${for (i : 1 to 4 if i % 2 == 0) yield i.toString}")""".stripMargin
  )(
    "Range(1, 2, 3, 4, 5, 6, 7) Range(10, 5, 0) Range() true true 7 false",
    "Vector(2, 4, 6, 8, 10, 12, 14) 28 Vector(7, 6) 7",
    "Vector(1, 4, 9) Vector(2, 4)"
  )

  testBody(
    "strings",
    """print(" a,b,,c ".trim.split(","))
      |print("${"żółw".toUpperCase} ${"ŁÓDŹ".toLowerCase} ${"straße".toUpperCase}")
      |print("${"żabcabc".indexOf("ca")} ${"abc".indexOf("x")} ${"aXbX".replace("X", "--")} ${"ab".replace("", "-")} ${"aaa".replace("aa", "b")}")
      |print("${"abc".startsWith("ab")} ${"abc".endsWith("ab")} ${"abc".contains("bc")} ${"abc".contains("")} ${"a".startsWith("abc")}")
      |print("${"łąka".take(2)} ${"łąka".drop(2)} ${"łąka".reversed} ${"".isEmpty} ${"a".nonEmpty} ${"a, b".split(", ")} ${"żó".split("")}")
      |print("${"42".toInt} ${"-2147483648".toInt} ${"2147483648".toInt} ${"4x".toInt} ${"".toInt} ${"-".toInt} ${"2147483648".toLong}")
      |print("${"1.5e3".toDouble} ${"-7".toDouble} ${".".toDouble} ${"1e".toDouble} ${"NaN".toDouble} ${" 1".toDouble}")
      |print("${for (c : "abc" if c != 'b') yield c.toUpper} ${for (c : "ab") yield c.toInt}")""".stripMargin
  )(
    "Vector(a, b, , c)",
    "ŻÓŁW łódź STRAßE",
    "Some(3) None a--b-- -a-b- ba",
    "true false true true false",
    "łą ka akął true true Vector(a, b) Vector(ż, ó)",
    "Some(42) Some(-2147483648) None None None None Some(2147483648)",
    "Some(1500.0) Some(-7.0) None None Some(NaN) None",
    "AC Vector(97, 98)"
  )

  testBody(
    "characters",
    """print("${'a'.toInt} ${65.toChar} ${128512.toChar} ${'7'.isDigit} ${'x'.isDigit} ${'ł'.isLetter} ${'-'.isLetter} ${' '.isWhitespace}")
      |print("${'ł'.toUpper} ${'Q'.toLower} ${'ß'.toUpper} ${'Ω'.toLower} ${'7'.toUpper}")""".stripMargin
  )("97 A 😀 true false true false true", "Ł q ß ω 7")

  // Values that another name still uses must not change
  testBody(
    "old versions stay the same",
    """mt xs = Vector[String]()
      |for (i : 0 until 5) xs = xs.append("$i")
      |vl old = xs
      |xs = xs.append("new").updated(0, "first")
      |xs = xs + old
      |print("$old $xs")
      |vl array = Array("a", "b")
      |vl vector = array.toVector
      |vl changing = MtVector("c")
      |vl copy = changing.toArray
      |array[0] = "z"
      |changing[0] = "z"
      |print("$vector $copy")
      |vl parts = List("x").partition(_ == "y")
      |print(parts)""".stripMargin
  )(
    "Vector(0, 1, 2, 3, 4) Vector(first, 1, 2, 3, 4, new, 0, 1, 2, 3, 4)",
    "Vector(a, b) Array(c)",
    "(List(), List(x))"
  )

  testStop("vl xs: List[Int] = Nil; print(xs.head)")("31: 'head' needs at least one element")
  testStop("vl xs = Vector(1); print(xs[1])")("26: there is no element 1, because the size is 1")
  testStop("vl xs = List(1, 2); print(xs[-3])")("27: there is no element -3, because the size is 2")
  testStop("vl xs = MtVector(1); xs[5] = 1")("22: there is no element 5, because the size is 1")
  testStop("vl xs = MtVector(1); xs.removeAt(5)")("22: there is no element 5, because the size is 1")
  testStop("vl ages = Map(\"Ann\" -> 1); print(ages[\"Eve\"])")("34: there is no key 'Eve'")
  testStop("vl xs: Array[Int] = Array(); print(xs.max)")("36: 'max' needs at least one element")
  testStop("vl xs = List(1); print(xs[::0])")("24: the step of a slice can't be 0")
  testStop("print(List(1).updated(1, 2))")("7: there is no element 1, because the size is 1")
  testStop("print((-1).toChar)")("7: there is no character with the number -1")

  test("stop: a sum that doesn't fit, in a development build") {
    val outcome = run(program("print(List(2147483647, 1).sum)"), BuildMode.Development)
    assertEquals((outcome.status, outcome.errors.linesIterator.next()), (1, "test.jez:7:7: the result doesn't fit in Int"))
  }
