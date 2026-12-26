package jez

import jez.lower.BuildMode

/** Runs programs with arrays, strings, characters, ranges and `for`. */
class SequenceSuite extends ProgramChecks:

  /** The code becomes the body of `main`. */
  private def testBody(name: String, body: String)(expected: String*)(using munit.Location): Unit =
    testProgram(name, s"fn main(): Unit = {\n$body\n}")(expected*)

  /** Both kinds of build must stop with this message. */
  private def testStop(name: String, body: String)(message: String)(using munit.Location): Unit =
    test(name) {
      for mode <- BuildMode.values do
        val outcome = run(s"fn main(): Unit = {\n$body\n}", mode)
        assertEquals((outcome.status, outcome.errors.linesIterator.next()), (1, s"test.jez:$message"), mode)
    }

  // Arrays

  testBody(
    "read and change arrays",
    """vl xs = Array(1, 2, 3)
      |vl same = xs
      |xs[0] = 5
      |xs[1] += 10
      |print("$same ${same.size} ${xs[xs.size - 1]}")
      |vl none: Array[String] = Array()
      |print("$none ${none.size}")
      |vl longs: Array[Long] = Array(1, 2)
      |longs[1] = 5000000000
      |print(longs)
      |print(Array(1, 2.5))
      |vl flags = Array.fill(3, false)
      |flags[1] = true
      |print(flags)""".stripMargin
  )("Array(5, 12, 3) 3 3", "Array() 0", "Array(1, 5000000000)", "Array(1.0, 2.5)", "Array(false, true, false)")

  testBody(
    "create arrays by size",
    """print(Array.fill(3, "x"))
      |print(Array.fill(-1, 0))
      |print(Array.tabulate(5) { i => i * i })
      |vl half = (i: Int) => i / 2
      |print(Array.tabulate(4, half))
      |vl grid = Array.fill(2, Array.fill(2, 0))
      |grid[1][0] = 7
      |print(grid)
      |mt n = 0
      |print(Array.fill(3, { n += 1; n }))
      |vl wide = Array.fill[Long](size = 2, value = 1)
      |print(wide)
      |vl adders = Array.tabulate(3) { i => (x: Int) => x + i }
      |print(adders[2](40))""".stripMargin
  )("Array(x, x, x)", "Array()", "Array(0, 1, 4, 9, 16)", "Array(0, 0, 1, 1)", "Array(Array(0, 0), Array(7, 0))", "Array(1, 2, 3)", "Array(1, 1)", "42")

  testProgram(
    "patterns that cover all lengths",
    """fn count(v: Vector[Int]): Int = v match {
      |  case Vector() => 0
      |  case Vector(x, rest*) => 1 + count(rest)
      |}
      |fn ends(a: Array[Bool]): String = a match {
      |  case Array() | Array(_) => "short"
      |  case Array(true, _, _*) => "true"
      |  case Array(false, others*) => "false and ${others.size}"
      |}
      |fn both(a: List[Int], b: MtVector[Int+]): Int = (a, b) match {
      |  case (List(), MtVector()) => 0
      |  case (List(x, _*), MtVector()) => x
      |  case (_, MtVector(Some(y), _*)) => y
      |  case (_, MtVector(None, rest*)) => rest.size
      |}
      |fn main(): Unit = {
      |  print(count(Vector(4, 5, 6)))
      |  print("${ends(Array(true))} ${ends(Array(true, false))} ${ends(Array(false, true, true))}")
      |  print("${both(List(), MtVector())} ${both(List(3), MtVector())} ${both(List(), MtVector(Some(7)))} ${both(List(1), MtVector(None, None))}")
      |}""".stripMargin
  )("3", "short true false and 2", "0 3 7 1")

  testBody(
    "compare arrays by content",
    """vl xs = Array("a", "b")
      |print("${xs == Array("a", "b")} ${xs == Array("a")} ${xs != Array("a", "c")} ${xs == xs}")
      |print(Array(Array(1), Array()) == Array(Array(1), Array()))""".stripMargin
  )("true false true true", "true")

  testProgram(
    "keep data in arrays",
    """record Person(name: String, tags: Array[String])
      |trait Shape { fn area: Double }
      |record Square(side: Double) extends Shape { fn area: Double = side * side }
      |class Circle(mt r: Double) extends Shape { fn area: Double = 3 * r * r }
      |class Tree(vl children: Array[Tree]) {
      |  fn count: Int = {
      |    mt result = 1
      |    for (child : children) result += child.count
      |    result
      |  }
      |}
      |class Stack[T](mt items: Array[T]) {
      |  fn swap(i: Int, j: Int): Unit = {
      |    vl old = items[i]
      |    items[i] = items[j]
      |    items[j] = old
      |  }
      |  fn replace(other: Array[T]): T = {
      |    vl first = items[0]
      |    items = other
      |    first
      |  }
      |}
      |fn change(p: Person): Unit = p.tags[0] = p.tags[0] + "!"
      |fn first[T](xs: Array[T]): T = xs[0]
      |fn main(): Unit = {
      |  vl ann = Person("Ann", Array("x", "y"))
      |  change(ann)
      |  print(ann)
      |  vl people = Array(ann, ann.copy(name = "Bob"))
      |  people[0] = people[1]
      |  print(first(people).name + people[0].tags[1])
      |  vl shapes: Array[Shape] = Array(Square(1), Circle(2))
      |  mt total = 0.0
      |  for (shape : shapes) total += shape.area
      |  print(total)
      |  print(Tree(Array(Tree(Array()), Tree(Array(Tree(Array()))))).count)
      |  vl stack = Stack(Array("a", "b"))
      |  stack.swap(0, 1)
      |  print(stack.items)
      |  print(stack.replace(Array("c")) + stack.items[0])
      |}""".stripMargin
  )("Person(Ann, Array(x!, y))", "Boby", "13.0", "4", "Array(b, a)", "bc")

  testBody(
    "replace an array while it is in use",
    """mt grid = Array(Array("a" + "b"), Array("c" + "d"))
      |vl row = grid[0]
      |grid[0] = grid[1]
      |grid[0][0] = grid[0][0] + row[0]
      |print("$grid $row")
      |mt xs = Array(1, 2)
      |for (x : xs) {
      |  xs = Array(x + 10)
      |  printch("$x ")
      |}
      |print(xs)
      |print(xs[{ xs = Array(5, 6); 0 }])
      |xs[{ xs = Array(8, 9); 0 }] = 1
      |print(xs)""".stripMargin
  )("Array(Array(cdab), Array(cdab)) Array(ab)", "1 2 Array(12)", "12", "Array(8, 9)")

  for (index, shown) <- List("3" -> "3", "-4" -> "-4", "xs.size" -> "3") do
    testStop(s"index $index", s"vl xs = Array(1, 2, 3)\nprint(xs[$index])")(s"3:7: there is no element $shown, because the size is 3")
  testStop("change past the end", "vl xs = Array(\"a\")\nxs[1] = \"b\"")("3:1: there is no element 1, because the size is 1")
  testStop("character past the end", "vl s = \"żó\"\nprint(s[2])")("3:7: there is no element 2, because the size is 2")

  // These loops check their indexes before they start, if they can.
  test("a loop that leaves an array stops at the right element") {
    val source =
      """fn main(): Unit = {
        |  vl xs = Array(1, 2, 3)
        |  vl grid = Array(Array(1, 2), Array(3))
        |  for (i : 0 to 2) xs[i] += 1
        |  for (i : 0 until 2, j : 0 until 1) printch("${grid[i][j]} ")
        |  for (i : 1 until 3) xs[i] = xs[i - 1] + xs[i]
        |  for (i : 0 to 3) printch("${xs[i]} ")
        |}""".stripMargin
    for mode <- BuildMode.values do
      val outcome = run(source, mode)
      val message = "test.jez:7:31: there is no element 3, because the size is 3"
      assertEquals((outcome.output, outcome.errors.linesIterator.next()), ("1 3 2 5 9 ", message), mode)
  }

  test("a loop can change the array that it reads") {
    val source =
      """fn main(): Unit = {
        |  mt grid = Array(Array(1, 2), Array(3, 4))
        |  for (j : 0 until 2) {
        |    print(grid[0][j])
        |    grid[0] = grid[1]
        |  }
        |  vl same = grid[1]
        |  for (j : 0 until 2) grid[0][j] = same[1 - j]
        |  print(grid)
        |}""".stripMargin
    for mode <- BuildMode.values do assertEquals(run(source, mode).output, lines(List("1", "4", "Array(Array(4, 4), Array(4, 4))")), mode)
  }

  // Strings and characters

  testBody(
    "join, compare and take strings apart",
    """mt s = "za"
      |vl before = s
      |s += "żółć"
      |print("$before $s ${s.size} ${s[1]}${s[2]}")
      |print("${s + s}" + "!")
      |print("${s == "za" + "żółć"} ${"" == ""} ${"a" != "b"} ${"abc" < "abd"} ${"a" > "ab"} ${"ż" >= "z"}")
      |for (c : "aż😀") printch("$c|")
      |print("".size)
      |print("a\$b\n\"c\"")""".stripMargin
  )("za zażółć 6 aż", "zażółćzażółć!", "true true true true false true", "a|ż|😀|0", "a$b", "\"c\"")

  testBody(
    "turn values into strings",
    """vl n = 12
      |vl texts = Array(n.toString, 2.5.toString, "x".toString, true.toString, 'c'.toString, Array(1).toString)
      |for (text : texts) printch(text + " ")
      |vl name = "n is $n"
      |print("[$name] ${name.size}")""".stripMargin
  )("12 2.5 x true c Array(1) [n is 12] 7")

  testBody(
    "build long strings",
    """mt s = ""
      |for (i : 0 until 2000) s += "line $i "
      |vl copy = s
      |s += "end"
      |print("${s.size} ${copy.size} ${s[s.size - 1]} ${s == copy + "end"}")
      |mt twice = "ab"
      |for (_ : 0 until 12) twice += twice
      |print(twice.size)""".stripMargin
  )("18893 18890 d true", "8192")

  testBody(
    "characters",
    """vl c = 'ż'
      |print("$c ${c == 'ż'} ${'a' < 'b'} ${'a'.toInt}")
      |print(Array('a', c, '😀'))""".stripMargin
  )("ż true true 97", "Array(a, ż, 😀)")

  testProgram(
    "match strings and characters",
    """fn kind(s: String): Int = s match {
      |  case "a" => 1
      |  case "żółw" | "" => 2
      |  case _ => 3
      |}
      |fn isVowel(c: Char): Bool = c match {
      |  case 'a' | 'e' | 'i' | 'o' | 'u' => true
      |  case _ => false
      |}
      |fn main(): Unit = {
      |  print("${kind("a")}${kind("żó" + "łw")}${kind("")}${kind("b")}")
      |  for (c : "jez" if isVowel(c)) print(c)
      |}""".stripMargin
  )("1223", "e")

  // Ranges and loops

  testBody(
    "ranges",
    """vl two = 2
      |for (i : 0 to 3) printch(i)
      |for (i : 0 until 3) printch(i)
      |for (i : 0 until 10 by 3) printch(i)
      |for (i : 0 to 9 by 3) printch(i)
      |for (i : 0 to 6 by two) printch(i)
      |for (i : 3 to 0 by -1) printch(i)
      |for (i : 6 until 0 by 0 - two) printch(i)
      |print()
      |for (i : 5 to 0) print("never")
      |for (i : 0 until 0 by two) print("never")
      |for (i : 2147483646 to 2147483647) printch("$i ")
      |for (i : 2147483640 to 2147483647 by 5) printch("$i ")
      |for (i : -2147483647 to -2147483648 by -1) printch("$i ")
      |for (i : 9223372036854775806L to 9223372036854775807L) printch("$i ")
      |for (i : 0L until 2) printch(i)
      |print()
      |vl days = 1 to 7
      |for (day : days) printch(day)
      |vl down = 9 until 0 by -4
      |for (i : down) printch(i)
      |for (i : 5 until 5 by two) print("never")
      |print()""".stripMargin
  )("01230120369036902463210642", "2147483646 2147483647 2147483640 2147483645 -2147483647 -2147483648 9223372036854775806 9223372036854775807 01", "1234567951")

  testStop("a step of 0", "vl step = 0\nfor (i : 0 to 5 by step) print(i)")("3:10: the step of a range can't be 0")

  testProgram(
    "several sources, filters and patterns",
    """record Point(x: Int, name: String)
      |fn main(): Unit = {
      |  vl xs = Array(1, 2, 3)
      |  for (x : xs, y : x to 3 if x + y > 3 if y != 2) printch("$x$y ")
      |  print()
      |  for (Point(x, name) : Array(Point(1, "a"), Point(2, "b"))) printch(name + x.toString)
      |  print()
      |  vl later = Array.fill(3, () => 0)
      |  for (i : 0 until 3) later[i] = () => i * i
      |  for (f : later) printch(f())
      |  print()
      |}""".stripMargin
  )("13 23 33 ", "a1b2", "014")

  testBody(
    "collect values with yield",
    """vl xs = Array(1, 2, 3)
      |print(for (x : xs) yield x * 2)
      |print(for (x : xs, y : xs if x < y) yield "$x-$y")
      |vl wide: Array[Double] = for (x : xs if x > 5) yield 1
      |print(wide)
      |vl many = for (_ : xs, i : 0 until 100) yield i.toString
      |print("${many.size} ${many[299]}")""".stripMargin
  )("Array(2, 4, 6)", "Array(1-2, 1-3, 2-3)", "Array()", "300 99")

  // Partly applied functions

  testProgram(
    "leave out arguments",
    """record Point(x: Int, y: Int) { fn plus(a: Int, b: Int): Int = x + y + a + b }
      |fn add(a: Int, b: Int): Int = a + b
      |fn pick[T](a: T, b: T, first: Bool): T = if (first) a else b
      |fn twice(f: Int => Int, x: Int): Int = f(f(x))
      |fn main(): Unit = {
      |  vl addFive = add(5, _)
      |  print("${addFive(3)} ${twice(add(_, 1), 0)}")
      |  vl choose = pick(_, "b", _)
      |  print(choose("a", true) + choose("a", false))
      |  vl onLine = Point(_, 0)
      |  vl plus = onLine(1).plus(b = _, a = 10)
      |  print("${onLine(4)} ${plus(100)}")
      |}""".stripMargin
  )("8 2", "ab", "Point(4, 0) 111")
