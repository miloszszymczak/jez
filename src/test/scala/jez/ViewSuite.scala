package jez

import jez.core.*
import jez.core.Expr.*
import jez.lower.BuildMode

/** Parts of texts that are only looked at, which the step `Views` doesn't copy. */
class ViewSuite extends ProgramChecks:

  test("parts of random texts are the same with and without views") {
    val source =
      """import jez.collections.Counter
        |fn look(part: String, name: String): String = {
        |  mt sum = 0
        |  for (c : part) if (c == 'a' || c == 'ż') sum += 1
        |  "$name ${part.size} $sum ${part == "a"} ${part.startsWith("a")} ${part.endsWith("ż")} ${part.contains("a,")} ${part.indexOf("ż")} ${part.toInt} ${part.toDouble} ${part.toDecimal} [$part]"
        |}
        |fn first(part: String): String = if (part.size > 0) "${part[0]}${part[-1]}" else "none"
        |fn main(): Unit = {
        |  vl counts = MtMap[String, Int]()
        |  vl seen = MtSet[String]()
        |  vl kept = MtVector[String]()
        |  mt line = input()
        |  while (line.nonEmpty) {
        |    vl text = line.getOrElse("")
        |    print(look(text.trim, "trim"))
        |    print(look(text.take(3), "take"))
        |    print(look(text.drop(2), "drop"))
        |    print(look(text.trim.drop(1).take(4).trim, "all"))
        |    for (i : -9 to 9 by 3, j : -8 to 8 by 4) print("$i $j ${look(text[i:j], "slice")} ${first(text[i:])} ${text[:j] == text[i:j]}")
        |    for (separator : Vector(",", "ż", ", ", "", "aa")) {
        |      vl parts = text.split(separator)
        |      if (parts.size > 0) print("${parts.size} ${parts[0]} ${parts.size > 1 && parts[-1].isEmpty}")
        |      for (part : parts) {
        |        counts[part] = counts.get(part).getOrElse(0) + 1
        |        if (part.size == 2 && !seen.contains(part)) seen.add(part)
        |        print(look(part, "part"))
        |      }
        |      print(parts.map(_.trim.toInt.getOrElse(1)).sum)
        |      print(text.trim.split(separator).filter(_.size > 1).map(_.toUpperCase).join("|"))
        |    }
        |    vl fields = text.split(",")
        |    kept.add(fields[0])
        |    if (fields.size > 2) kept.add(fields[1] + fields[2])
        |    line = input()
        |  }
        |  print(counts)
        |  print(seen)
        |  print(kept)
        |  print(Counter.from(kept).mostCommon(3))
        |}""".stripMargin
    val random = scala.util.Random(5)
    val pieces = Vector("a", "a", "b", "ż", ",", ",", " ", ", ", "12", "-7", "3.5", "\u2003", "語", "😀", "aa")
    val texts = List("", ",", "a,", " \u2003 ", "ż") ++ List.fill(60)(List.fill(random.nextInt(9))(pieces(random.nextInt(pieces.length))).mkString)
    val input = texts.map(_ + "\n").mkString.getBytes("UTF-8")
    for mode <- BuildMode.values do
      val expected = run(source, mode, input = input, without = Set(Pass.Views))
      assertEquals(expected.status, 0, expected.errors)
      assert(expected.output.length > 100000)
      assertEquals(run(source, mode, input = input, without = Set.empty), expected)
    // Such builds also stop at each read outside of a text.
    val checked = run(source, BuildMode.Development, input = input, options = List("-fsanitize=address"), without = Set.empty)
    assertEquals((checked.status, checked.errors), (0, ""))
  }

  testProgram(
    "parts outlive their text only as copies",
    """import jez.stream.*
      |class Box(mt value: String)
      |record Entry(key: String, value: String)
      |fn entry(line: String): Entry = {
      |  vl parts = line.split("=")
      |  Entry(parts[0].trim, parts[1].trim)
      |}
      |fn main(): Unit = {
      |  vl box = Box("")
      |  vl later = MtVector[() => String]()
      |  vl works = MtVector[Future[Int]]()
      |  mt last = ""
      |  for (i : 0 until 4) {
      |    vl line = "key $i = value $i"
      |    vl key = line.split(" = ")[0]
      |    vl value = line.drop(8)
      |    if (i == 1) box.value = value
      |    later.add(() => key + "!")
      |    works.add(Future(value.trim.size))
      |    if (value.endsWith("3")) last = value
      |    print(entry(line))
      |  }
      |  print("${box.value} $last ${later[0]()} ${later[3]()}")
      |  mt sum = 0
      |  for (work : works) sum += work.await()
      |  print(sum)
      |}""".stripMargin
  )("Entry(key 0, value 0)", "Entry(key 1, value 1)", "Entry(key 2, value 2)", "Entry(key 3, value 3)", "value 1 value 3 key 0! key 3!", "28")

  // Nothing else in it cuts texts.
  testProgram("a program that only trims", "fn main(): Unit = {\n  vl seen = MtSet[String]()\n  for (w : Vector(\" a\", \"a \", \"b\")) seen.add(w.trim)\n  print(seen)\n}")("MtSet(a, b)")

  test("the program stops at the same place") {
    val source = "fn main(): Unit = {\n  vl line = input().getOrElse(\"\")\n  vl parts = line.split(\",\")\n  print(parts[1].toInt)\n  print(parts[2].toInt)\n}"
    for mode <- BuildMode.values; without <- List(Set.empty, Set(Pass.Views)) do
      val outcome = run(source, mode, input = "a,2\n".getBytes, without = without)
      assertEquals((outcome.status, outcome.output), (1, "Some(2)\n"))
      assert(outcome.errors.startsWith("test.jez:5:9: there is no element 2, because the size is 2"), outcome.errors)
  }

  // Trees

  private val text = Type.Text
  private val natives = List(
    External("jez_text_cut", List(text, Type.Int32, Type.Int32), text),
    External("jez_text_hash", List(text), Type.Int32),
    External("jez_text_join", List(text, text), text, takes = Set(0))
  )
  private def changed(result: Type, body: Expr): Expr =
    val program = Program(List(Function("start", Nil, Type.Int64, IntConst(0)), Function("f", List(Param("t", text), Param("c", Type.Bool)), result, body)), "start", externals = natives)
    val after = Views.insert(program)
    assertEquals(Checker.check(after), Nil)
    after.functions.find(_.name == "f").get.body
  private val part = Call("jez_text_cut", List(Local("t"), Int32Const(1), Int32Const(2)))
  private def hash(name: String) = Call("jez_text_hash", List(Local(name)))
  private def makesView(body: Expr, result: Type = Type.Int32): Unit = assertNotEquals(changed(result, body), body)
  private def staysAsItIs(body: Expr, result: Type = Type.Int32): Unit = assertEquals(changed(result, body), body)

  test("a part that is only looked at becomes a view") {
    assertEquals(changed(Type.Int32, Let("p", part, hash("p"))), Call("jez_view_hash", List(Local("t"), Int32Const(1), Int32Const(2))))
    assertEquals(changed(Type.Int32, Call("jez_text_hash", List(part))), Call("jez_view_hash", List(Local("t"), Int32Const(1), Int32Const(2))))
    // The copy moves to the way that needs it.
    assertEquals(changed(text, Let("p", part, If(Local("c"), Local("p"), TextConst("")))), If(Local("c"), part, TextConst("")))
  }

  test("a part stays a text if a view could cost more") {
    // It is needed in any case, or twice.
    staysAsItIs(Let("p", part, Local("p")), text)
    staysAsItIs(Let("p", part, If(Local("c"), Then(Let("a", Local("p"), UnitConst), Call("jez_text_join", List(Local("p"), Local("p")))), TextConst(""))), text)
    // Something else uses up the text.
    staysAsItIs(Let("p", part, Let("more", Call("jez_text_join", List(Local("t"), TextConst("."))), hash("p"))))
    // The text can change.
    staysAsItIs(LetMutable("m", Local("t"), Let("p", Call("jez_text_cut", List(Local("m"), Int32Const(1), Int32Const(2))), Then(Assign("m", TextConst("")), hash("p")))))
    // A loop would keep all of the text for a small part.
    val loop = LetMutable("n", Int32Const(0), While(Binary(BinaryOp.SignedLess, Local("n"), Int32Const(9)), Assign("n", Binary(BinaryOp.WrappingAdd, Local("n"), Int32Const(1))))())
    staysAsItIs(Let("p", part, Then(loop, hash("p"))))
    makesView(Let("p", part, Then(hash("p"), hash("p"))))
  }
