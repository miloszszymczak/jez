package jez

import java.nio.file.Files

import jez.lower.BuildMode

/** `Byte`, the other types that only store numbers, and `Bytes`. */
class ByteSuite extends ProgramChecks:

  private def testErrors(name: String, source: String)(expected: String*)(using munit.Location): Unit =
    test(s"error: $name") {
      val executable = Files.createTempFile("jez-test", "")
      val errors =
        try Compiler().compile("test.jez", source, BuildMode.Development, executable, NativePackages.all).left.getOrElse("")
        finally Files.deleteIfExists(executable): Unit
      assertEquals(errors.split("\n\n").toList.map(_.linesIterator.nextOption().getOrElse("")), expected.toList)
    }

  testProgram(
    "calculations give an Int",
    """record Small(a: Byte, b: Short, c: Byte+)
      |fn twice[T](x: T): List[T] = List(x, x)
      |fn main(): Unit = {
      |  vl a: Byte = 100
      |  vl b: Short = 30000
      |  print("${a + a} ${a * b} ${-a} ${~a} ${a << 2} ${a / 7}")
      |  vl wide: Long = a.toLong + b.toLong
      |  print(wide)
      |  print(a > 99 && a == 100 && a != 5)
      |  print(a match { case 100 => "hundred"; case _ => "other" })
      |  print(Small(a, b, Some(3)) == Small(100, 30000, Some(3)))
      |  print(Small(a, b, None).copy(c = Some(255)))
      |  print(twice(b))
      |  print((a.toString + b.toString).size)
      |}""".stripMargin
  )("200 3000000 -100 -101 400 14", "30100", "true", "hundred", "true", "Small(100, 30000, Some(255))", "List(30000, 30000)", "8")

  testProgram(
    "every type calculates as Int or Long",
    """fn main(): Unit = {
      |  vl a: Byte = 0xFF
      |  vl b: SByte = 0xFF
      |  vl c: UShort = 0xFFFF
      |  vl d: Short = 0xFFFF
      |  vl e: UInt = 0xFFFFFFFF
      |  print("$a $b $c $d $e")
      |  print("${a + 1} ${b + 1} ${c + 1} ${d + 1} ${e + 1}")
      |  print("${-a} ${-b} ${-c} ${-d} ${-e}")
      |  print("${a >> 4} ${b >> 4} ${c >>> 8} ${d >> 8} ${e >> 28} ${e << 4} ${~e}")
      |  print("${a > 0} ${b > 0} ${c > 0} ${d > 0} ${e > 0} ${a > 127} ${e >= 4294967295} ${e == 4294967295}")
      |  print("${a.toDouble} ${b.toDouble} ${c.toFloat} ${e.toDouble} ${e.toDecimal} ${3.9.toByte} ${4e9.toUInt} ${255.9.toByte} ${(-0.9).toByte}")
      |  print(e match { case 1 => "one"; case 4_294_967_295 => "last"; case _ => "other" })
      |  print("${c * 1000 / 1000} ${e / 5 * 5}")
      |}""".stripMargin
  )(
    "255 -1 65535 -1 4294967295",
    "256 0 65536 0 4294967296",
    "-255 1 -65535 1 -4294967295",
    "15 -1 255 -1 15 68719476720 -4294967296",
    "true false true false true true true true",
    "255.0 -1.0 65535.0 4.294967295E9 4294967295 3 4000000000 255 0",
    "last",
    "65535 4294967295"
  )

  private val types = List("Byte" -> (8, false), "SByte" -> (8, true), "Short" -> (16, true), "UShort" -> (16, false), "Int" -> (32, true), "UInt" -> (32, false), "Long" -> (64, true), "ULong" -> (64, false))
  private def limits(name: String): (BigInt, BigInt) =
    val (bits, isSigned) = types.toMap.apply(name)
    if isSigned then (-(BigInt(1) << (bits - 1)), (BigInt(1) << (bits - 1)) - 1) else (BigInt(0), (BigInt(1) << bits) - 1)

  /** Converts the smallest and largest numbers of each type to each other type. */
  private def conversions(accepts: (BigInt, String) => Boolean): (String, List[BigInt]) =
    val all = for
      (from, _) <- types
      (lowest, highest) = limits(from)
      value <- List(lowest, lowest + 1, BigInt(0), BigInt(100), BigInt(200), BigInt(40000), highest / 2 + 1, highest).filter(v => v >= lowest && v <= highest).distinct
      (to, (bits, isSigned)) <- types
      if accepts(value, to)
    yield
      val cut = value & ((BigInt(1) << bits) - 1)
      // A Long can't be written down with its smallest value in all places, so that is calculated.
      val written = if value == Long.MinValue then s"(-${Long.MaxValue}L - 1L)" else if from == "Long" then s"(${value}L)" else s"id[$from]($value)"
      (s"print($written.to$to)", if isSigned && cut.testBit(bits - 1) then cut - (BigInt(1) << bits) else cut)
    (s"fn id[T](x: T): T = x\nfn main(): Unit = {\n  ${all.map(_._1).mkString("\n  ")}\n}", all.map(_._2))

  test("conversions between all types cut bits in a release build") {
    val (source, expected) = conversions((_, _) => true)
    assertEquals(run(source, BuildMode.Release), Outcome(0, expected.mkString("", "\n", "\n"), ""))
  }

  test("conversions that fit work in a development build") {
    val (source, expected) = conversions((value, to) => value >= limits(to)._1 && value <= limits(to)._2)
    assertEquals(run(source, BuildMode.Development), Outcome(0, expected.mkString("", "\n", "\n"), ""))
  }

  for (value, to) <- List(
      "300" -> "Byte", "(-1)" -> "Byte", "id[Byte](200)" -> "SByte", "id[SByte](-1)" -> "Byte", "id[UInt](4294967295)" -> "Int", "(-1)" -> "UInt",
      "4294967296L" -> "UInt", "id[Short](-1)" -> "UShort", "256.0" -> "Byte", "(-1.0)" -> "UInt", "4294967296.0" -> "UInt", "id[UShort](40000)" -> "Short"
    )
  do
    test(s"$value.to$to stops a development build") {
      val source = s"fn id[T](x: T): T = x\nfn main(): Unit = print($value.to$to)"
      assertEquals(run(source, BuildMode.Development).errors.linesIterator.next().dropWhile(_ != ' '), s" the result doesn't fit in $to")
    }

  testProgram(
    "in collections",
    """fn main(): Unit = {
      |  vl bytes = List[Byte](3, 255, 2)
      |  print(bytes.sorted)
      |  print(bytes.max)
      |  print(bytes.toSet.contains(2))
      |  print(bytes.map(_.toInt).sum)
      |  print(Map[Byte, Short](1 -> 2, 3 -> 4)[3])
      |  vl array = Array.fill[Short](3, 7)
      |  array[1] = -7
      |  print(array.toList)
      |  vl more = MtVector[Byte](1)
      |  for (i : 2 to 5) more.add(i.toByte)
      |  print(more)
      |  print(List[SByte](3, -1, 127, -128).sorted)
      |  print(Array[UShort](65535, 1, 32768).sorted.toList)
      |  print(List[UInt](4294967295, 1, 2147483648).sorted(-_))
      |  print("${List[UInt](4294967295, 1).min} ${List[UInt](4294967295, 1).max} ${SortedSet[Byte](200, 100)}")
      |  print(List[(Byte, UInt)]((200, 1), (100, 4294967295), (100, 5)).sorted)
      |  print(Map[UInt, Byte](4294967295 -> 255).contains(4294967295))
      |  vl many = Array.tabulate[Byte](1000, i => (i * 7 & 255).toByte)
      |  print(many.sorted.toList == many.toList.map(_.toInt).sorted.map(_.toByte))
      |  print(many.toList.map(_.toInt).sum)
      |}""".stripMargin
  )(
    "List(2, 3, 255)", "255", "true", "260", "4", "List(7, -7, 7)", "MtVector(1, 2, 3, 4, 5)",
    "List(-128, -1, 3, 127)", "List(1, 32768, 65535)", "List(4294967295, 2147483648, 1)", "1 4294967295 SortedSet(100, 200)",
    "List((100, 5), (100, 4294967295), (200, 1))", "true", "true", (0 until 1000).map(_ * 7 & 255).sum.toString
  )

  test("in JSON, YAML, Avro and CSV") {
    val file = Files.createTempFile("jez-test", ".csv")
    val source = """import jez.json.*
      |import jez.yaml.*
      |import avro.*
      |record All(a: Byte, b: SByte, c: UShort, d: Short, e: UInt, f: UInt+)
      |record Nested(all: All, m: Map[UInt, Byte], l: List[UShort+])
      |record Part(a: Byte = 0, b: SByte = 0, c: UShort = 0, e: UInt = 0, f: Map[UInt, Byte] = Map(), g: Map[Byte, Int] = Map())
      |fn main(): Unit = {
      |  vl all = All(255, -128, 65535, -32768, 4294967295, Some(4294967295))
      |  vl nested = Nested(all, Map(4294967295 -> 200), List(Some(65535), None))
      |  print(nested.toJson())
      |  print(Json.read[Nested](nested.toJson()) == Ok(nested))
      |  print(nested.toJsonValue.as[Nested]() == Ok(nested))
      |  print(Yaml.read[Nested](nested.toYaml()) == Ok(nested))
      |  print(Avro.read[Nested](nested.toAvro) == Ok(nested))
      |  for (text : List("{\"a\":256}", "{\"a\":-1}", "{\"b\":128}", "{\"c\":65536}", "{\"e\":4294967296}", "{\"e\":-1}", "{\"f\":{\"-1\":1}}", "{\"f\":{\"5\":300}}", "{\"g\":{\"256\":1}}"))
      |    print(Json.read[Part](text).mapErr(_.message))
      |  print(Json.read[Part]("{\"a\":-0,\"e\":4294967295}").map(_.e))
      |  vl json = Json("x" -> 200)
      |  print("${json.x.as[Byte]()} ${json.x.as[SByte]().isErr} ${(-1).toJsonValue.as[UInt]().isErr} ${(4294967295L).toJsonValue.as[UInt]()} ${(4294967296L).toJsonValue.as[UInt]().isErr}")
      |  print(Json.schemaOf[All])
      |  print(Avro.schemaOf[All])
      |  vl rows = List(all, All(0, 0, 0, 0, 0, None)).toDataset
      |  rows.writeCsv("FILE")
      |  print(Dataset.readCsv[All]("FILE").map(_.toList) == Ok(rows.toList))
      |  print(rows.agg(max(_.e), min(_.a), max(_.a)))
      |  print(rows.sorted(_.a).toList.map(_.a))
      |}""".stripMargin.replace("FILE", file.toString)
    val expected = List(
      """{"all":{"a":255,"b":-128,"c":65535,"d":-32768,"e":4294967295,"f":4294967295},"m":{"4294967295":200},"l":[65535,null]}""",
      "true", "true", "true", "true",
      "Err(a: 256 doesn't fit in 8 bits without a sign (line 1, column 6))",
      """Err(a: -1 doesn't fit in 8 bits without a sign (line 1, column 6))""",
      """Err(b: 128 doesn't fit in 8 bits (line 1, column 6))""",
      """Err(c: 65536 doesn't fit in 16 bits without a sign (line 1, column 6))""",
      """Err(e: 4294967296 doesn't fit in 32 bits without a sign (line 1, column 6))""",
      """Err(e: -1 doesn't fit in 32 bits without a sign (line 1, column 6))""",
      """Err(f["-1"]: expected a whole number of 32 bits without a sign as the key, found "-1" (line 1, column 7))""",
      """Err(f["5"]: 300 doesn't fit in 8 bits without a sign (line 1, column 11))""",
      """Err(g["256"]: expected a whole number of 8 bits without a sign as the key, found "256" (line 1, column 7))""",
      """Ok(4294967295)""",
      """Ok(200) true true Ok(4294967295) true""",
      """{"$schema":"https://json-schema.org/draft/2020-12/schema","type":"object","properties":{"a":{"type":"integer","minimum":0,"maximum":255},"b":{"type":"integer","minimum":-128,"maximum":127},"c":{"type":"integer","minimum":0,"maximum":65535},"d":{"type":"integer","minimum":-32768,"maximum":32767},"e":{"type":"integer","minimum":0,"maximum":4294967295},"f":{"type":["integer","null"],"minimum":0,"maximum":4294967295}},"required":["a","b","c","d","e"]}""",
      """{"type":"record","name":"All","fields":[{"name":"a","type":"int"},{"name":"b","type":"int"},{"name":"c","type":"int"},{"name":"d","type":"int"},{"name":"e","type":"long"},{"name":"f","type":["null","long"],"default":null}]}""",
      """true""",
      """Dataset((4294967295, 0, 255))""",
      """List(0, 255)"""
    )
    try
      for mode <- List(BuildMode.Development, BuildMode.Release) do
        val outcome = run(source, mode)
        assertEquals(outcome.errors, "")
        assertEquals(outcome.output, expected.mkString("", "\n", "\n"))
    finally Files.deleteIfExists(file): Unit
  }

  test("rows of a CSV file with numbers that don't fit") {
    val file = Files.createTempFile("jez-test", ".csv")
    val wrong = List("256,0,0", "-1,0,0", "1,65536,0", "1,-5,0", "1,1,4294967296", "1,1,-9", "1,1,99999999999999999999")
    try
      val source = """record Row(a: Byte, b: UShort, c: UInt)
        |fn main(): Unit = print(Dataset.readCsv[Row]("FILE", ignoreInvalidRows = true).map(_.toList))""".stripMargin.replace("FILE", file.toString)
      Files.writeString(file, ("a,b,c" :: "255,65535,4294967295" :: wrong ::: List("0,-0,+7")).mkString("\n"))
      assertEquals(run(source, BuildMode.Release), Outcome(0, "Ok(List(Row(255, 65535, 4294967295), Row(0, 0, 7)))\n", ""))
    finally Files.deleteIfExists(file): Unit
  }

  testErrors(
    "numbers that don't fit, and types that differ",
    """fn main(): Unit = {
      |  vl a: Byte = 300
      |  vl b: Byte = 1
      |  vl c: Byte = b + b
      |  vl d = 5
      |  print(b == d)
      |  print(List(b).sum)
      |}""".stripMargin
  )(
    "test.jez:2:16: this number doesn't fit in Byte, which goes from 0 to 255",
    "test.jez:4:16: expected Byte, found Int. Convert it with '.toByte'",
    "test.jez:6:9: '==' needs the same type on both sides, but has Byte and Int. Convert one of them, for example with '.toInt'",
    "test.jez:7:9: 'sum' doesn't work here, because Byte only stores numbers. Use 'map(_.toInt)' first"
  )

  testProgram(
    "Bytes is a Vector[Byte] with methods for text, hexadecimal digits and Base64",
    """record Blob(name: String, content: Bytes)
      |fn size(bytes: Bytes): Int = bytes.size
      |fn main(): Unit = {
      |  vl bytes = "żółw 🐢".toBytes
      |  print(bytes)
      |  print(bytes.toHex)
      |  print(bytes.toBase64())
      |  print(bytes.toText)
      |  print(Bytes.fromHex("C5BC").map(_.toText))
      |  print(size(Bytes()) + size(Vector[Byte](1, 2)))
      |  print(Blob("a", Bytes(1, 0xFF)) == Blob("a", Vector[Byte](1, 255)))
      |  print((bytes.take(2) + Bytes(33)).toText)
      |  print(Map(bytes -> 1).contains("żółw 🐢".toBytes))
      |  print(Bytes(0xFB, 0xFF).toBase64() + " " + Bytes(0xFB, 0xFF).toBase64(forUrl = true))
      |}""".stripMargin
  )(
    "Vector(197, 188, 195, 179, 197, 130, 119, 32, 240, 159, 144, 162)",
    "c5bcc3b3c5827720f09f90a2",
    "xbzDs8WCdyDwn5Ci",
    "Ok(żółw 🐢)",
    "Ok(Ok(ż))",
    "2",
    "true",
    "Ok(ż!)",
    "true",
    "+/8= -_8"
  )

  testProgram(
    "every length survives Base64 and hexadecimal digits",
    """fn main(): Unit = {
      |  mt bytes = Bytes()
      |  mt good = 0
      |  for (i : 0 until 600) {
      |    vl plain = Bytes.fromBase64(bytes.toBase64())
      |    vl url = Bytes.fromBase64(bytes.toBase64(forUrl = true))
      |    vl hex = Bytes.fromHex(bytes.toHex)
      |    if (plain == Ok(bytes) && url == Ok(bytes) && hex == Ok(bytes)) good += 1
      |    bytes = bytes.append((i * 37 & 255).toByte)
      |  }
      |  print(good)
      |}""".stripMargin
  )("600")

  testProgram(
    "texts that are not Base64 or hexadecimal digits",
    """fn main(): Unit = {
      |  print(List("a", "Zg=", "Zh==", "Zm9*", "====", "Zg==Zg==", "Z g=").exists(Bytes.fromBase64(_).isOk))
      |  print(Bytes.fromBase64("Zg"))
      |  print(Bytes.fromBase64("*").mapErr(_.message))
      |  print(List("a", "0g", "ż").exists(Bytes.fromHex(_).isOk))
      |  print(Bytes.fromHex("").mapErr(_.message))
      |  print(Bytes.fromHex("x").mapErr(_.message))
      |}""".stripMargin
  )(
    "false",
    "Ok(Vector(102))",
    "Err(this is not a text in Base64)",
    "false",
    "Ok(Vector())",
    "Err(this is not a text of pairs of hexadecimal digits)"
  )

  // The check goes through 16 bytes at once, so the wrong byte stands at each place of such a part.
  testProgram(
    "bytes that are not text",
    """fn main(): Unit = {
      |  mt found = 0
      |  for (size : 1 to 40) for (i : 0 until size) {
      |    vl wrong = Array.tabulate[Byte](size, at => if (at == i) 255 else 97).toVector
      |    if (!wrong.toText.isOk) found += 1
      |  }
      |  print(found)
      |  vl wrong = List("c0af", "eda080", "f4908080", "e282", "80", "61616161616161616161616161616161c5")
      |  print(wrong.map(hex => Bytes.fromHex(hex).map(_.toText.isOk) == Ok(false)))
      |  print(Bytes(0xC3).toText.mapErr(_.message))
      |}""".stripMargin
  )("820", "List(true, true, true, true, true, true)", "Err(these bytes are not text in UTF-8)")

  testErrors(
    "wrong uses of Bytes",
    """fn main(): Unit = {
      |  vl a = Bytes[Int](1)
      |  vl b = Bytes(300)
      |  print(Bytes)
      |  print(Bytes.nothing())
      |  print(Vector(1).toHex)
      |}""".stripMargin
  )(
    "test.jez:2:10: 'Bytes' takes no type arguments",
    "test.jez:3:16: this number doesn't fit in Byte, which goes from 0 to 255",
    "test.jez:4:9: 'Bytes' is a type. Create a value with parentheses",
    "test.jez:5:9: 'Bytes' has no 'nothing'",
    "test.jez:6:9: Vector[Int] has no member 'toHex'"
  )
