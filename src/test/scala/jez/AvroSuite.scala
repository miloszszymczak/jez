package jez

import jez.lower.BuildMode
import java.nio.file.{Files, Path}

/** The package 'avro' in 'packages/avro'. The comparison with the Java library was run by hand, see plans/formats.md. The files in
  * 'src/test/resources/avro' are from that library.
  */
class AvroSuite extends WorkerChecks:

  private val imports = "import avro.*\nimport jez.json.{Json, JsonError}\nimport jez.time.*\n"

  private def program(setup: String, body: String): String =
    s"$imports$setup\nfn run(): Result[Unit, Error] = {\n$body  Ok(())\n}\nfn main(): Unit = run() match {\n  case Ok(_) => ()\n  case Err(error) => print(error.message)\n}\n"

  /** Prints each value on a line. */
  private def lines(setup: String, values: (String, String)*)(using munit.Location): Unit =
    val source = program(setup, values.map((value, _) => s"  print($value)\n").mkString)
    for mode <- BuildMode.values do
      val outcome = run(source, mode)
      assertEquals((outcome.status, outcome.errors), (0, ""))
      assertNoDiff(outcome.output, values.map(_._2).mkString("", "\n", "\n"))

  private def problem(setup: String, body: String, message: String)(using munit.Location): Unit =
    val executable = Files.createTempFile("jez-test", "")
    val found =
      try Compiler().compile("test.jez", program(setup, s"  $body\n"), BuildMode.Development, executable, NativePackages.all).left.getOrElse("")
      finally Files.deleteIfExists(executable): Unit
    assert(found.contains(message), found)

  private def text(schema: String): String = schema.replace("\"", "\\\"").mkString("\"", "", "\"")

  private val row =
    """enum Color { case Red; case Blue }
      |record Row(id: Long, name: String, score: Double, color: Color, tags: Vector[String], note: String+, @decimal(12, 2) price: Decimal, at: Instant, day: Date)
      |fn row(i: Int): Row = Row(
      |  i.toLong * 7919L % 100003L, "name ${i % 1000}${if (i % 5 == 0) " ż" else ""}", i.toDouble / 8.0, if (i % 2 == 0) Color.Red else Color.Blue,
      |  (0 until i % 4).map(k => "t$k").toVector, if (i % 3 == 0) None else Some("n$i"), (i - 500).toDecimal / Decimal("100"),
      |  Instant.ofMilliseconds(1700000000000L) + (i.toLong * 1000003L).microseconds, Date(1970, 1, 1) + (i % 30000).days
      |)
      |""".stripMargin

  test("schemas") {
    lines(
      """enum Color { case Red; @name("azure") case Blue }
        |@tag("kind") enum Shape { case Circle(r: Double); case Dot }
        |record Item(@alias("title") name: String, count: Int = 1, shape: Shape+, color: Color = Color.Blue, next: Item+, @skip x: Int = 0)
        |record Box[T](value: T)
        |record Times(a: Date, b: Time, c: Instant, d: DateTime, e: Duration, @decimal(5, 2) f: Map[String, Decimal])
        |""".stripMargin,
      "Avro.schemaOf[Item]" ->
        """{"type":"record","name":"Item","fields":[{"name":"name","aliases":["title"],"type":"string"},{"name":"count","type":"int","default":1},{"name":"shape","type":["null",{"type":"record","name":"Circle","tag":"kind","fields":[{"name":"r","type":"double"}]},{"type":"record","name":"Dot","tag":"kind","fields":[]}],"default":null},{"name":"color","type":{"type":"enum","name":"Color","symbols":["Red","azure"]},"default":"azure"},{"name":"next","type":["null","Item"],"default":null}]}""",
      "Avro.schemaOf[Box[Vector[(Int, String)]]]" ->
        """{"type":"record","name":"Box_Vector__Int__String","fields":[{"name":"value","type":{"type":"array","items":{"type":"record","name":"Tuple","tuple":true,"fields":[{"name":"value1","type":"int"},{"name":"value2","type":"string"}]}}}]}""",
      "Avro.schemaOf[Times]" ->
        """{"type":"record","name":"Times","fields":[{"name":"a","type":{"type":"int","logicalType":"date"}},{"name":"b","type":{"type":"long","logicalType":"time-micros"}},{"name":"c","type":{"type":"long","logicalType":"timestamp-micros"}},{"name":"d","type":{"type":"long","logicalType":"local-timestamp-micros"}},{"name":"e","type":"string"},{"name":"f","type":{"type":"map","values":{"type":"bytes","logicalType":"decimal","precision":5,"scale":2}}}]}""",
      // From the specification
      "Avro.schemaOf[Int].canonical" -> "\"int\"",
      "Avro.schemaOf[Int].fingerprint" -> "8247732601305521295"
    )
  }

  test("values and their bytes") {
    lines(
      """@tag("kind") enum Shape { case Circle(r: Double); @name("sq") case Square(side: Int) }
        |record Test(a: Long, b: String)
        |record Tree(value: Int, children: Vector[Tree])
        |record Many(@decimal(6, 2) price: Decimal, at: Instant, t: Time, b: Bytes, m: Map[Int, Float], p: (Int, String), c: Char, s: Shape+)
        |fn many(): Many = Many(Decimal("-1.5"), Instant.ofMilliseconds(-1L), Time(1, 2, 3), "hi".toBytes, Map(5 -> 0.1f), (1, "ż"), 'x', Some(Shape.Square(3)))
        |""".stripMargin,
      // The example of the specification
      "Test(27L, \"foo\").toAvro.toHex" -> "3606666f6f",
      "(Some(3).toAvro.toHex, Vector(1, 2).toAvro.toHex, (-64).toAvro.toHex, 64.toAvro.toHex)" -> "(0206, 04020400, 7f, 8001)",
      "Avro.read[Many](many().toAvro) == Ok(many())" -> "true",
      "Avro.read[Tree](Tree(1, Vector(Tree(2, Vector()), Tree(3, Vector()))).toAvro)" -> "Ok(Tree(1, Vector(Tree(2, Vector()), Tree(3, Vector()))))",
      "Avro.read[Shape](Shape.Square(2).toAvro)" -> "Ok(Square(2))",
      "Avro.read[Test](\"6\".toBytes).mapErr(_.message)" -> "Err(b: the data ends too early)",
      "Avro.read[Int](Vector(1, 2).toAvro).mapErr(_.message)" -> "Err(3 bytes are left behind the value)"
    )
  }

  private val versions =
    """record Old(id: Int, name: String)
      |record New(@alias("id") key: Long, name: String+, note: String = "none")
      |""".stripMargin

  test("changed schemas") {
    lines(versions,
      "Avro.read[New](Old(1, \"Ann\").toAvro, writer = Some(Avro.schemaOf[Old]))" -> "Ok(New(1, Some(Ann), none))",
      "Avro.schemaOf[New].canRead(Avro.schemaOf[Old])" -> "Ok(())",
      "Avro.schemaOf[Old].canRead(Avro.schemaOf[New]).isOk" -> "false",
      "Vector(Old(1, \"Ann\"), Old(2, \"Bob\")).toDataset.writeAvro(\"old.avro\")" -> "Ok(())",
      "Dataset.readAvro[New](\"old.avro\")" -> "Ok(Dataset(New(1, Some(Ann), none), New(2, Some(Bob), none)))",
      "Avro.schemaIn(\"old.avro\").map(_ == Avro.schemaOf[Old])" -> "Ok(true)",
      "Dataset.readAvro[Json](\"old.avro\")" -> """Ok(Dataset({"id":1,"name":"Ann"}, {"id":2,"name":"Bob"}))"""
    )
  }

  test("messages") {
    lines(versions,
      "Old(1, \"Ann\").toAvroMessage.toHex[0:4]" -> "c301",
      "Avro.messageFingerprint(Old(1, \"Ann\").toAvroMessage) == Some(Avro.schemaOf[Old].fingerprint)" -> "true",
      "Avro.readMessage[Old](Old(1, \"Ann\").toAvroMessage)" -> "Ok(Old(1, Ann))",
      "Avro.readMessage[New](Old(1, \"Ann\").toAvroMessage, Vector(Avro.schemaOf[Old]))" -> "Ok(New(1, Some(Ann), none))",
      "Avro.readMessage[New](Old(1, \"Ann\").toAvroMessage).isOk" -> "false",
      "Avro.readMessage[New](\"x\".toBytes).mapErr(_.message)" -> "Err(this is not a message of Avro)"
    )
  }

  test("schemas that a program gets when it runs") {
    val schema = text("""{"type":"record","name":"R","fields":[{"name":"a","type":["null","long"]},{"name":"b","type":["bytes",{"type":"enum","name":"E","symbols":["Red1"]}]}]}""")
    lines("",
      s"Avro.fromJson(Json.parse(${text("""{"b": "Red1", "a": 5}""")})?, AvroSchema.parse($schema)?).map(_.toHex)" -> "Ok(020a0200)",
      s"Avro.toJson(\"\\u0002\\n\\u0002\\u0000\".toBytes, AvroSchema.parse($schema)?)" -> """Ok({"a":5,"b":"Red1"})""",
      s"Avro.fromJson(Json.parse(${text("""{"a": "x"}""")})?, AvroSchema.parse($schema)?).isOk" -> "false",
      s"AvroSchema.parse(${text("""{"type":"rec"}""")}).mapErr(_.message)" -> "Err(there is no type 'rec' in this schema)",
      "AvroSchema.parse(\"{\").isOk" -> "false",
      // No digits are lost if there is a choice, and a plain number can be a time.
      s"Avro.fromJson(Json.parse(\"0.1\")?, AvroSchema.parse(${text("""["float","double"]""")})?).map(_.toHex)" -> "Ok(029a9999999999b93f)",
      s"AvroSchema.parse(${text("""{"type":"long","logicalType":"timestamp-micros"}""")})?.canRead(Avro.schemaOf[Int])" -> "Ok(())"
    )
  }

  test("files of the Java library") {
    val folder = Path.of("src/test/resources/avro").toAbsolutePath
    val names = List("null", "deflate", "snappy", "zstandard")
    lines(row, names.map(name => s"Dataset.readAvro[Row](\"$folder/$name.avro\").map(_.toVector == (0 until 40).map(row).toVector)" -> "Ok(true)")*)
  }

  // A file of more than one group, with several threads too.
  test("large files") {
    val body =
      """  vl rows = (0 until 700000).map(row).toVector
        |  for (codec : AvroCodec.values) {
        |    rows.toDataset.writeAvro("large.avro", codec)?
        |    print(Dataset.readAvro[Row]("large.avro")?.toVector == rows)
        |    Dataset.readAvro[Row]("large.avro", inChunks = true)?.filter(id > 50000L).writeAvro("part.avro")?
        |    print(Dataset.readAvro[Row]("part.avro")?.toVector == rows.filter(r => r.id > 50000L))
        |  }
        |""".stripMargin
    val outcome = run(program(row, body), BuildMode.Release)
    assertEquals((outcome.status, outcome.errors, outcome.output), (0, "", "true\n" * 6))
  }

  test("files that can't be read or written") {
    lines("record Money(@decimal(5, 2) amount: Decimal)\nrecord Other(x: Int)\n",
      "Vector(Money(Decimal(\"1234.5\"))).toDataset.writeAvro(\"m.avro\").mapErr(_.message)" -> "Err(can't write 'm.avro': amount: 1234.5 has more than 5 digits with 2 behind the point)",
      "Vector(Money(Decimal(\"1.555\"))).toDataset.writeAvro(\"m.avro\").mapErr(_.message)" -> "Err(can't write 'm.avro': amount: 1.555 has more than 2 digits behind the point)",
      "Vector(Money(Decimal(\"1.5\"))).toDataset.writeAvro(\"m.avro\")" -> "Ok(())",
      "Dataset.readAvro[Other](\"m.avro\").mapErr(_.message)" -> "Err(m.avro:1: the key 'x' is missing)",
      "Vector(1, 2).toDataset.writeCsv(\"c.csv\")" -> "Ok(())",
      "Dataset.readAvro[Other](\"c.csv\").mapErr(_.message)" -> "Err(can't read 'c.csv': this is not an Avro file)"
    )
    val outcome = run(program("record Money(@decimal(5, 2) amount: Decimal)\n", "  Money(Decimal(\"1234.5\")).toAvro\n"), BuildMode.values.head)
    assert(outcome.status != 0)
    assert(outcome.errors.contains("this can't be written in Avro: amount: 1234.5 has more than 5 digits"), outcome.errors)
  }

  test("types without a form in Avro") {
    val digits = "is a Decimal, and Avro has to know its digits. Write '@decimal(38, 2)' before the field"
    problem("record A(price: Decimal)", "A(Decimal(\"1\")).toAvro", s"A can't be turned into Avro, because the field 'price' of A $digits")
    problem("record A(price: Decimal)", "Dataset.readAvro[A](\"x\")?", s"A can't be read from Avro, because the field 'price' of A $digits")
    problem("record A(price: Decimal)", "Vector(A(Decimal(\"1\"))).toDataset.writeAvro(\"x\")?", digits)
    problem("record A(x: Int)", "Vector(A(1)).toDataset.map((x, x.toDecimal)).writeAvro(\"x\")?", "the column 'column2' is a Decimal")
    problem("record A(@name(\"a-b\") x: Int)", "A(1).toAvro", "the field 'x' of A has the name 'a-b', which Avro doesn't allow")
    problem("record A(x: Int++)", "A(None).toAvro", "is optional twice, and Avro only has one null")
    problem("record A(x: Json)", "A(Json.Null).toAvro", "is a Json, which can have any form")
    problem("record A(@decimal(39, 2) x: Decimal)", "()", "'@decimal' needs how many digits a number has in all, at most 38")
    problem("record A(@decimal(3, 2) x: Int)", "()", "'@decimal' is for a Decimal, and 'x' has none")
  }
