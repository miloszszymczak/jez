package jez

import jez.lower.BuildMode

/** The package 'jez.yaml'. The official test suite was run by hand, see plans/formats.md. */
class YamlSuite extends WorkerChecks:

  private val imports = "import jez.json.{Json, JsonError, toJson}\nimport jez.yaml.{Yaml, YamlDocument, YamlLimits, toYaml}\n"

  private def program(setup: String, body: String): String =
    s"$imports$setup\nfn run(): Result[Unit, Error] = {\n$body  Ok(())\n}\nfn main(): Unit = run() match {\n  case Ok(_) => ()\n  case Err(error) => print(error.message)\n}\n"

  /** Prints each value on a line. */
  private def lines(setup: String, values: (String, String)*)(using munit.Location): Unit =
    val source = program(setup, values.map((value, _) => s"  print($value)\n").mkString)
    for mode <- BuildMode.values do
      val outcome = run(source, mode)
      assertEquals((outcome.status, outcome.errors), (0, ""))
      assertNoDiff(outcome.output, values.map(_._2).mkString("", "\n", "\n"))

  private def text(yaml: String): String =
    yaml.map {
      case '"' => "\\\""
      case '\\' => "\\\\"
      case '\n' => "\\n"
      case '\r' => "\\r"
      case '\t' => "\\t"
      case '$' => "\\$"
      case c => c.toString
    }.mkString("\"", "", "\"")
  private def parsed(yaml: String): String = s"Yaml.parse(${text(yaml)}).mapErr(_.message)"
  private def json(yaml: String): String = s"Yaml.parse(${text(yaml)})?"

  test("values") {
    lines("",
      json("") -> "null",
      json("# only a comment\n") -> "null",
      json("a: 1\nb:\n  - x\n  - y: 2\n    z: 3\nc:\n- 1\n- - 2\n  - 3\n") -> """{"a":1,"b":["x",{"y":2,"z":3}],"c":[1,[2,3]]}""",
      json("[~, null, Null, '', \"\"]") -> """[null,null,null,"",""]""",
      json("[true, True, FALSE, no, on, yes, y, tRUE]") -> """[true,true,false,"no","on","yes","y","tRUE"]""",
      json("[1, -2, +3, 007, 0o17, 0x1F, 12:30, 1_000, 2026-12-25]") -> """[1,-2,3,7,15,31,"12:30","1_000","2026-12-25"]""",
      json("[1.5, .5, 1., 1e3, -1.5E-3]") -> "[1.5,0.5,1.0,1000.0,-0.0015]",
      json("[.inf, -.INF, .nan]") -> "[Infinity,-Infinity,NaN]",
      json("0xFFFFFFFFFFFFFFFFFFFF") -> "1208925819614629174706175",
      json("a: |\n  x\n   y\n\nb: >-\n  one\n  two\n\n  three\n\nc: |+\n  z\n\n") -> """{"a":"x\n y\n","b":"one two\nthree","c":"z\n\n"}""",
      json("a: one\n  two\nb: 'it''s'\nc: \"\\u00e9\\x41\\\n  b\"") -> """{"a":"one two","b":"it's","c":"éAb"}""",
      json("{a: 1, 'b':2, c: [x, y: z], ? d}") -> """{"a":1,"b":2,"c":["x",{"y":"z"}],"d":null}""",
      json("? a\n: 1\n1: 2\ntrue: 3\n") -> """{"a":1,"1":2,"true":3}""",
      json("a: http://x.y/z#t # c\r\nb: 2\r\n") -> """{"a":"http://x.y/z#t","b":2}""",
      json("a: !!str 12\nb: !!float 3\nc: !mine x\nd: !!binary |\n  YWJj\n  ZGVm\n") -> """{"a":"12","b":3.0,"c":"x","d":"YWJjZGVm"}""")
  }

  test("anchors, '<<' and limits") {
    val bomb = (1 to 12).map(i => s"a$i: &a$i [${List.fill(9)(s"*a${i - 1}").mkString(", ")}]\n").mkString("a0: &a0 [x]\n", "", "")
    lines("",
      json("a: &x [1, 2]\nb: *x") -> """{"a":[1,2],"b":[1,2]}""",
      json("base: &b {a: 1, b: 2}\nuse:\n  <<: *b\n  b: 3\n  c: 4\n") -> """{"base":{"a":1,"b":2},"use":{"a":1,"b":3,"c":4}}""",
      json("p: &p {a: 1}\nq: &q {a: 2, b: 2}\nr: {<<: [*p, *q]}\ns: {'<<': 1}") -> """{"p":{"a":1},"q":{"a":2,"b":2},"r":{"a":1,"b":2},"s":{"<<":1}}""",
      parsed(bomb) -> "Err(the aliases of this text stand for more than 10000000 bytes (line 8, column 15))",
      s"Yaml.parse(${text("a: &x abcdef\nb: *x")}, limits = YamlLimits(aliasBytes = 5)).isErr" -> "true",
      parsed("a: &x\n  - *x") -> "Err(this alias stands for something that contains it (line 2, column 5))",
      parsed("a: *x") -> "Err(there is no anchor '&x' before this (line 1, column 4))",
      s"Yaml.parse(${text("[[[1]]]")}, limits = YamlLimits(depth = 2)).mapErr(_.message)" -> "Err(nested more than 2 deep (line 1, column 3))",
      s"Yaml.parse(${text("abcdef")}, limits = YamlLimits(bytes = 5)).mapErr(_.message)" -> "Err(the text has 6 bytes, and 5 are allowed (line 1, column 1))")
  }

  test("mistakes") {
    lines("",
      parsed("a: 1\na: 2") -> "Err(a: the key 'a' is there twice (line 2, column 1))",
      s"Yaml.parse(${text("a: 1\na: 2")}, lastWins = true)?" -> """{"a":2}""",
      parsed("a: b: c") -> "Err(a map can't start in this line. A text with ': ' in it needs quotes (line 1, column 5))",
      parsed("a:\n\tb: 1") -> "Err(a tab can't be used for indentation (line 2, column 1))",
      parsed("a:\n  b: 1\n c: 2") -> "Err(this line has more spaces before it than the ones around it (line 3, column 2))",
      parsed("é: [1, 2\nb: 3") -> "Err(the lines inside of brackets need more spaces before them (line 2, column 1))",
      parsed("a: \"x") -> "Err(this text has no closing quote (line 1, column 4))",
      parsed("a: @x") -> "Err(a text that starts with '@' needs quotes (line 1, column 4))",
      parsed("a: \"\\d\"") -> "Err(this escape has no meaning in YAML. For a backslash, write '\\\\' or use single quotes (line 1, column 5))",
      parsed("[1, 2]: x") -> "Err(a list or a map can't be a key (line 1, column 1))",
      parsed("a: !!int x") -> "Err(the tag '!!int' needs a whole number (line 1, column 4))",
      s"Yaml.parse(${text("a: !my x")}, strict = true).mapErr(_.message)" -> "Err(the tag '!my' has no meaning here (line 1, column 4))")
  }

  private val config =
    """record Server(host: String, port: Int = 80, tags: Vector[String] = Vector())
      |record Config(name: String, servers: Vector[Server], ratio: Double, limits: Map[String, Int])""".stripMargin

  test("records, with places in the text") {
    lines(config,
      s"Yaml.read[Config](${text("name: shop\nservers:\n  - host: a\n  - {host: b, port: 0x50, tags: [no]}\nratio: .inf\nlimits:\n  cpu: 2\n")})?" ->
        "Config(shop, Vector(Server(a, 80, Vector()), Server(b, 80, Vector(no))), Infinity, Map(cpu -> 2))",
      s"Yaml.read[Config](${text("name: shop\nservers:\n  - host: a\n    port: many\n")}).mapErr(_.message)" ->
        "Err(servers[0].port: expected a whole number, found \"many\" (line 4, column 11))",
      s"Yaml.read[Server](${text("host: a\nprot: 1")}, strict = true).isErr" -> "true",
      s"Yaml.read[Server](${text("host: 5")}).mapErr(_.message)" -> "Err(host: expected a text, found 5 (line 1, column 7))",
      s"Yaml.read[Vector[Int]](${text("- 1\n- &a 2\n- *a\n- x")}).mapErr(_.message)" -> "Err([3]: expected a whole number, found \"x\" (line 4, column 3))",
      "Yaml.read[Int+](\"\")?" -> "None",
      "Yaml.read[Int](\"\").isErr" -> "true")
  }

  test("all mistakes at once, and files") {
    val file = java.nio.file.Files.writeString(java.nio.file.Files.createTempFile("jez", ".yaml"), "host: a\nport: 1\n")
    lines(config,
      s"Yaml.validate[Server](${text("host: [1]\nport: many\ntags:\n  - a\n  - {}")}).mapErr(_.map(_.message))" ->
        "Err(Vector(host: expected a text, found a list (line 1, column 7), port: expected a whole number, found \"many\" (line 2, column 7), tags[1]: expected a text, found an object (line 5, column 5)))",
      s"Yaml.validate[Server](${text("a: b: c")}).mapErr(_.size)" -> "Err(1)",
      "Yaml.validate[Int](\"\").mapErr(_.map(_.message))" -> "Err(Vector(expected a whole number, found null (line 1, column 1)))",
      s"Yaml.validate[Server](${text("host: a")})" -> "Ok(Server(a, 80, Vector()))",
      s"Yaml.load[Server](\"$file\")" -> "Ok(Server(a, 1, Vector()))",
      "Yaml.load[Server](\"no such file\").mapErr(_.message)" -> "Err(can't read 'no such file': No such file or directory)")
  }

  test("several documents") {
    val several = text("%YAML 1.2\n---\na: 1\n...\n# next\n---\na: 2\n--- {a: x}\n")
    lines("record One(a: Int)",
      s"Yaml.parseAll($several)?" -> """Vector({"a":1}, {"a":2}, {"a":"x"})""",
      s"Yaml.readAll[One]($several).mapErr(_.message)" -> "Err(a: expected a whole number, found \"x\" (line 8, column 9))",
      s"Yaml.readAll[One](${text("a: 1\n---\na: 2")})?" -> "Vector(One(1), One(2))",
      s"Yaml.parse($several).mapErr(_.message)" -> "Err(the text has 3 documents. 'parseAll' and 'readAll' read them all)",
      "Yaml.parseAll(\"\")?.size" -> "0")
  }

  test("toYaml") {
    lines(config + "\nrecord Note(text: String+)",
      "Config(\"shop\", Vector(Server(\"a\", tags = Vector(\"x\", \"no\"))), 1.0e30, Map(\"cpu\" -> 2)).toYaml()" ->
        "name: shop\nservers:\n  - host: a\n    port: 80\n    tags:\n      - x\n      - \"no\"\nratio: 1.0E+30\nlimits:\n  cpu: 2\n",
      "Note(None).toYaml()" -> "{}\n",
      "Note(None).toYaml(nulls = true)" -> "text: null\n",
      "Note(Some(\"a\\nb\\n\")).toYaml()" -> "text: |\n  a\n  b\n",
      "Note(Some(\"a\\nb\")).toYaml()" -> "text: |-\n  a\n  b\n",
      "Vector(\"12\", \"true\", \"\", \"a: b\", \"- x\", \"12:30\", \"é #\", \"\\u0007\", \" x\", \"a b\").toYaml()" ->
        "- \"12\"\n- \"true\"\n- \"\"\n- \"a: b\"\n- \"- x\"\n- \"12:30\"\n- \"é #\"\n- \"\\u0007\"\n- \" x\"\n- a b\n",
      "Vector(1.0 / 0.0, -1.0 / 0.0, 0.0 / 0.0).toYaml()" -> "- .inf\n- -.inf\n- .nan\n",
      "Vector(Vector(1, 2), Vector[Int]()).toYaml()" -> "- - 1\n  - 2\n- []\n",
      "Vector(Some(true), Some(false), None).toYaml()" -> "- true\n- false\n- null\n",
      "\"x\".toYaml()" -> "x\n")
  }

  test("a document keeps its comments and its layout") {
    val start = "# The shop\nname: shop   # its name\nservers:\n  - host: a   # first\n    port: 8080\n  # the second one\n  - host: b\n    tags: [x, 'no']\nlimits: {cpu: 2, mem: 0x10}\n"
    val setup = s"fn start: Result[YamlDocument, JsonError] = YamlDocument.parse(${text(start)})"
    lines(setup,
      "start?.toString == " + text(start) -> "true",
      "start?.set(_.name, start?.json.name)" -> start,
      "start?.set(_.name, \"x: y\").update[Int](_.limits.each, _ + 1)" -> start.replace("shop  ", "\"x: y\"  ").replace("cpu: 2, mem: 0x10", "cpu: 3, mem: 17"),
      "start?.remove(_.servers[0]).append(_.servers[0].tags, 1)" -> start.replace("  - host: a   # first\n    port: 8080\n", "").replace("'no'", "'no', 1"),
      "start?.insert(_.servers[1], Json(\"host\" -> \"c\")).append(_.servers, Json(\"host\" -> \"d\"))" ->
        start.replace("  # the", "  - host: c\n  # the").replace("'no']\n", "'no']\n  - host: d\n"),
      "start?.set(_.new.deep, Vector(1, 2)).remove(_.limits.cpu)" -> (start.replace("cpu: 2, ", "") + "new:\n  deep:\n    - 1\n    - 2\n"),
      "start?.set(_.name, Vector(1))" -> start.replace("name: shop   # its name", "name: # its name\n  - 1"),
      "start?.set(_.servers.each.port, 1).json.servers.each.port.as[Int]?" -> "Vector(1, 1)",
      "start?.remove(_.limits.each).remove(_.none.here)" -> start.replace("{cpu: 2, mem: 0x10}", "{}"),
      "start?.set(_.servers[1].tags, \"a\\nb\")" -> start.replace("tags: [x, 'no']", "tags: |-\n      a\n      b"),
      "YamlDocument.parse(\"\")?.set(_.a.b, 1)" -> "a:\n  b: 1",
      "YamlDocument.parse(\"# c\\r\\na: 1\\r\\n\")?.set(_.b, 2).toString == \"# c\\r\\na: 1\\r\\nb: 2\\r\\n\"" -> "true",
      "YamlDocument.parse(\"a: &x 1\\nb: *x\")?.set(_.b, 2).as[Map[String, Int]]()?" -> "Map(a -> 1, b -> 2)")
  }

  test("a change that would reach other places stops the program") {
    def stops(yaml: String, change: String, message: String)(using munit.Location) =
      val outcome = run(program("", s"  print(YamlDocument.parse(${text(yaml)})?$change)\n"), BuildMode.values.head)
      assertEquals(outcome.status, 1)
      assert(outcome.errors.contains(message), outcome.errors)
    stops("a: &x {n: 1}\nb: *x\n", ".set(_.a.n, 2)", "'a.n' can't be changed in this text without a change to other places")
    stops("a: &x {n: 1}\nb: *x\n", ".set(_.b.n, 2)", "'b.n' can't be changed in this text: an alias stands here for another place")
    stops("a: [1]\n", ".insert(_.a[5], 2)", "'a' has 1 elements, so there is no [5]")
    stops("a: x\n", ".update[Int](_.a, _ + 1)", "'update' of 'a': expected a whole number")
  }

  test("JSON still has no infinite numbers") {
    val outcome = run(program("", s"  vl json = ${json("a: .inf")}\n  print(json)\n  print(json.a.as[Double]?)\n  print(json.toYaml())\n  print(json.toJson())\n"), BuildMode.values.head)
    assertEquals((outcome.status, outcome.output), (1, "{\"a\":Infinity}\nInfinity\na: .inf\n\n"))
    assert(outcome.errors.contains("a JSON number must be finite"), outcome.errors)
  }
