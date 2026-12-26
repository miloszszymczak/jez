package jez

import jez.lower.BuildMode
import java.nio.file.{Files, Path}

/** The package 'jez.hocon'. The comparison with Lightbend's library was run by hand, see plans/formats.md. */
class HoconSuite extends WorkerChecks:

  private val imports =
    "import jez.json.{Json, JsonError}\nimport jez.hocon.{Hocon, HoconDocument, HoconLimits, toHocon}\nimport jez.time.{Duration, Period}\n"

  private def program(setup: String, body: String): String =
    s"$imports$setup\nfn run(): Result[Unit, Error] = {\n$body  Ok(())\n}\nfn main(): Unit = run() match {\n  case Ok(_) => ()\n  case Err(error) => print(error.message)\n}\n"

  /** Prints each value on a line. */
  private def lines(setup: String, values: (String, String)*)(using munit.Location): Unit =
    val source = program(setup, values.map((value, _) => s"  print($value)\n").mkString)
    for mode <- BuildMode.values do
      val outcome = run(source, mode)
      assertEquals((outcome.status, outcome.errors), (0, ""))
      assertNoDiff(outcome.output, values.map(_._2).mkString("", "\n", "\n"))

  private def text(hocon: String): String =
    hocon.map {
      case '"' => "\\\""
      case '\\' => "\\\\"
      case '\n' => "\\n"
      case '\t' => "\\t"
      case '$' => "\\$"
      case c => c.toString
    }.mkString("\"", "", "\"")
  private def parsed(hocon: String): String = s"Hocon.parse(${text(hocon)}).mapErr(_.message)"
  private def json(hocon: String): String = s"Hocon.parse(${text(hocon)})?"

  private def stops(setup: String, body: String, message: String)(using munit.Location): Unit =
    val outcome = run(program(setup, body), BuildMode.values.head)
    assert(outcome.status != 0)
    assert(outcome.errors.contains(message), outcome.errors)

  /** A folder with these files. */
  private def folder(files: (String, String)*): Path =
    val folder = Files.createTempDirectory("jez-hocon")
    for (name, content) <- files do
      val file = folder.resolve(name)
      Files.createDirectories(file.getParent)
      Files.writeString(file, content)
    folder

  test("values, keys and joining") {
    lines("",
      json("") -> "{}",
      json("# only a comment\n") -> "{}",
      json("a = 1, b : two words // c\nc { d = true }\n") -> """{"a":1,"b":"two words","c":{"d":true}}""",
      json("{ a.b.c = 1, a.b.\"d.e\" = 2, a b = 3 }") -> """{"a":{"b":{"c":1,"d.e":2}},"a b":3}""",
      json("a = [1\n2,\n3,]\nb = [\n  {x = 1}\n  {x = 2}\n]") -> """{"a":[1,2,3],"b":[{"x":1},{"x":2}]}""",
      json("a = \"\"\"x \"q\"\n\\n\"\"\"\"") -> """{"a":"x \"q\"\n\\n\""}""",
      json("a = \"x\\ty\"\nb = 1 2\nc = 1\"x\"\nd = 1e+3\ne = .5\nf = null") -> """{"a":"x\ty","b":"1 2","c":"1x","d":1000.0,"e":".5","f":null}""",
      json("a { b = 1, c = 1 }\na { b = 2 }\na.d = 3") -> """{"a":{"b":2,"c":1,"d":3}}""",
      json("a { b = 1 }\na = 5\na { c = 2 }") -> """{"a":{"c":2}}""",
      json("a = { x = 1 } { y = 2 }\nb = [1] [2, 3]") -> """{"a":{"x":1,"y":2},"b":[1,2,3]}""",
      json("[1, a, {b = 2}]") -> """[1,"a",{"b":2}]""")
  }

  test("references") {
    lines("",
      json("a = ${b.c}\nb { c = 5 }\nd = ${a}\" \"${b.c}s") -> """{"a":5,"b":{"c":5},"d":"5 5s"}""",
      json("base { x = 1, y = 1 }\nuse = ${base} { y = 2 }") -> """{"base":{"x":1,"y":1},"use":{"x":1,"y":2}}""",
      json("a = 1\na = ${?none}\nb = ${?none}\nc = [1, ${?none}]\nd = x${?none}") -> """{"a":1,"c":[1],"d":"x"}""",
      json("path = \"a\"\npath = ${path}\":b\"\npath = ${path}\":c\"") -> """{"path":"a:b:c"}""",
      json("a = [1]\na += 2\na += ${b}\nb = 3\nc += x") -> """{"a":[1,2,3],"b":3,"c":["x"]}""",
      json("a : { b : 1, c : ${a.b} }\na : { b : 2 }") -> """{"a":{"b":2,"c":2}}""",
      json("bar : { foo : 42, baz : ${bar.foo} }\nbar : { foo : 43 }") -> """{"bar":{"foo":43,"baz":43}}""",
      json("a : ${?a}foo") -> """{"a":"foo"}""",
      parsed("a = ${b}") -> "Err(there is no value for '${b}' (line 1, column 5))",
      parsed("a = ${b}\nb = ${a}").replace(".mapErr(_.message)", ".isErr") -> "true",
      s"Hocon.parse(${text("a = ${X_1}, b = ${X_2}\nX_2 = own")}, variables = Map(\"X_1\" -> \"one\", \"X_2\" -> \"two\"))?" -> """{"a":"one","b":"own","X_2":"own"}""",
      s"Hocon.parse(${text("a = ${?PATH}")})?" -> "{}",
      s"Hocon.parse(${text("a = ${?PATH}")}, environment = true)? != Hocon.parse(\"\")?" -> "true")
  }

  test("mistakes and limits") {
    val bomb = (1 to 12).map(i => s"a$i = [${List.fill(9)(s"$${a${i - 1}}").mkString(", ")}]\n").mkString("a0 = [x]\n", "", "")
    lines("",
      parsed("a = 1\nb = [1, 2\n").replace(".mapErr(_.message)", ".isErr") -> "true",
      parsed("a = x+y") -> "Err(a text with '+' needs quotes (line 1, column 6))",
      parsed("a = {} x") -> "Err(an object and a text can't stand next to each other (line 1, column 5))",
      s"Hocon.parse(${text(bomb)}).isErr" -> "true",
      s"Hocon.parse(${text("a = [[1]]")}, limits = HoconLimits(depth = 2)).isErr" -> "true",
      s"Hocon.parse(${text("a = [[1]]")}, limits = HoconLimits(depth = 3)).isErr" -> "false",
      s"Hocon.parse(${text("a = 1")}, limits = HoconLimits(bytes = 4)).isErr" -> "true",
      parsed("include \"x\"") -> "Err(this text can't include files. 'Hocon.load' and 'folder' allow it (line 1, column 1))")
  }

  test("types") {
    val setup =
      """record Server(host: String, port: Int = 80, tags: Vector[String] = Vector())
        |record All(wait: Duration, keep: Period, size: Long, list: Vector[Int], text: String, on: Bool, number: Double, server: Server, none: Int+)
        |record Wait(wait: Duration)
        |record Size(size: Int)
        |record Flag(on: Bool)
        |""".stripMargin
    def wait(value: String) = s"Hocon.read[Wait](${text(s"wait = $value")})?.wait"
    def size(value: String) = s"Hocon.read[Size](${text(s"size = $value")}).map(_.size).mapErr(_.message)"
    lines(setup,
      s"Hocon.read[All](${text("wait = 10s\nkeep = 2 weeks\nsize = 5 GB\nlist { 1 = 6, 0 = \"5\" }\ntext = 1.10\non = yes\nnumber = \"2.5\"\nserver.host = a")})?"
        -> "All(PT10S, P14D, 5000000000, Vector(5, 6), 1.10, true, 2.5, Server(a, 80, Vector()), None)",
      wait("500") -> "PT0.5S",
      wait("1.5 hours") -> "PT1H30M",
      wait("250 millis") -> "PT0.25S",
      wait("PT3M") -> "PT3M",
      size("1k") -> "Ok(1024)",
      size("2 kB") -> "Ok(2000)",
      size("0.5 MiB") -> "Ok(524288)",
      size("007") -> "Ok(7)",
      size("\"8080\"") -> "Ok(8080)",
      size("3 GB").replace(".mapErr(_.message)", ".isErr") -> "true",
      size("3 pigs").replace(".mapErr(_.message)", ".isErr") -> "true",
      s"Hocon.read[Flag](\"on = off\")?" -> "Flag(false)",
      s"Hocon.read[Server](${text("host = a\nport = many")}).mapErr(_.message)" -> "Err(port: expected a whole number, found \"many\" (line 2, column 8))",
      s"Hocon.read[Server](${text("host = a\nprot = 1")}, strict = true).isErr" -> "true")
  }

  test("all mistakes at once") {
    lines("record Server(host: String, port: Int = 80, wait: Duration)",
      s"Hocon.validate[Server](${text("host = [1]\nport = many\nwait = 10s")}).mapErr(_.map(_.message))" ->
        "Err(Vector(host: expected a text, found a list (line 1, column 8), port: expected a whole number, found \"many\" (line 2, column 8)))",
      s"Hocon.validate[Server](${text("host = a, wait = 10s")})" -> "Ok(Server(a, 80, PT10S))",
      s"Hocon.validate[Server](${text("a = [1")}).mapErr(_.size)" -> "Err(1)")
  }

  test("JSON itself stays strict") {
    lines("record Size(size: Int)\nrecord Name(name: String)",
      "Json.read[Size](\"{\\\"size\\\":\\\"5\\\"}\").isErr" -> "true",
      "Json.read[Size](\"{\\\"size\\\":\\\"5k\\\"}\").isErr" -> "true",
      "Json.read[Name](\"{\\\"name\\\":5}\").isErr" -> "true",
      "Json.read[Vector[Int]](\"{\\\"0\\\":5}\").isErr" -> "true",
      "Json.read[Size](\"{\\\"size\\\":007}\").isErr" -> "true")
  }

  test("files") {
    val files = folder(
      "app.conf" -> "include \"defaults\"\nname = shop\nhttp { include \"more/http\", port = 9000 }\ninclude \"none\"\nhome = ${HOME_OF_SHOP}\n",
      "defaults.conf" -> "http { host = localhost, port = 80 }\nname = none\n",
      "defaults.json" -> "{\"name\": \"json\", \"json\": true}",
      "more/http.conf" -> "path = /x\nurl = ${path}/y\ninclude \"tags\"\n",
      "more/tags.conf" -> "tags = [a, b]\n",
      "round.conf" -> "a = 1\ninclude \"round.conf\"\n",
      "required.conf" -> "include required(\"none\")\n",
      "wrong.conf" -> "include \"bad\"\n",
      "bad.conf" -> "a = 1\nb = \n")
    def load(name: String) = s"Hocon.load[Json](\"$files/$name\", variables = Map(\"HOME_OF_SHOP\" -> \"/home\"))"
    lines("",
      s"${load("app.conf")}?" -> """{"name":"shop","json":true,"http":{"host":"localhost","port":9000,"path":"/x","url":"/x/y","tags":["a","b"]},"home":"/home"}""",
      s"${load("round.conf")}.isErr" -> "true",
      s"${load("required.conf")}.mapErr(_.message)" -> s"Err(there is no file 'none' in '$files/required.conf' (line 1, column 18))",
      s"${load("wrong.conf")}.mapErr(_.message)" -> s"Err(expected a value in '$files/bad.conf' (line 3, column 1))",
      s"${load("nothing.conf")}.isErr" -> "true",
      s"Hocon.parse(${text("include \"more/tags\"\nb = 1")}, folder = Some(\"$files\"))?" -> """{"tags":["a","b"],"b":1}""")
  }

  test("writing") {
    lines("record Server(host: String, port: Int, tags: Vector[String], note: String+)\nrecord All(name: String, servers: Vector[Server], main: Server)\nfn server(): Server = Server(\"a.b\", 80, Vector(\"x\", \"on\"), None)",
      "All(\"\\${x}\\ny\", Vector(server()), server()).toHocon()" ->
        "name = \"\"\"${x}\ny\"\"\"\nservers = [\n  {\n    host = \"a.b\"\n    port = 80\n    tags = [\"x\", \"on\"]\n  }\n]\nmain {\n  host = \"a.b\"\n  port = 80\n  tags = [\"x\", \"on\"]\n}\n",
      "Hocon.read[All](All(\"\\${x}\\ny\", Vector(server()), server()).toHocon())? == All(\"\\${x}\\ny\", Vector(server()), server())" -> "true",
      "Vector(1, 2).toHocon()" -> "[1, 2]\n")
    stops("", "  print(5.toHocon())\n", "only an object or a list can be a text in HOCON")
  }

  test("changing a text") {
    val config = "# top\na = 1 // one\nb { c = 2, d = 3 }\nb.c = 5 # again\n\nserver {\n  host = x\n  # last\n}\nl = [1, 2, 3]\ns = ${a}\ninclude \"y\"\n"
    lines(s"fn change(f: HoconDocument => HoconDocument): Result[HoconDocument, JsonError] = Ok(f(HoconDocument.parse(${text(config)})?))",
      "change(_.set(_.a, 2).set(_.b.c, 9).set(_.server.port, 80))?" ->
        "# top\na = 2 // one\nb { d = 3 }\nb.c = 9 # again\n\nserver {\n  host = x\n  # last\n  port = 80\n}\nl = [1, 2, 3]\ns = ${a}\ninclude \"y\"\n",
      "change(_.remove(_.b).remove(_.l[1]).remove(_.server.host).remove(_.none))?" ->
        "# top\na = 1 // one\n\nserver {\n  # last\n}\nl = [1, 3]\ns = ${a}\ninclude \"y\"\n",
      "change(_.set(_.s, Vector(1)))?.has(_.s)" -> "true",
      "change(_.remove(_.s))?.has(_.s)" -> "false",
      "HoconDocument.parse(\"a = [\").isErr" -> "true")
    stops("", "  print(HoconDocument.parse(\"a = 1\")?.set(_.each, 2))\n", "stands for several places")
  }
