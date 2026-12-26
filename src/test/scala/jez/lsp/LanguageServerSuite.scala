package jez.lsp

import java.nio.file.{Files, Path}

import scala.language.implicitConversions

import jez.lsp.Json.{obj, given}

/** The answers of `jez lsp` to an editor. */
class LanguageServerSuite extends munit.FunSuite:

  private val editor = FunFixture[Editor](
    setup = _ => Editor(Files.createTempDirectory("jez-lsp").toRealPath()),
    teardown = editor =>
      assertEquals(editor.logs.toList, Nil)
      assertEquals(editor.close(), 0)
      delete(editor.folder.toFile)
  )
  private def delete(file: java.io.File): Unit =
    Option(file.listFiles).foreach(_.foreach(delete))
    file.delete(): Unit

  private val shop =
    """import orders.{Order, total}
      |
      |// Somebody who buys.
      |record User(id: Int, name: String) {
      |  // How to greet them.
      |  fn greeting(word: String = "Hello"): String = "$word, $name!"
      |}
      |
      |enum Color {
      |  case Red
      |  case Mixed(parts: Int)
      |}
      |
      |fn main(): Unit = {
      |  vl user = User(1, name = "Ann")
      |  mt sum = 0
      |  for (order : List(Order(1, 2.5))) sum += order.id
      |  print("${user.greeting(word = "Hi")} $sum")
      |  vl names = List(user).map(one => one.name)
      |  vl text = total(List(Order(1, 2.5))).toString
      |  Color.Mixed(3) match {
      |    case Red      => ()
      |    case Mixed(n) => print("$n $text $names")
      |  }
      |}
      |""".stripMargin
  private val orders =
    """record Order(id: Int, price: Double)
      |
      |fn total(orders: List[Order]): Double = orders.map(_.price).sum
      |""".stripMargin

  private def project(editor: Editor): Unit =
    editor.write("project.jp", "name = shop\n")
    editor.write("src/orders/orders.jez", orders)
    editor.open("src/main.jez", shop)

  /** `text` with a `|` behind the first place of `before`. */
  private def after(text: String, before: String): String =
    val at = text.indexOf(before) + before.length
    assert(at >= before.length, before)
    text.patch(at, "|", 0)

  private def hover(editor: Editor, file: String, text: String): String =
    editor.ask("hover", file, text).toOption.get("contents")("value").text.getOrElse("").replace("```jez\n", "").replace("\n```", "")

  editor.test("errors come and go") { editor =>
    project(editor)
    assertEquals(editor.errorsIn("src/main.jez"), Nil)
    editor.change("src/main.jez", shop.replace("order.id", "order.idd").replace("sum = 0", "sum = )"))
    assertEquals(editor.errorsIn("src/main.jez"), List("16:12: expected an expression, found ')'"))
    editor.change("src/main.jez", shop.replace("order.id", "order.idd"))
    assertEquals(editor.errorsIn("src/main.jez"), List("17:44: Order has no member 'idd'"))
    editor.open("src/orders/orders.jez", orders.replace("id: Int", "number: Int"))
    assertEquals(editor.errorsIn("src/main.jez").map(_.takeWhile(_ != ' ')), List("17:44:"))
    editor.change("src/orders/orders.jez", orders.replace("Double =", "Int ="))
    assertEquals(editor.errorsIn("src/orders/orders.jez").length, 1)
    editor.change("src/orders/orders.jez", orders.replace("id:", "idd:"))
    assertEquals(editor.errorsIn("src/main.jez"), Nil)
    assertEquals(editor.shown("src/orders/orders.jez"), Nil)
  }

  editor.test("a file without a project") { editor =>
    editor.open("one.jez", "fn main(): Unit = print(x)\n")
    assertEquals(editor.errorsIn("one.jez"), List("1:25: 'x' is not defined"))
    editor.change("one.jez", "fn main(): Unit = print(1)\n")
    assertEquals(editor.errorsIn("one.jez"), Nil)
  }

  editor.test("a wrong project") { editor =>
    project(editor)
    editor.open("project.jp", "name = shop\nmain = 5\nfoo = 3\n")
    assertEquals(editor.errorsIn("project.jp").map(_.take(28)), List("3:1: a project has no 'foo'."))
  }

  editor.test("hover") { editor =>
    project(editor)
    def shown(before: String) = hover(editor, "src/main.jez", after(shop, before))
    assertEquals(shown("vl us"), "vl user: User")
    assertEquals(shown("vl names"), "vl names: List[String]")
    assertEquals(shown("mt su"), "mt sum: Int")
    assertEquals(shown("user = Us"), "record User(id: Int, name: String)\n\nSomebody who buys.")
    assertEquals(shown("user.gree"), "fn greeting(word: String = ...): String\n\nHow to greet them.")
    assertEquals(shown("$na"), "vl name: String")
    assertEquals(shown("vl text = to"), "fn total(orders: List[Order]): Double")
    assertEquals(shown("greeting(wo"), "vl word: String")
    assertEquals(shown("one => one.na"), "vl name: String")
    assertEquals(shown("    case Mix"), "case Color.Mixed(parts: Int)")
    assert(shown("List(user).ma").startsWith("fn map[B](f: T => B): "), shown("List(user).ma"))
  }

  editor.test("definitions and references") { editor =>
    project(editor)
    def target(before: String) =
      val found = editor.ask("definition", "src/main.jez", after(shop, before)).toOption.get
      Path.of(java.net.URI(found("uri").text.get)).getFileName.toString + ":" + editor.place(found("range"))
    assertEquals(target("print(\"${us"), "main.jez:15:6")
    assertEquals(target("List(Ord"), "orders.jez:1:8")
    assertEquals(target("import orders.{Order, to"), "orders.jez:3:4")
    assertEquals(target("order.i"), "orders.jez:1:14")
    assertEquals(target("user.gre"), "main.jez:6:6")
    assert(target("List(user).ma").startsWith("library.jez:"))
    val library = editor.ask("definition", "src/main.jez", after(shop, "List(user).ma")).toOption.get("uri")
    assertEquals(editor.request("textDocument/documentSymbol", obj("textDocument" -> obj("uri" -> library))), Right(Json.Null))
    def references(before: String) =
      editor.ask("references", "src/main.jez", after(shop, before)).toOption.get.items.map(one => one("uri").text.get.split('/').last.take(1) + editor.place(one("range"))).mkString(" ")
    assertEquals(references("vl user"), "m15:6 m18:12 m19:19")
    assertEquals(references("import orders.{Ord"), "m1:16 m17:21 m20:24 o1:8 o3:23")
    assertEquals(references("User(1, na"), "m4:22 m6:58 m15:21 m19:40")
    assertEquals(editor.ask("documentHighlight", "src/main.jez", after(shop, "mt su")).toOption.get.items.map(one => editor.place(one("range"))).mkString(" "), "16:6 17:37 18:41")
  }

  editor.test("symbols") { editor =>
    project(editor)
    def names(all: Vector[Json]): String = all.map { one =>
      val inside = names(one("children").items)
      one("name").text.get + (if inside.isEmpty then "" else s"($inside)")
    }.mkString(" ")
    assertEquals(names(editor.request("textDocument/documentSymbol", editor.document("src/main.jez")).toOption.get.items), "User(greeting) Color(Red Mixed) main")
  }

  editor.test("symbols of the whole project") { editor =>
    project(editor)
    def found(query: String) = editor.request("workspace/symbol", obj("query" -> query)).toOption.get.items.toList.map { one =>
      s"${one("containerName").text.fold("")(_ + ".")}${one("name").text.get} ${one("location")("uri").text.get.split('/').last}:${editor.place(one("location")("range"))}"
    }
    assertEquals(found("order"), List("Order orders.jez:1:8"))
    assertEquals(found("grt"), List("User.greeting main.jez:6:6"))
    assertEquals(found("").length, 8)
    assertEquals(found("xyz"), Nil)
  }

  /** The names that a completion offers at `|`, with some of `wanted`. */
  private def offered(editor: Editor, text: String, wanted: String*): String =
    editor.change("src/main.jez", text)
    val found = editor.ask("completion", "src/main.jez", text).toOption.get.items
    found.filter(one => wanted.isEmpty || wanted.contains(one("label").text.get)).map(one => one("label").text.get + Option(one("detail").text.get).filter(_.nonEmpty).fold("")(" " + _)).sorted.mkString("; ")

  editor.test("completion") { editor =>
    project(editor)
    def at(line: String) = shop.replace("  vl names", s"  $line\n  vl names")
    assertEquals(offered(editor, at("user.|")), "copy fn copy(...): User; greeting fn greeting(word: String): String; id Int; name String; toString String")
    assertEquals(offered(editor, at("user.na|me.size")), "copy fn copy(...): User; greeting fn greeting(word: String): String; id Int; name String; toString String")
    assertEquals(offered(editor, at("vl x = |"), "user", "sum", "names", "total", "User", "Some", "Color", "if"), "Color; Some (value: Int); User; if; sum Int; total fn total(orders: List[Order]): Double; user User".replace("Some (value: Int)", "Some (value: T)"))
    assertEquals(offered(editor, at("Color.|")), "Mixed (parts: Int); Red")
    assertEquals(offered(editor, at("vl x: Us|"), "User", "Int", "Color", "user"), "Color; Int; User")
    assertEquals(offered(editor, at("print(\"${user.|}\")"), "name"), "name String")
    assertEquals(offered(editor, at("Color.Red match { case | }"), "Red", "Mixed"), "Mixed (parts: Int); Red")
    assertEquals(offered(editor, at("print(\"a|\")")), "")
    assertEquals(offered(editor, at("// us|")), "")
    assertEquals(offered(editor, at("1.|"), "toLong", "toInt", "abs"), "toLong Long")
    assertEquals(offered(editor, at("\"a\".|"), "size", "trim", "_get"), "size Int; trim fn trim: String")
    assertEquals(offered(editor, "import or|\n" + shop, "orders", "jez"), "jez; orders")
    assertEquals(offered(editor, "import orders.|\n" + shop), "Order; total")
    assertEquals(offered(editor, "import jez.time.{Date, |}\n" + shop, "Instant", "sleep", "_wait"), "Instant; sleep")
    assertEquals(offered(editor, shop.replace("\"$word", "\"$na|"), "name", "word", "greeting"), "greeting fn greeting(word: String): String; name String; word String")
  }

  private val mail =
    """trait Mailer { fn send(to: String): Unit }
      |record Settings(name: String)
      |@service
      |class Smtp(settings: Settings) extends Mailer { fn send(to: String): Unit = () }
      |""".stripMargin

  editor.test("a native package") { editor =>
    val folder = Path.of("packages/avro").toAbsolutePath
    editor.write("project.jp", s"name = shop\ndependencies { avro { folder = \"$folder\" } }\n")
    val text = "import avro.*\n\nrecord User(id: Int)\n\nfn main(): Unit = print(User(1).toAvro)\n"
    editor.open("src/main.jez", text)
    assertEquals(editor.errorsIn("src/main.jez"), Nil)
    val found = editor.ask("definition", "src/main.jez", after(text, ").toAv")).toOption.get
    assertEquals(found("uri").text, Some(folder.resolve("src/avro.jez").toUri.toString))
    assertEquals(offered(editor, "import av|\n", "avro"), "avro")
    assertEquals(offered(editor, "import avro.|\n", "Avro", "AvroCodec", "_readAvro", "toAvro"), "Avro; AvroCodec; toAvro")
  }

  editor.test("from a parameter to its service") { editor =>
    val main =
      """import mail.{Mailer, Settings}
        |class Clock
        |@service
        |fn clock(mailer: Mailer): Clock = Clock()
        |@service
        |class App(mailer: Mailer, clock: Clock, all: List[Mailer], settings: Settings, retries: Int = 3) {
        |  fn start(): Unit = mailer.send("a")
        |}
        |fn main(): Unit = inject[App](Settings("shop")).start()
        |""".stripMargin
    editor.write("project.jp", "name = shop\n")
    editor.write("src/mail/smtp.jez", mail)
    editor.write("test/app.jez", "import mail.{Mailer, Settings}\nclass Fake extends Mailer { fn send(to: String): Unit = () }\n@test\nfn starts(): Unit = inject[App](Fake(), Settings(\"x\")).start()\n")
    editor.open("src/main.jez", main)
    def targets(before: String) = editor.ask("implementation", "src/main.jez", after(main, before)).toOption.get.items.toList.map { one =>
      s"${one("uri").text.get.stripPrefix(editor.folder.toUri.toString)}:${editor.place(one("range"))}"
    }
    assertEquals(editor.errorsIn("src/main.jez"), Nil)
    assertEquals(editor.shown("test/app.jez"), Nil)
    val (smtp, fake, passed) = ("src/mail/smtp.jez:4:7", "test/app.jez:2:7", "test/app.jez:4:33")
    assertEquals(targets("class App(mail"), List(smtp, passed))
    assertEquals(targets("Mailer, clo"), List("src/main.jez:4:4"))
    assertEquals(targets("clock(mail"), List(smtp, passed))
    assertEquals(targets("Clock, al"), List(smtp, passed))
    assertEquals(targets("Unit = mail"), List(smtp, passed))
    assertEquals(targets("[Mailer], sett").take(1), List("src/main.jez:9:31"))
    assertEquals(targets("Settings, retr"), Nil)
    assertEquals(targets("App(mailer: Mai"), List(smtp, fake))
    assertEquals(targets("mailer.se"), List("src/mail/smtp.jez:4:52", "test/app.jez:2:32"))
    assertEquals(hover(editor, "src/main.jez", after(main, "@serv")), "`inject` creates it and passes it to the parameters that it fits")
    assertEquals(
      hover(editor, "src/main.jez", after(main, "= inj")).replace(editor.folder.toString + "/", ""),
      """|```
         |inject[App]
         |  1. Smtp (src/mail/smtp.jez:3:1)
         |       settings: Settings = the passed Settings
         |  2. clock (src/main.jez:3:1), a function for a Clock
         |       mailer: Mailer = Smtp
         |  3. App (src/main.jez:5:1)
         |       mailer: Mailer = Smtp
         |       clock: Clock = clock
         |       all: List[Mailer] = Smtp
         |       settings: Settings = the passed Settings
         |       retries: Int = the default value, because nothing else fits""".stripMargin
    )
    // Without an answer to which one, both are worth a look.
    editor.change("src/main.jez", main + "@service\nclass Other extends Mailer { fn send(to: String): Unit = () }\n")
    assertEquals(targets("class App(mail"), List(smtp, "src/main.jez:11:7", passed))
  }

  editor.test("completion of annotations") { editor =>
    editor.write("project.jp", "name = shop\n")
    editor.open("src/main.jez", "")
    def at(text: String, wanted: String*) = offered(editor, text, wanted*)
    val all = "alias; cookie; decimal; delete; get; header; name; names; patch; path; post; put; service; skip; table; tag; test"
    assertEquals(at("@se|\nclass A"), "path; service")
    assertEquals(at("@|\nobject A"), "service")
    assertEquals(at("@service @|\nclass A"), "path; service")
    assertEquals(at("@|\nfn f(): Int = 1"), "delete; get; patch; post; put; service; test")
    assertEquals(at("record A(@| x: Int)"), "alias; decimal; name; skip")
    assertEquals(at("fn f(): Int = 1\n@|"), all)
    assertEquals(at("// @|"), "")
    assertEquals(at("fn f(): String = \"a@|\""), "")
    assertEquals(at("fn main(): Unit = inj|", "inject"), "inject inject[T](values)")
  }

  editor.test("help with arguments") { editor =>
    project(editor)
    def help(line: String) =
      val text = shop.replace("  vl names", s"  $line\n  vl names")
      editor.change("src/main.jez", text)
      val found = editor.ask("signatureHelp", "src/main.jez", text).toOption.get
      if found == Json.Null then "" else s"${found("signatures").items.head("label").text.get} ${found("activeParameter").int.get}"
    assertEquals(help("Order(|)"), "Order(id: Int, price: Double) 0")
    assertEquals(help("Order(1, |)"), "Order(id: Int, price: Double) 1")
    assertEquals(help("Order(price = |)"), "Order(id: Int, price: Double) 1")
    assertEquals(help("Order(1, 2|"), "Order(id: Int, price: Double) 1")
    assertEquals(help("Order(total(|), 2.0)"), "total(orders: List[Order]) 0")
    assertEquals(help("vl a = | 1"), "")
  }

  editor.test("rename") { editor =>
    project(editor)
    val texts = Map("src/main.jez" -> shop, "src/orders/orders.jez" -> orders)
    def renamed(before: String, name: String): Either[String, Map[String, String]] =
      editor.ask("rename", "src/main.jez", after(shop, before), "newName" -> name).map(edit => texts ++ editor.applied(edit, texts))
    assertEquals(renamed("vl us", "person").map(_("src/main.jez")), Right(shop.replace("user", "person")))
    val order = renamed("import orders.{Ord", "Purchase").toOption.get
    assertEquals(order("src/main.jez"), shop.replace("Order", "Purchase"))
    assertEquals(order("src/orders/orders.jez"), orders.replace("Order", "Purchase"))
    assertEquals(renamed("User(1, na", "label").map(_("src/main.jez")), Right(shop.replace("name: String", "label: String").replace("$name!", "$label!").replace("name =", "label =").replace("one.name", "one.label")))
    assertEquals(renamed("vl us", "sum"), Left("'sum' doesn't work here: 'sum' is defined twice in this block"))
    assertEquals(renamed("vl us", "1a"), Left("'1a' can't be a name"))
    assertEquals(renamed("List(user).ma", "each"), Left("this is a part of the library"))
    assertEquals(renamed("fn ma", "start"), Left("a program starts with 'main'"))
  }

  editor.test("rename of methods that belong together") { editor =>
    val text =
      """trait Shape {
        |  fn area: Double
        |}
        |record Square(side: Double) extends Shape {
        |  fn area: Double = side * side
        |}
        |record Plain(area: Double) extends Shape
        |vl limit = 3.0
        |fn big(s: Shape): Bool = {
        |  vl other = 1.0
        |  s.ar|ea > limit + other
        |}
        |fn main(): Unit = print(big(Square(2.0)))
        |""".stripMargin
    val plain = text.replace("|", "")
    editor.open("one.jez", text)
    def renamed(text: String, name: String) = editor.ask("rename", "one.jez", text, "newName" -> name).map(editor.applied(_, Map("one.jez" -> plain))("one.jez"))
    assertEquals(renamed(text, "size"), Right(plain.replace("area", "size")))
    assertEquals(renamed(after(plain, "vl oth"), "limit"), Left("'limit' already stands for something else here"))
  }

  editor.test("rename of a field in paths") { editor =>
    val text =
      """record Place(city: String, name: String)
        |record User(name: String, home: Place)
        |fn main(): Unit = {
        |  vl user = User("Ann", Place("Gdynia", "sea"))
        |  print(user.copy(home.name = user.name, name = "Eve") match { case User(name, home) => "$name ${home.name}" })
        |}
        |""".stripMargin
    editor.open("one.jez", text)
    val found = editor.ask("rename", "one.jez", after(text, "copy(home.na"), "newName" -> "label").map(editor.applied(_, Map("one.jez" -> text))("one.jez"))
    assertEquals(found, Right(text.replace("name: String)\n", "label: String)\n").replace("home.name", "home.label")))
  }

  editor.test("hints and colors") { editor =>
    project(editor)
    val range = obj("start" -> obj("line" -> 0, "character" -> 0), "end" -> obj("line" -> 99, "character" -> 0))
    val hints = editor.request("textDocument/inlayHint", obj("textDocument" -> editor.document("src/main.jez")("textDocument"), "range" -> range)).toOption.get.items
    assertEquals(hints.map(one => s"${one("position")("line").int.get + 1}${one("label").text.get}").mkString(" "), "19: List[String] 19: User 20: String")
    val data = editor.request("textDocument/semanticTokens/full", editor.document("src/main.jez")).toOption.get("data").items.map(_.int.get)
    assertEquals(data.length % 5, 0)
    // `Order` in the import, and `total` after it
    assertEquals(data.take(10).toList, List(0, 15, 5, 1, 0, 0, 7, 5, 9, 0))
  }

  /** The titles of the fixes at `|`, and the text after the first one. */
  private def fixed(editor: Editor, text: String): (List[String], String) =
    editor.open("src/main.jez", text)
    val position = editor.positionIn(text)
    val found = editor.request("textDocument/codeAction", obj("textDocument" -> editor.document("src/main.jez")("textDocument"), "range" -> obj("start" -> position, "end" -> position), "context" -> obj())).toOption.get.items
    val plain = text.replace("|", "")
    (found.map(_("title").text.get).toList, found.headOption.fold("")(one => editor.applied(one("edit"), Map("src/main.jez" -> plain))("src/main.jez")))

  editor.test("fixes") { editor =>
    editor.write("project.jp", "name = shop\n")
    editor.write("src/orders/orders.jez", orders + "private fn hidden(): Int = 1\nextension (x: Int) { fn doubled: Int = x * 2 }\n")
    assertEquals(fixed(editor, "fn main(): Unit = print(Ord|er(1, 2.0))\n"), (List("Import orders.Order"), "import orders.Order\n\nfn main(): Unit = print(Order(1, 2.0))\n"))
    assertEquals(fixed(editor, "import orders.Order as O\nfn main(): Unit = print(tot|al(List(O(1, 2.0))))\n"), (List("Import orders.total"), "import orders.{Order as O, total}\nfn main(): Unit = print(total(List(O(1, 2.0))))\n"))
    assertEquals(fixed(editor, "import orders.Order\nfn main(): Unit = sle|ep(1.seconds)\n")._2, "import orders.Order\nimport jez.time.sleep\nfn main(): Unit = sleep(1.seconds)\n")
    assertEquals(fixed(editor, "fn main(): Unit = print(1.doubl|ed)\n")._2, "import orders.doubled\n\nfn main(): Unit = print(1.doubled)\n")
    assertEquals(fixed(editor, "fn main(): Unit = print(hid|den())\n"), (Nil, ""))
    val color = "enum Color {\n  case Red\n  case Mixed(parts: Int)\n  case Blue\n}\n"
    assertEquals(
      fixed(editor, color + "fn f(c: Color): Unit =\n  c ma|tch {\n    case Red => ()\n  }\n"),
      (List("Add the missing cases"), color + "fn f(c: Color): Unit =\n  c match {\n    case Red => ()\n    case Mixed(parts) => ()\n    case Blue => ()\n  }\n")
    )
    assertEquals(fixed(editor, color + "fn f(): Unit = print(Re|d)\n"), (List("Write 'Color.Red'"), color + "fn f(): Unit = print(Color.Red)\n"))
    val shape = "trait Shape {\n  fn area: Double\n  fn scaled(by: Double): Shape\n  fn name: String = \"shape\"\n}\n"
    assertEquals(
      fixed(editor, shape + "record Squ|are(side: Double) extends Shape\n"),
      (List("Add the missing methods"), shape + "record Square(side: Double) extends Shape {\n  fn area: Double = ()\n  fn scaled(by: Double): Shape = ()\n}\n")
    )
    assertEquals(
      fixed(editor, shape + "record Squ|are(side: Double) extends Shape {\n  fn area: Double = side\n}\n"),
      (List("Add 'fn scaled(by: Double): Shape'"), shape + "record Square(side: Double) extends Shape {\n  fn area: Double = side\n  fn scaled(by: Double): Shape = ()\n}\n")
    )
    assertEquals(
      fixed(editor, shape + "class A extends Shape {\n  fn area: Double = 1.0\n  fn scaled(by: Double): Shape = this\n  |fn name: String = \"a\"\n}\n"),
      (List("Add 'override'"), shape + "class A extends Shape {\n  fn area: Double = 1.0\n  fn scaled(by: Double): Shape = this\n  override fn name: String = \"a\"\n}\n")
    )
  }

  editor.test("formatting") { editor =>
    editor.open("one.jez", "fn main():Unit={\nprint( 1 )\n}")
    val edits = editor.request("textDocument/formatting", editor.document("one.jez")).toOption.get.items
    assertEquals(edits.map(_("newText").text.get).toList, List("fn main(): Unit = {\n  print(1)\n}\n"))
    editor.change("one.jez", "fn main(: Unit")
    assertEquals(editor.request("textDocument/formatting", editor.document("one.jez")).map(_.items.length), Right(0))
  }

  test("JSON") {
    val text = """{"a":[1,-2.5,true,null,"x\n\"é\\"],"b":{}}"""
    assertEquals(Json.parse(text).show, text)
    assertEquals(Json.parse(" { \"a\" : [ ] , \"b\" : \"\\u00e9\\/\" } ").show, """{"a":[],"b":"é/"}""")
    intercept[Json.Problem](Json.parse("{\"a\":1"))
  }
