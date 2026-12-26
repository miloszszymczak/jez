package jez

import java.nio.file.{Files, Path}

import jez.ProjectFile.{Fields, Items, Text, Value}

/** `project.jp`, and the commands for projects. */
class ProjectSuite extends munit.FunSuite:

  private def read(text: String): Either[String, Project] =
    Project.parse(Path.of("/project"), text).left.map(_.render("project.jp", text))

  private def show(value: Value): String = value match
    case Text(text, _)     => text
    case Items(values, _)  => values.map(show).mkString("[", ",", "]")
    case Fields(fields, _) => fields.map(field => s"${field.name}=${show(field.value)}").mkString("{", ",", "}")
    case other             => other.toString

  test("the format") {
    val text =
      """// comment
        |a = one two  # comment
        |b: "x # y", c.d = 1
        |c { e = [1, "2"
        |  three four
        |  { f = "\u017c\n" } ] }
        |g = ${c.d}-${b}.${?nothing}z
        |h = ${c}
        |c.i = https://example.org/a b
        |j = ""
        |""".stripMargin
    assertEquals(ProjectFile.parse(text).map(show), Right("{a=one two,b=x # y,c={d=1,e=[1,2,three four,{f=ż\n}],i=https://example.org/a b},g=1-x # y.z,h={d=1,e=[1,2,three four,{f=ż\n}],i=https://example.org/a b},j=}"))
    assertEquals(ProjectFile.parse("{ a = 1 }\n").map(show), Right("{a=1}"))
  }

  test("a whole file") {
    val text = "name = shop\nversion = 1.2.0\nmain = code/start.jez\nlicense = MIT\nfolders { source = code }"
    val project = read(text).toOption.get
    val folder = Path.of("/project")
    assertEquals(project, Project(folder, "shop", "1.2.0", Some(folder.resolve("code/start.jez")), folder.resolve("code"), folder.resolve("test"), Nil, text))
  }

  for (text, line, error) <- List(
      ("nme = a", 1, "1: a project has no 'nme'. It can have 'name', 'version', 'description', 'license', 'main', 'folders', 'dependencies', 'sql' and 'native'"),
      ("version = 1.0.0", 1, "1: a project needs a name, as in 'name = shop'"),
      ("name = Shop", 1, "8: a name has small letters, digits, '-' and '_', and starts with a letter"),
      ("name = shop\nversion = 1", 2, "11: a version has three numbers, as in 1.2.0"),
      ("name = shop\nmain = main.jez", 2, "8: 'main' has to be in the folder 'src'"),
      ("name = shop\nmain = src/main.txt", 2, "8: the name of a source file ends in .jez"),
      ("name = shop\nfolders.source = ../x", 2, "18: this has to be inside the folder of the project"),
      ("name = shop\nname = b", 2, "1: 'name' is defined twice"),
      ("name = \"shop", 1, "8: this text is never closed"),
      ("name = [a", 1, "8: the list is never closed"),
      ("name = [a]", 1, "8: this needs a text"),
      ("name = ${x}", 1, "8: there is no 'x' in this file"),
      ("name = ${name}", 1, "8: 'name' needs itself"),
      ("name shop", 1, "6: expected '=' or '{' after 'name'"),
      ("name = a }", 1, "10: expected a new line or ','"),
      ("name =", 1, "7: expected a value")
    )
  do
    test(s"error: ${text.replace("\n", "; ")}") {
      assertEquals(read(text).left.getOrElse("").linesIterator.next(), s"project.jp:$line:$error")
    }

  private val folder = FunFixture[Path](
    setup = _ => Files.createTempDirectory("jez-project"),
    teardown = folder => folder.toFile.listFiles.foreach(delete)
  )
  private def delete(file: java.io.File): Unit =
    Option(file.listFiles).foreach(_.foreach(delete))
    file.delete(): Unit

  private def write(folder: Path, files: (String, String)*): Unit =
    for (name, text) <- files do
      Files.createDirectories(folder.resolve(name).getParent)
      Files.writeString(folder.resolve(name), text)

  private val none = Map("" -> Modules.Module(Path.of(""), Map.empty))

  /** Checks all files of a project, as `jez check` does. */
  private def check(folder: Path): Either[String, Unit] =
    Project.read(folder).flatMap { project =>
      val files = Project.files(project.source) ++ Project.files(project.test)
      Compiler().checkFiles(Modules(project, none).files(withTests = true), files.map(_._2).distinct)
    }.left.map(_.replace(folder.toRealPath().toString + "/", "").replace(folder.toString + "/", ""))

  folder.test("a new project runs") { folder =>
    val shop = folder.resolve("shop")
    assertEquals(Project.create(shop), Right(()))
    assertEquals(Project.create(shop).isLeft, true)
    assertEquals(Project.create(folder.resolve("My Shop")).isLeft, true)
    assertEquals(Project.around(shop.resolve("src")), Some(shop))
    assertEquals(check(shop), Right(()))
    val project = Project.read(shop).toOption.get
    val executable = folder.resolve("program")
    val main = project.main.get
    assertEquals(Compiler().compile("main.jez", Files.readString(main), lower.BuildMode.Development, executable, Modules(project, none).files(withTests = false)), Right(()))
    val process = ProcessBuilder(executable.toString).start()
    assertEquals(String(process.getInputStream.readAllBytes()), "Hello, jez!\n")
  }

  folder.test("tests belong to the packages of the source") { folder =>
    write(folder,
      "project.jp" -> "name = shop",
      "src/orders/Order.jez" -> "import money.format\nrecord Order(total: Double)\nprivate fn limit(): Double = 100.0\nfn show(order: Order): String = format(order.total)\n",
      "src/money/m.jez" -> "fn format(x: Double): String = \"$x\"\n",
      "test/orders/OrderTest.jez" -> "fn isRight(): Bool = limit() == 100.0 && show(Order(1.0)) == \"1.0\"\n"
    )
    assertEquals(check(folder), Right(()))
    // Nothing uses this file.
    write(folder, "src/money/unused.jez" -> "fn wrong(): Int = \"a\"\n")
    assertEquals(check(folder), Left("src/money/unused.jez:1:19: expected Int, found String\nfn wrong(): Int = \"a\"\n                  ^"))
  }

  folder.test("check looks at the code of functions, also without a program") { folder =>
    val generic = "fn pair[T](x: T): Vector[T] = Vector(x, x)\nclass Box[T](vl x: T) { fn twice: Vector[T] = pair(x) }\nfn largest[T: Ordered[T]](a: T, b: T): T = if (a < b) b else a\n"
    write(folder, "project.jp" -> "name = boxes", "src/boxes.jez" -> generic)
    assertEquals(check(folder), Right(()))
    write(folder, "src/risky.jez" -> "fn risky[T](x: T): Int = {\n  vl seen = MtVector(x)\n  Future { seen.size }.await()\n}\n")
    assertEquals(check(folder).left.map(_.linesIterator.next()), Left("src/risky.jez:3:3: a Future can't use 'seen', because the content of MtVector[Int] can change"))
  }
