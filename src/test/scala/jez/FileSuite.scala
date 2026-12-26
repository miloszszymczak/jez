package jez

import java.nio.file.{Files, Path}

import jez.lower.BuildMode

/** `jez.io`. */
class FileSuite extends ProgramChecks:

  private val folder = FunFixture[Path](
    _ => Files.createTempDirectory("jez-files"),
    folder =>
      Files.list(folder).forEach(Files.delete(_))
      Files.delete(folder)
  )

  /** Runs the code in `main` with a function that gives the path of a file in the folder. */
  private def testFiles(name: String, body: String)(before: Path => Unit)(expected: String*)(after: Path => Unit)(using munit.Location): Unit =
    folder.test(name) { folder =>
      val source = s"import jez.io.File\nfn at(name: String): String = \"$folder/$$name\"\n$body"
      for mode <- BuildMode.values do
        before(folder)
        val outcome = run(source, mode)
        assertEquals(outcome.copy(output = outcome.output.replace(folder.toString, "...")), Outcome(0, lines(expected), ""), mode)
        after(folder)
    }

  private val show = "fn show[T](result: Result[T, Error]): Unit = result match { case Ok(value) => print(\"ok $value\"); case Err(e) => print(e.message) }\n"

  testFiles(
    "a file is copied",
    """fn copy(): Result[Unit, Error] = {
      |  vl text = File(at("a")).read()?
      |  File(at("b")).write(text)?
      |  Ok(())
      |}
      |fn main(): Unit = print(copy().isOk)""".stripMargin
  )(folder => Files.writeString(folder.resolve("a"), "żółw\r\n\u0000🐢"): Unit)("true") { folder =>
    assertEquals(Files.readString(folder.resolve("b")), "żółw\r\n\u0000🐢")
  }

  testFiles(
    "the first 'write' replaces the content, later ones add to it, and 'close' starts over",
    s"""${show}fn main(): Unit = {
       |  vl file = File(at("a"))
       |  show(file.read())
       |  for (i : 1 to 3) show(file.write("$$i,"))
       |  show(file.read())
       |  file.close()
       |  show(file.write(""))
       |  show(file.read())
       |  print(file.path == at("a"))
       |}""".stripMargin
  )(folder => Files.writeString(folder.resolve("a"), "old"): Unit)("ok old", "ok ()", "ok ()", "ok ()", "ok 1,2,3,", "ok ()", "ok ", "true")(_ => ())

  testFiles(
    "errors say which file and why",
    s"""${show}fn main(): Unit = {
       |  show(File(at("none")).read())
       |  show(File("$${at("none")}/x").write("a"))
       |  show(File(at("")).read())
       |  show(File(at("")).write("a"))
       |  show(File(at("bytes")).read())
       |  show(File("").read())
       |  show(File("$${at("bytes")}\\u0000x").read().mapErr(e => e).map(_.size))
       |}""".stripMargin
  )(folder => Files.write(folder.resolve("bytes"), Array[Byte](97, -1)): Unit)(
    "can't read '.../none': No such file or directory",
    "can't write '.../none/x': No such file or directory",
    "can't read '.../': Is a directory",
    "can't write '.../': Is a directory",
    "can't read '.../bytes': it is not text in UTF-8",
    "can't read '': No such file or directory",
    "can't read '.../bytes\u0000x': No such file or directory"
  )(_ => ())

  test("a file larger than the buffer is read whole") {
    val file = Files.createTempFile("jez", ".txt")
    try
      Files.writeString(file, "ab\n" * 100000)
      val source = s"import jez.io.*\nfn main(): Unit = File(\"$file\").read() match { case Ok(text) => print(text.split(\"\\n\").size); case Err(e) => print(e.message) }"
      for mode <- BuildMode.values do assertEquals(run(source, mode), Outcome(0, "100001\n", ""))
    finally Files.delete(file)
  }

  // The output of the test is a file, which Linux would otherwise open a second time.
  testProgram(
    "what is written to /dev/stdout keeps its place between other output",
    """import jez.io.File
      |fn main(): Unit = {
      |  vl out = File("/dev/stdout")
      |  print("first line")
      |  print(out.write("a\n"))
      |  print(out.write("b\n"))
      |  print("last")
      |}""".stripMargin
  )("first line", "a", "Ok(())", "b", "Ok(())", "last")

  private def testErrors(source: String, expected: String*)(using munit.Location): Unit =
    test(s"error: $source") {
      val executable = Files.createTempFile("jez-test", "")
      try
        val errors = Compiler().compile("test.jez", source, BuildMode.Development, executable).left.getOrElse("")
        assertEquals(errors.split("\n\n").toList.map(_.linesIterator.nextOption().getOrElse("")), expected.toList)
      finally Files.deleteIfExists(executable): Unit
    }

  testErrors("fn main(): Unit = print(File(\"a\").path)", "test.jez:1:25: 'File' is not defined")
  testErrors(
    "import jez.io.{Files, _file_size, _file_read as r}\nfn main(): Unit = ()",
    "test.jez:1:16: the package 'jez.io' has no 'Files'",
    "test.jez:1:23: '_file_size' is private in the package 'jez.io'",
    "test.jez:1:35: '_file_read' is private in the package 'jez.io'"
  )
  testErrors("import jez.io.*\nfn main(): Unit = { _file_text(); File(\"a\").isOpen }", "test.jez:2:21: '_file_text' is not defined", "test.jez:2:35: 'isOpen' is private")
  testErrors("import jez.io.File\nrecord File(n: Int)\nfn main(): Unit = ()", "test.jez:1:15: 'File' is already defined in this file")
  testErrors("fn _file_text(): Int = 1\nrecord File(n: Int)\nfn main(): Unit = print(File(_file_text()))", "")
  testErrors(
    "import jez.io.File\nfn main(): Unit = File(\"a\") match { case File(p) => print(p) }",
    "test.jez:2:42: 'File' can't be taken apart, because it isn't a record or a case. Write 'case x: File'"
  )
