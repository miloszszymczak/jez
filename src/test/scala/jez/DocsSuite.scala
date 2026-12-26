package jez

import java.nio.file.{Files, Path}

import scala.jdk.CollectionConverters.*
import scala.util.Using

import jez.lower.BuildMode
import jez.syntax.Parser

/** Compiles and runs the code samples in `docs`, so that the pages stay true.
  *
  * The titles that readers see above the code blocks say what a sample must
  * do. `docs/README.md` explains them.
  */
class DocsSuite extends Databases:
  import DocsSuite.*

  private val folder = Path.of("docs/src/content/docs")

  /** The pages in `api` come from the comments in the library, which `ApiSuite` checks. */
  private val pages: List[Path] =
    // With `JEZ_DOCS=json`, only pages whose path has that in it, to save time.
    val wanted = sys.env.getOrElse("JEZ_DOCS", "")
    Using.resource(Files.walk(folder))(_.iterator.asScala.filter(_.toString.matches(".*\\.mdx?")).toList.sorted)
      .filter(page => page.toString.contains(wanted) && !page.startsWith(folder.resolve("api")))

  for page <- pages do
    val blocks = codeBlocks(Files.readString(page))
    for (block, index) <- blocks.zipWithIndex if block.language == "jez" do
      test(s"${folder.relativize(page)}:${block.line}") {
        // A file that the sample imports is only checked as a part of it.
        if !isImported(block) then
          val files = blocks.take(index).reverse.takeWhile(isImported).reverse
          val shown = blocks.drop(index + 1).takeWhile(_.language == "text")
          check(block, shown.headOption, inFolders(files))
          for services <- shown.find(_.title.contains("jez check --services")) do assertNoDiff(servicesIn(block.code, inFolders(files)), services.code)
      }

  test("there are samples to check") {
    assert(pages.exists(page => codeBlocks(Files.readString(page)).exists(_.language == "jez")))
  }

  private def check(sample: Block, after: Option[Block], packages: Packages): Unit =
    // The database of the samples is one that only the tests have.
    val code = if sample.code.contains(shop) then sample.code.replace(shop, address(17)) else sample.code
    val source = if definesMain(code) then code else s"fn main(): Unit = {\n$code\n}\n"
    if sample.title.contains(planned) then checkPlanned(source, sample.parses)
    else if sample.code.linesIterator.exists(_.startsWith("@test")) then
      assertNoDiff(testsIn(sample.code, packages), after.filter(_.title.contains("jez test")).fold("")(_.code))
    else
      after match
        case Some(Block(_, Some("Output"), expected, _, _))            => checkRun(source, 0, expected, packages)
        case Some(Block(_, Some("The program stops"), expected, _, _)) => checkRun(source, 1, expected, packages)
        case Some(Block(_, Some("Compiler error"), expected, _, _))    =>
          assertEquals(errorsOf(source, packages).map(_ + "\n"), Some(expected))
        case _ =>
          for mode <- BuildMode.values do
            val outcome = run(source, mode, packages)
            assertEquals(outcome, Outcome(0, "", ""), s"$mode: a sample that prints needs a block with its output after it")

  /** Both kinds of build must print this. Hashes of objects differ each time, so
    * any hash fits. A program that stops early doesn't free its data.
    */
  private def checkRun(source: String, status: Int, expected: String, packages: Packages): Unit =
    def withoutHashes(text: String) = text.replaceAll("@[0-9a-f]{8}", "@#")
    def withoutLeaks(errors: String) = if status == 0 then errors else errors.replaceAll("(?m)^\\d+ objects not freed\n", "")
    for mode <- BuildMode.values do
      val outcome = run(source, mode, packages)
      assertEquals((outcome.status, withoutHashes(outcome.output + withoutLeaks(outcome.errors))), (status, withoutHashes(expected)), mode)

  /** What `jez check --services` shows for the sample. */
  private def servicesIn(source: String, packages: Packages): String =
    Compiler().injectionsIn(Loader.load("main.jez", source, packages, Nil)).fold(fail(_), _.mkString("\n\n") + "\n")

  /** What `jez test` shows for the sample. */
  private def testsIn(source: String, packages: Packages): String =
    val executable = Files.createTempFile("jez-docs", "")
    try
      val tests = Compiler().compileTests(Loader.load("numbers.jez", source, packages), executable).fold(fail(_), identity)
      val outcomes = List.newBuilder[TestRunner.Outcome]
      TestRunner.run(executable, tests.zipWithIndex, Path.of(""), isSequential = true)(outcomes += _)
      val (passed, failed) = outcomes.result().partition(_.isPassed)
      s"${outcomes.result().map(TestRunner.show(_) + "\n").mkString}\n${passed.length} passed, ${failed.length} failed\n"
    finally Files.deleteIfExists(executable): Unit

  /** The compiler must reject the sample. As soon as it accepts it, the page has
    * to change. The parser is ahead of the compiler, so it finds typing mistakes
    * in the sample, unless the parser is what is missing.
    */
  private def checkPlanned(source: String, parses: Boolean): Unit =
    Parser.parse(source) match
      case Left(error) if parses => fail(error.render("test.jez", source))
      case Right(_) if !parses   => fail("this sample can be parsed now, so remove 'not-parsed'")
      case _                     => ()
    if errorsOf(source).isEmpty then fail(s"this sample compiles now, so remove '$planned' and show its output")

  private def errorsOf(source: String, packages: Packages = NativePackages.all): Option[String] =
    val executable = Files.createTempFile("jez-docs", "")
    try Compiler().compile("test.jez", source, BuildMode.Development, executable, packages).left.toOption
    finally Files.deleteIfExists(executable): Unit

object DocsSuite:

  private val planned = "Doesn't run yet"

  /** Where the database of the samples is, as readers see it. */
  private val shop = "postgres://me:secret@localhost/shop"

  /** A fenced block of code. `line` is where it starts in the page. */
  private final case class Block(language: String, title: Option[String], code: String, line: Int, parses: Boolean)

  private val opening = """```(\w+)(.*)""".r
  private val titled = """.*\btitle="([^"]*)".*""".r

  private def codeBlocks(page: String): List[Block] =
    def from(lines: List[(String, Int)]): List[Block] = lines match
      case (opening(language, options), index) :: rest =>
        val (code, closing) = rest.span(_._1 != "```")
        val title = options match
          case titled(text) => Some(text)
          case _            => None
        Block(language, title, code.map(_._1 + "\n").mkString, index + 1, !options.contains("not-parsed")) :: from(closing.drop(1))
      case _ :: rest => from(rest)
      case Nil       => Nil
    from(page.linesIterator.zipWithIndex.toList)

  /** Whether the title is a file in a folder, for the sample that comes next. */
  private def isImported(block: Block): Boolean = block.language == "jez" && block.title.exists(_.matches(".+/.+\\.jez"))

  private def inFolders(all: List[Block]): Packages = new Packages:
    private def folderOf(name: String) = name.split('/').init.toList
    def files(path: List[String]): List[(String, String)] = all.map(file => file.title.get -> file.code).filter((name, _) => folderOf(name) == path)
    override def folders: List[List[String]] = all.map(file => folderOf(file.title.get)).distinct
    override def pathFor(from: List[String], path: List[String]): List[String] = NativePackages.all.pathFor(from, path)

  private def definesMain(code: String): Boolean = code.linesIterator.exists(_.startsWith("fn main("))
