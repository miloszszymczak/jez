package jez

import java.nio.file.Files

import scala.concurrent.duration.*

import jez.core.Pass
import jez.lower.BuildMode

/** Compiles jez programs to native executables and compares what they print. */
trait ProgramChecks extends munit.FunSuite:

  /** Some tests compile dozens of programs, which takes slow computers longer than the usual 30 seconds. */
  override val munitTimeout: Duration = 5.minutes

  protected final case class Outcome(status: Int, output: String, errors: String)

  /** Development builds also check that the program frees all its data, and
    * report on the standard error if it doesn't.
    */
  private def compiler(mode: BuildMode, options: List[String], without: Set[Pass]): Compiler =
    Compiler(checkMemory = mode == BuildMode.Development, options = options, without = without, verifies = true)

  protected def run(source: String, mode: BuildMode, packages: Packages = NativePackages.all, options: List[String] = Nil, environment: Map[String, String] = Map.empty, arguments: List[String] = Nil, input: Array[Byte] = Array.empty, without: Set[Pass] = Pass.leftOut)(
      using munit.Location
  ): Outcome =
    val folder = Files.createTempDirectory("jez-test")
    val executable = folder.resolve("program")
    val output = folder.resolve("output")
    val errors = folder.resolve("errors")
    val inputFile = Files.write(folder.resolve("input"), input)
    try
      compiler(mode, options, without).compile("test.jez", source, mode, executable, packages).left.foreach(problems => fail("\n" + problems))
      val builder = ProcessBuilder((executable.toString :: arguments)*).directory(folder.toFile).redirectInput(inputFile.toFile).redirectOutput(output.toFile).redirectError(errors.toFile)
      environment.foreach(builder.environment.put(_, _))
      val status = builder.start().waitFor()
      Outcome(status, Files.readString(output), Files.readString(errors))
    finally
      // The program can have written files too.
      Files.list(folder).forEach(Files.delete(_))
      Files.delete(folder)

  protected def lines(expected: Seq[String]): String = expected.map(_ + "\n").mkString

  /** Compares the first line of every error. */
  protected def testMistakes(name: String, source: String)(expected: String*)(using munit.Location): Unit =
    test(s"error: $name") {
      val executable = Files.createTempFile("jez-test", "")
      val errors =
        try Compiler().compile("test.jez", source, BuildMode.Development, executable, NativePackages.all).left.getOrElse("")
        finally Files.deleteIfExists(executable): Unit
      assertEquals(errors.split("\n\n").toList.map(_.linesIterator.nextOption().getOrElse("")), expected.toList)
    }

  /** Runs both kinds of build, which must print the same. The hashes of objects become `@#`. */
  protected def testProgram(name: String, source: String)(expected: String*)(using munit.Location): Unit =
    test(name) {
      for mode <- BuildMode.values do
        val outcome = run(source, mode)
        assertEquals(outcome.copy(output = outcome.output.replaceAll("@[0-9a-f]{8}", "@#")), Outcome(0, lines(expected), ""), mode)
    }
