package jez

import java.nio.file.{Files, Path}
import java.util.concurrent.TimeUnit

import scala.util.Try

import jez.lower.BuildMode

/** Runs programs with different numbers of threads. A program that never ends counts as wrong. */
trait WorkerChecks extends ProgramChecks:

  protected def inFolder[A](use: Path => A): A =
    val folder = Files.createTempDirectory("jez-futures")
    try use(folder)
    finally
      Files.list(folder).forEach(Files.delete(_))
      Files.delete(folder)

  private def endOf(file: Path): String = String(Files.readAllBytes(file).takeRight(2000), java.nio.charset.StandardCharsets.UTF_8)

  /** What a program does that should have ended: whether the computer is busy, and where its threads are. */
  protected def stateOf(process: Process): String =
    val computer = java.lang.management.ManagementFactory.getOperatingSystemMXBean
    val pid = process.pid.toString
    val used = process.toHandle.info.totalCpuDuration.map(_.toString).orElse("?")
    // Both can be missing, and `gdb` may not be allowed to look.
    val command = if sys.props("os.name").startsWith("Mac") then List("sample", pid, "1", "-mayDie") else List("gdb", "-p", pid, "-batch", "-ex", "thread apply all bt 30")
    val stacks = Try {
      val file = Files.createTempFile("jez-stacks", ".txt")
      try
        val reader = ProcessBuilder(command*).redirectErrorStream(true).redirectOutput(file.toFile).start()
        if !reader.waitFor(20, TimeUnit.SECONDS) then reader.destroyForcibly().waitFor(): Unit
        String(Files.readAllBytes(file).take(20000), java.nio.charset.StandardCharsets.UTF_8)
      finally Files.delete(file)
    }.getOrElse(s"'${command.head}' is missing")
    s"It has used $used of the processor. Load: ${computer.getSystemLoadAverage} for ${computer.getAvailableProcessors} processors.\n$stacks"

  /** Compiles a program, and runs it once for each number of workers. */
  protected def runWith(source: String, mode: BuildMode, workers: List[Int], options: List[String] = Nil, input: String = "", environments: List[Map[String, String]] = List(Map.empty), seconds: Int = 60): List[Outcome] =
    inFolder { folder =>
      val executable = folder.resolve("program")
      Compiler(checkMemory = mode == BuildMode.Development, options = options, verifies = true)
        .compile("test.jez", source, mode, executable, NativePackages.all).left.foreach(problems => fail("\n" + problems))
      val inputFile = Files.writeString(folder.resolve("input"), input)
      for count <- workers; environment <- environments yield
        val (output, errors) = (folder.resolve("output"), folder.resolve("errors"))
        val builder = ProcessBuilder(executable.toString).directory(folder.toFile).redirectInput(inputFile.toFile).redirectOutput(output.toFile).redirectError(errors.toFile)
        builder.environment().put("JEZ_WORKERS", count.toString)
        environment.foreach(builder.environment().put(_, _))
        val process = builder.start()
        if !process.waitFor(seconds, TimeUnit.SECONDS) then
          val state = stateOf(process)
          process.destroyForcibly().waitFor()
          fail(s"the program doesn't end with $count workers. $state\nOutput so far:\n${endOf(output)}\nErrors so far:\n${endOf(errors)}")
        Outcome(process.exitValue(), Files.readString(output), Files.readString(errors))
    }
