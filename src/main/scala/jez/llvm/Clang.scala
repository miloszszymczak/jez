package jez.llvm

import java.io.IOException
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.util.Comparator

import scala.util.Using

/** Runs `clang`, which optimizes LLVM text and links it into an executable
  * together with the C files of jez. Their compiled form comes from `cache` if it's there.
  */
final class Clang(command: String = "clang", cache: Option[ObjectCache] = ObjectCache.default):

  /** Returns clang's error output if it fails. `options` are added to the call,
    * and can also name more files. `sources` are more C files by name. Those in
    * a folder are only for the others to include. `record` gets what LLVM says about the loops of the program.
    */
  def link(llvmText: String, executable: Path, options: List[String] = Nil, sources: Map[String, Array[Byte]] = Map.empty, record: Option[String => Unit] = None): Either[String, Unit] =
    val folder = Files.createTempDirectory("jez")
    try
      Files.writeString(folder.resolve("program.ll"), llvmText)
      val shared = options ++ List(
        "-O2",
        "-ffp-contract=on", // what CORE-MATH recommends
        "-fno-math-errno", // so that a square root is only an instruction
        "-ffunction-sections", // each function on its own, so that the linker can leave it out
        "-fdata-sections"
      )
      val (included, parts) = sources.partition(_._1.contains("/"))
      compile(folder, shared.filter(_.startsWith("-")), parts + (Clang.runtimeName -> Clang.runtime), included).flatMap { objects =>
        val linking = List(
          "-Wno-override-module", // the text names no target, so clang uses the host's
          "-o",
          executable.toAbsolutePath.toString,
          "program.ll",
          Clang.onlyUsed
        ) ++ objects ++ Clang.libraries
        val recording = if record.isEmpty then Nil else List("-fsave-optimization-record", s"-foptimization-record-file=${Clang.recordName}", "-foptimization-record-passes=loop-vectorize")
        finish(start(folder, "log", shared ++ recording ++ linking)).map { _ =>
          val file = folder.resolve(Clang.recordName)
          // Without any loop, there is no file.
          for use <- record if Files.exists(file) do use(Files.readString(file))
        }
      }
    catch case e: IOException => Left(s"could not run $command: ${e.getMessage}")
    finally
      // What is in a folder comes before the folder.
      Using.resource(Files.walk(folder))(_.sorted(Comparator.reverseOrder).forEach(Files.delete(_)))

  /** Puts the compiled form of all `parts` into `folder`, and returns the names of the files. */
  private def compile(folder: Path, options: List[String], parts: Map[String, Array[Byte]], included: Map[String, Array[Byte]]): Either[String, List[String]] =
    val names = Clang.runtimeName :: (parts - Clang.runtimeName).keys.toList.sorted
    def objectOf(name: String) = name.stripSuffix(".c") + ".o"
    val keys = version.fold(Map.empty)(version => names.map(name => name -> keyOf(name, version, options, parts, included)).toMap)
    val missing = names.filter { name =>
      val found = keys.get(name).flatMap(key => cache.flatMap(_.get(key)))
      found.foreach(Files.write(folder.resolve(objectOf(name)), _))
      found.isEmpty
    }
    if missing.nonEmpty then
      for (name, bytes) <- included ++ missing.map(name => name -> parts(name)) do
        Files.createDirectories(folder.resolve(name).getParent)
        Files.write(folder.resolve(name), bytes)
    // One call compiles its files one after another, so there is a call for each processor core.
    val cores = Runtime.getRuntime.availableProcessors
    val calls = missing.zipWithIndex.groupMap(_._2 % cores)(_._1).toList.map((index, files) => start(folder, s"log$index", options ++ ("-c" :: files)))
    val failed = calls.map(finish).collectFirst { case Left(problem) => problem }
    if failed.isEmpty then
      for name <- missing; key <- keys.get(name); cache <- cache do cache.put(key, Files.readAllBytes(folder.resolve(objectOf(name))))
    failed.toLeft(names.map(objectOf))

  /** Everything that the compiled form of a part depends on. */
  private def keyOf(name: String, version: String, options: List[String], parts: Map[String, Array[Byte]], included: Map[String, Array[Byte]]): String =
    val used = if name == Clang.runtimeName then Nil else included.toList.sortBy(_._1) // the runtime includes only files of the system
    val texts = List(version, sys.props("os.version"), options.length.toString) ++ options ++ Clang.variables.map(name => sys.env.getOrElse(name, "")) :+ name
    ObjectCache.key(texts.map(_.getBytes(UTF_8)) ++ (parts(name) :: used.flatMap((name, bytes) => List(name.getBytes(UTF_8), bytes))))

  /** What clang says about its version and system. Without that, or without a cache, there is no need for keys. */
  private lazy val version: Option[String] =
    if cache.isEmpty then None
    else
      val process = ProcessBuilder(command, "--version").redirectErrorStream(true).start()
      val text = String(process.getInputStream.readAllBytes(), UTF_8)
      Option.when(process.waitFor() == 0)(text)

  private def start(folder: Path, log: String, arguments: List[String]): (Process, Path) =
    val output = folder.resolve(log)
    val process = ProcessBuilder((command :: arguments)*).directory(folder.toFile).redirectErrorStream(true).redirectOutput(output.toFile).start()
    (process, output)

  private def finish(call: (Process, Path)): Either[String, Unit] =
    val (process, output) = call
    val status = process.waitFor()
    if status == 0 then Right(()) else Left(s"$command failed with status $status:\n${String(Files.readAllBytes(output), UTF_8)}")

object Clang:
  private val runtimeName = "runtime.c"
  private val recordName = "loops.yaml"

  /** Variables that change what clang does. */
  private val variables = List("SDKROOT", "DEVELOPER_DIR", "MACOSX_DEPLOYMENT_TARGET", "CPATH", "C_INCLUDE_PATH", "CCC_OVERRIDE_OPTIONS")

  /** The part of every program that is written in C, as one file. The headers are the ones that native packages include. */
  private lazy val runtime: Array[Byte] =
    val headers = List("jez.h", "jez-json.h", "jez-sql.h").map(name => String(read(s"native/$name"), UTF_8).replaceAll("#include \"jez[a-z-]*\\.h\"\n", "").getBytes(UTF_8))
    (headers ++ List("characters.c", "rapidhash.c", "decimals.c", "runtime.c", "exact.c", "futures.c", "io.c", "bytes.c", "json.c", "json/tools.c", "deflate.c", "yaml/parser.c", "yaml/convert.c", "yaml/write.c", "yaml/yaml.c", "hocon/parser.c", "hocon/resolver.c", "hocon/write.c", "hocon/hocon.c", "input.c", "csv.c", "math.c", "random.c", "time/clock.c", "tls.c", "net.c", "http/messages.c", "http/two.c", "http/sockets.c", "sql/rows.c", "sql/others.c").map(read)).reduce(_ ++ _)

  /** C's math library, and on older systems with Linux also how a program loads others while it runs. */
  private val libraries: List[String] = if sys.props("os.name").startsWith("Mac") then List("-lm") else List("-lm", "-ldl")

  /** Tells the linker to leave out the functions in C that a program doesn't use. */
  private val onlyUsed: String = if sys.props("os.name").startsWith("Mac") then "-Wl,-dead_strip" else "-Wl,--gc-sections"

  private[llvm] def read(name: String): Array[Byte] = Using.resource(getClass.getResourceAsStream(s"/jez/$name"))(_.readAllBytes())
