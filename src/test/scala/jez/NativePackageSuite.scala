package jez

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}

import scala.jdk.CollectionConverters.*
import scala.util.Using

import jez.lower.BuildMode
import jez.typed.{BrokenPackage, Library}

/** Packages that use C and what is private in the library, and the two in `packages`. */
class NativePackageSuite extends munit.FunSuite:

  private val place = FunFixture[Path](
    setup = _ => Files.createTempDirectory("jez-native").toRealPath(),
    teardown = folder => Using.resource(Files.walk(folder))(_.iterator.asScala.toList).reverse.foreach(Files.delete(_))
  )

  private def write(folder: Path, name: String, text: String): Unit =
    Files.createDirectories(folder.resolve(name).getParent)
    Files.writeString(folder.resolve(name), text): Unit

  private def modules(folder: Path, name: String = "shop"): Either[String, Modules] =
    Project.read(folder.resolve(name)).flatMap(project => Dependencies(project, GitCache(folder.resolve("cache"), false), "").modules()).left.map(_.replace(s"$folder/", ""))

  /** What the program prints, or the errors. */
  private def run(folder: Path): String = modules(folder).flatMap { modules =>
    val main = folder.resolve("shop/src/main.jez")
    val executable = folder.resolve("program")
    Compiler(checkMemory = true, verifies = true).compile("main.jez", Files.readString(main), BuildMode.Development, executable, modules.files(withTests = false)).map { _ =>
      String(ProcessBuilder(executable.toString).redirectErrorStream(true).start().getInputStream.readAllBytes(), UTF_8).trim
    }
  }.merge

  private def tally(folder: Path, name: String = "tally", version: Int = 1): Unit =
    write(folder, s"$name/project.jp", s"name = tally\nversion = 1.0.0\nnative = $version\n")
    write(folder, s"$name/src/tally.jez", "import jez.json.Json\n\nrecord Tally(_all: Array[Int]) {\n  fn sum: Int = _tally_sum(_all)\n}\nfn tally(all: Int*): Tally = {\n  mt room = _room[Int](0)\n  for (one : all) _push(room, one)\n  Tally(room)\n}\nfn shout(text: String): String = _tally_shout(text)\n\nprivate fn _tally_sum(all: Array[Int]): Int = _native(\"local\")\nprivate fn _tally_shout(text: String): String = _native(\"local\")\n")
    write(folder, s"$name/src/tally.c", "#include \"jez.h\"\n#include \"parts/shout.c\"\n\nint32_t jez_tally_sum(const Array *all) {\n  int32_t sum = 0;\n  for (int32_t i = 0; i < all->length; i++) sum += ((const int32_t *)(all + 1))[i];\n  return sum;\n}\n")
    write(folder, s"$name/src/parts/shout.c", "Text *jez_tally_shout(const Text *text) {\n  jez_begin_text();\n  put(text->bytes, (size_t)text->length);\n  put_char('!');\n  return jez_end_text();\n}\n")

  private def shop(folder: Path, code: String, dependencies: String = "count { folder = ../tally }"): Unit =
    write(folder, "shop/project.jp", s"name = shop\ndependencies { $dependencies }\n")
    write(folder, "shop/src/main.jez", code)

  place.test("a package with C") { folder =>
    tally(folder)
    shop(folder, "import count.*\n\nfn main(): Unit = print(\"${tally(1, 2, 3).sum} ${shout(\"hé\")}\")\n")
    assertEquals(run(folder), "6 hé!")
    // Another version of the files is another package.
    write(folder, "tally/src/parts/shout.c", Files.readString(folder.resolve("tally/src/parts/shout.c")).replace("'!'", "'?'"))
    assertEquals(run(folder), "6 hé?")
    // The program itself still can't use what is private.
    shop(folder, "import count.*\n\nfn main(): Unit = print(tally(1)._all)\n")
    assert(run(folder).contains("Tally has no field or method '_all'") || run(folder).contains("_all"), run(folder))
    shop(folder, "import count.tele\n\nfn main(): Unit = ()\n")
    assertEquals(Dependencies.shown(run(folder)).linesIterator.next(), "main.jez:1:14: the package 'tally' has no 'tele'")
  }

  place.test("mistakes in a package") { folder =>
    tally(folder)
    shop(folder, "import count.*\n\nfn main(): Unit = print(broken())\n")
    write(folder, "tally/src/more.jez", "fn broken(): Int = \"a\"\n")
    val message = intercept[BrokenPackage](run(folder)).getMessage
    assert(message.contains("tally/src/more.jez:1:20: "), message)
    write(folder, "tally/src/more.jez", "import other.*\nfn broken(): Int = 1\n")
    assertEquals(Dependencies.shown(intercept[BrokenPackage](run(folder)).getMessage), "'tally' imports 'other', which isn't a package of the library")
  }

  place.test("what a native package can't have") { folder =>
    def problem(text: String): String =
      write(folder, "a/project.jp", s"name = a\n$text\n")
      Project.read(folder.resolve("a")).fold(_.linesIterator.next().replaceAll(".*project.jp", "project.jp"), _ => "")
    assertEquals(problem("native = 1\nmain = src/a.jez"), "project.jp:3:8: a native package can't have 'main'")
    assertEquals(problem("native = 1\ndependencies { b = \"1.0\" }"), "project.jp:3:14: a native package can't have 'dependencies'")
    assertEquals(problem("native = yes"), "project.jp:2:10: this needs the version of the native interface, as in 'native = 1'")
    tally(folder, version = 99)
    shop(folder, "fn main(): Unit = ()\n")
    assert(modules(folder).left.toOption.get.contains("'tally' 1.0.0 needs version 99 of the native interface, and this jez has 1 and 2. Use another version of either"))
    tally(folder)
    tally(folder, "other")
    shop(folder, "fn main(): Unit = ()\n", "a { folder = ../tally }, b { folder = ../other }")
    assert(modules(folder).left.toOption.get.contains("a program can only have one version of 'tally', because it is a native package"))
  }

  test("where native packages can come from") {
    val right = List("https://github.com/jez-lang/postgres", "git@github.com:jez-lang/avro", "ssh://git@github.com/jez-lang/avro", "file:///home/ann/avro")
    val wrong = List("https://github.com/ann/avro", "https://github.com/jez-lang2/avro", "https://github.com.example.org/jez-lang/avro", "https://example.org/github.com/jez-lang/avro", "https://github.com/jez-lang/../ann/avro", "https://ann@github.com/jez-lang/avro")
    assertEquals((right ++ wrong).filter(Dependencies.isTrusted), right)
  }

  place.test("the tests of a native package") { folder =>
    tally(folder)
    write(folder, "tally/test/a.jez", "import tally.*\n\n@test\nfn sums(): Unit = check(tally(1, 2).sum == 3)\n")
    val own = modules(folder, "tally").fold(fail(_), identity)
    val project = Project.read(folder.resolve("tally")).fold(fail(_), identity)
    val loaded = Loader.loadAll(own.files(withTests = true), project.files.map(_._2).distinct)
    assertEquals(Compiler().compileTests(loaded, folder.resolve("tests")).map(_.map(_.name)), Right(List("sums")))
    assertEquals(ProcessBuilder(folder.resolve("tests").toString, "0").start().waitFor(), 0)
  }

  test("without the packages") {
    def errorOf(body: String) = Compiler().check("a.jez", s"fn main(): Result[Unit, Error] = {\n  $body\n  Ok(())\n}\n", Packages.none, Nil).left.toOption.get.linesIterator.next()
    val hint = "needs the package 'avro'. Add it with 'jez add avro', and write 'import avro.*'"
    assertEquals(errorOf("Dataset.readAvro[Int](\"a\")?"), s"a.jez:2:3: 'readAvro' $hint")
    assertEquals(errorOf("List(1).toDataset.writeAvro(\"a\")?"), s"a.jez:2:3: 'writeAvro' $hint")
  }

  test("all code of the packages is right") {
    for name <- NativePackages.names do Library.standard.checkAll(NativePackages.paths(name))
  }

  /** What the packages use of the library, which only they can see. If this changes, those that are already published
    * could stop to work. Then `NativePackage.versions` needs a new version, and this list the new number.
    */
  test("the native interface") {
    val file = Path.of("packages/interface-2.txt")
    // JEZ_UPDATE writes the list again.
    if sys.env.contains("JEZ_UPDATE") then Files.writeString(file, NativeInterface.show()): Unit
    else assertNoDiff(NativeInterface.show(), Files.readString(file))
  }

  /** Packages that are already published say `native = 1`, and need all of this. */
  test("version 1 of the native interface") {
    val known = NativeInterface.all
    val lines = Files.readString(Path.of("packages/interface-1.txt")).linesIterator.toList
    val lost = lines.filterNot(line => line.isEmpty || line.startsWith("#") || line.startsWith("compiler: ") || line.contains("JEZ_NATIVE") || known(line))
    assertEquals(lost, Nil)
  }
