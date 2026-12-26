package jez

import java.io.IOException
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{FileSystemException, Files, Path}

import jez.core.Report
import jez.llvm.ObjectCache
import jez.lower.BuildMode
import jez.lsp.LanguageServer
import jez.syntax.{Formatter, Parser}
import jez.typed.{BrokenPackage, Library, Test}

/** The command line. */
object Main:

  private val usage =
    """Usage:
      |  jez new shop                     start a project in the new folder 'shop'
      |  jez run [--release] [-- ...]     compile the project and run it with these arguments
      |  jez build [--release]            write the executable of the project to its folder 'build'
      |  jez check                        look for errors in all files of the project
      |  jez test [name]                  run the tests of the project, or those with this in their name
      |  jez add money                    let the project use a package of the index
      |  jez add https://...              the same with one from Git, or with a folder
      |  jez remove money                 undo this
      |  jez update [money]               get the newest versions that fit
      |  jez sql check                    compare the queries of the project with its database
      |  jez sql migrate                  run the new files of the folder 'migrations' on it
      |  jez doc [folder]                 write pages about what others can use, or into this folder
      |  jez index folder [money]         look for errors in the files of an index
      |
      |  jez run [--release] file.jez ... compile a program and run it with these arguments
      |  jez build [--release] file.jez   write the executable to the current folder
      |  jez check file.jez               look for errors in a program
      |  jez test file.jez                run the tests in this file
      |  jez format [--check] [file.jez]  write the files of the project, or this one, in the style of jez
      |  jez lsp                          answer the questions of an editor
      |  jez tree file.jez                print the syntax tree
      |  jez help                         print this
      |
      |A project is a folder with the file project.jp. A program outside of one can
      |use the other files in the folder of file.jez, and import packages from the
      |folders below it.
      |
      |With 'jez run --memory', the program says at its end how many objects it never
      |freed, which are those that refer to each other in a circle.
      |
      |With 'jez build --report', it also says which loops it could make faster, and
      |what kept it from doing so with the others.
      |
      |With 'jez check --services', it shows what each 'inject' creates, and from what.
      |
      |Without --release, whole numbers that get too big stop the program.
      |With it, they wrap around.
      |
      |With --offline, packages only come from copies on this computer. With
      |--locked, project.lock has to fit project.jp already.
      |
      |The database for 'jez sql' is in the variable DATABASE_URL, or in project.jp
      |as 'sql.database = "postgres://..."'.
      |
      |Tests run at the same time. With 'jez test --sequential', one follows another.""".stripMargin

  def main(args: Array[String]): Unit =
    // Trees are walked by recursion, and long functions make deep trees.
    var status = 0
    val thread = Thread(null, () => status = (try command(args.toList) catch case broken: BrokenPackage => failure(broken.getMessage)), "jez", 1L << 29)
    thread.start()
    thread.join()
    sys.exit(status)

  private def command(args: List[String]): Int =
    // What follows the file, or a '--', belongs to the program.
    val (own, others) = args match
      case "run" :: rest =>
        rest.indexWhere(arg => arg == "--" || !arg.startsWith("--")) match
          case -1                       => (args, Nil)
          case at if rest(at) == "--" => (args.take(at + 1), rest.drop(at + 1))
          case at                       => (args.take(at + 2), rest.drop(at + 1))
      case _ => (args, Nil)
    val mode = if own.contains("--release") then BuildMode.Release else BuildMode.Development
    given Access = Access(isOffline = own.contains("--offline"), isLocked = own.contains("--locked"))
    own.filterNot(Set("--release", "--offline", "--locked", "--memory", "--report")) match
      case command if own.contains("--report") && !command.headOption.contains("build") => failure("'--report' only works with 'jez build'")
      case command if own.contains("--memory") && !command.headOption.contains("run") => failure("'--memory' only works with 'jez run'")
      case List("new", folder) if mode == BuildMode.Development  => Project.create(Path.of(folder)).fold(failure, _ => 0)
      case List("add", what)                                     => added(what)
      case List("remove", name)                                  => changed(ProjectEditor.remove(_, name))
      case List("update")                                        => inProject(project => finished(resolved(project, _ => true).map(_ => ())))
      case List("update", name)                                  => update(name)
      case "index" :: folder :: names =>
        PackageIndex.check(Path.of(folder), names, summon[Access].cache) match
          case Nil      => 0
          case problems => failure(problems.mkString("\n"))
      case List("doc")                                           => document(None)
      case List("doc", folder)                                   => document(Some(Path.of(folder)))
      case List("sql", "check")                                  => withModules(DatabaseTools.check)
      case List("sql", "migrate")                                => withModules(DatabaseTools.migrate)
      case List("lsp") if mode == BuildMode.Development          => serveEditor()
      case "format" :: rest if mode == BuildMode.Development =>
        rest.filter(_ != "--check") match
          case Nil   => formatProject(isCheck = rest.nonEmpty)
          case files => format(files.map(Path.of(_)), isCheck = files.length < rest.length)
      case List("run")                                           => withProject((_, source) => run(source, mode, others, own.contains("--memory")))
      case List("build")                                         => withProject(build(_, _, mode, own.contains("--report")))
      case List("check") if mode == BuildMode.Development       => withModules(check)
      case List("test")                                          => testProject("", isSequential = false)
      case List("test", "--sequential")                          => testProject("", isSequential = true)
      case List("test", name)                                    => test(name, isSequential = false)
      case List("test", "--sequential", name)                    => test(name, isSequential = true)
      case List("run", file)                                     => withSource(file)(run(_, mode, others, own.contains("--memory")))
      case List("build", file) =>
        withSource(file)(build(_, mode, Path.of(Path.of(file).getFileName.toString.stripSuffix(".jez")).toAbsolutePath, own.contains("--report")))
      case List("check", "--services") if mode == BuildMode.Development => withModules { (project, modules) =>
        services(Loader.loadAll(modules.files(withTests = true), project.files.map(_._2).distinct))
      }
      case List("check", "--services", file) if mode == BuildMode.Development =>
        withSource(file)(one => services(Loader.load(one.name, one.text, one.packages, one.path)))
      case List("check", file) if mode == BuildMode.Development =>
        withSource(file)(one => finished(safely(Compiler().check(one.name, one.text, one.packages, one.path))))
      case List("tree", file) if mode == BuildMode.Development => withSource(file)(one => printTree(one.name, one.text))
      case List("help" | "--help" | "-h")                        =>
        println(usage)
        0
      case _                                                     => failure(usage)

  private def failure(message: String): Int =
    Console.err.println(message)
    1

  /** Whether packages can come from the network, and whether `project.lock` can change. */
  private final case class Access(isOffline: Boolean, isLocked: Boolean):
    def cache: GitCache = GitCache(ObjectCache.folder.getOrElse(Path.of(sys.props("java.io.tmpdir"), "jez")), isOffline)
    def index: String = sys.env.get("JEZ_INDEX").filter(_.nonEmpty).getOrElse(PackageIndex.usual)

  /** Finds all packages that the project needs. */
  private def resolved(project: Project, isUpdated: String => Boolean = _ => false)(using access: Access): Either[String, Modules] =
    Dependencies(project, access.cache, Project.address(access.index), access.isLocked, isUpdated).modules()

  /** With `isCheck`, no file changes, and the status is 1 if one would. */
  private def format(files: List[Path], isCheck: Boolean): Int =
    val found = files.map { file =>
      try
        val text = Files.readString(file)
        Formatter.format(text) match
          case Left(error) => Left(error.render(Project.shown(file), text))
          case Right(formatted) =>
            if formatted != text && !isCheck then Files.writeString(file, formatted): Unit
            Right(Option.when(formatted != text)(Project.shown(file)))
      catch case e: IOException => Left(s"could not read ${Project.shown(file)}: $e")
    }
    val changed = found.collect { case Right(Some(name)) => name }
    for name <- changed do println(if isCheck then s"$name isn't formatted" else s"formatted $name")
    for case Left(message) <- found do System.err.println(message)
    if found.exists(_.isLeft) || isCheck && changed.nonEmpty then 1 else 0

  private def formatProject(isCheck: Boolean): Int =
    inProject(project => format((Project.files(project.source) ++ Project.files(project.test)).map(_._1).distinct, isCheck))

  /** Only messages of the server can go to the output, so everything else becomes an error message. */
  private def serveEditor(): Int =
    val output = java.io.BufferedOutputStream(System.out)
    System.setOut(System.err)
    Console.withOut(System.err)(LanguageServer(java.io.BufferedInputStream(System.in), output).run())

  private def update(name: String)(using Access): Int = inProject { project =>
    if !project.dependencies.exists(_.name == name) then failure(s"the project '${project.name}' has no dependency '$name'")
    else finished(resolved(project, _ == name).map(_ => ()))
  }

  /** `what` is a name in the index, an address or a folder. All but a folder can have a version after an '@'. */
  private def added(what: String)(using access: Access): Int =
    inProject(project => ProjectEditor.entry(what, project, access.cache, access.index).fold(failure, (name, value) => changed(ProjectEditor.add(_, name, value))))

  /** Changes `project.jp`, and takes the change back if the packages can't be found. */
  private def changed(change: Project => Either[String, String])(using Access): Int = inProject { project =>
    val file = project.folder.resolve(Project.fileName)
    val result =
      for
        text <- change(project)
        next <- Project.parse(project.folder, text).left.map(_.render(Project.shown(file), text))
        _ <- resolved(next)
      yield Files.writeString(file, text): Unit
    finished(result)
  }

  /** The main file of a program, with what it can use. */
  private final case class Source(name: String, text: String, packages: Packages, path: List[String])

  private def withSource(file: String)(action: Source => Int)(using Access): Int =
    if !file.endsWith(".jez") then failure(s"$file: the name of a source file ends in .jez")
    else
      val path = Path.of(file)
      val found =
        for
          text <- try Right(Files.readString(path)) catch case e: IOException => Left(s"could not read $file: $e")
          project <- Project.around(Option(path.toAbsolutePath.getParent).getOrElse(path)).fold(Right(None))(Project.read(_).map(Some(_)))
          full = path.toAbsolutePath.normalize
          source <- project match
            case Some(project) if full.startsWith(project.source) => resolved(project).map(sourceIn(project, full, text, _))
            case Some(project) if full.startsWith(project.test) =>
              resolved(project).map(modules => Source(Project.shown(full), text, modules.files(withTests = true), Project.packageOf(project.test, full)))
            case _ => Right(Source(file, text, Packages.around(path), Nil))
        yield source
      found.fold(failure, action)

  private def sourceIn(project: Project, file: Path, text: String, modules: Modules): Source =
    Source(Project.shown(file), text, modules.files(withTests = false), Project.packageOf(project.source, file))

  private def inProject(action: Project => Int): Int =
    Project.around(Path.of("")) match
      case None         => failure(s"there is no ${Project.fileName} here or in a folder above. Start a project with 'jez new shop', or name a file")
      case Some(folder) => Project.read(folder).fold(failure, action)

  /** Writes the pages into `build/doc`, unless the command names a folder. */
  private def document(into: Option[Path]): Int = inProject { project =>
    val folder = into.getOrElse(project.folder.resolve("build").resolve("doc"))
    jez.doc.Docs.write(project, folder).fold(failure, { count =>
      println(s"wrote $count pages, starting with ${Project.shown(folder.resolve("index.md"))}")
      0
    })
  }

  private def withModules(action: (Project, Modules) => Int)(using Access): Int = inProject(project => resolved(project).fold(failure, action(project, _)))

  /** Reads the main file of the project. */
  private def withProject(action: (Project, Source) => Int)(using Access): Int = withModules { (project, modules) =>
    project.main match
      case None if project.native.isDefined => failure(s"'${project.name}' is a native package, so it has no program")
      case None => failure(s"the project '${project.name}' has no program. Add 'main = src/main.jez' to ${Project.fileName}")
      case Some(file) =>
        try action(project, sourceIn(project, file, Files.readString(file), modules))
        catch case e: IOException => failure(s"could not read ${Project.shown(file)}: $e")
  }

  private def run(source: Source, mode: BuildMode, arguments: List[String], checkMemory: Boolean): Int =
    val executable = Files.createTempFile("jez-run", "")
    executable.toFile.deleteOnExit() // also after Ctrl-C
    try
      compile(source, mode, executable, checkMemory) match
        case Left(errors) => failure(errors)
        case Right(())    => ProcessBuilder((executable.toString :: arguments)*).inheritIO().start().waitFor()
    finally Files.deleteIfExists(executable): Unit

  /** `reports` prints what the compiler did to make the program faster, or why it couldn't. */
  private def build(source: Source, mode: BuildMode, executable: Path, reports: Boolean): Int =
    val report = Option.when(reports)(Report())
    val status = finished(compile(source, mode, executable, report = report))
    if status == 0 then for one <- report; line <- one.lines do println(line)
    status

  private def build(project: Project, source: Source, mode: BuildMode, reports: Boolean): Int =
    Files.createDirectories(project.executable.getParent)
    build(source, mode, project.executable, reports)

  /** Checks all files, and then the program for what only shows when everything is known. */
  private def check(project: Project, modules: Modules): Int =
    val packages = modules.files(withTests = true)
    val files = project.files
    if files.isEmpty && project.native.isEmpty then failure(s"the project '${project.name}' has no files in '${Project.shown(project.source)}'")
    else
      val ofProgram = project.main.filter(Files.isRegularFile(_)).map(file => sourceIn(project, file, Files.readString(file), modules))
      if project.native.isDefined then Library.standard.checkAll(packages.pathFor(Nil, List(project.name)))
      if files.isEmpty then 0
      else finished(safely(Compiler().checkFiles(packages, files.map(_._2).distinct).flatMap { _ =>
        ofProgram.fold(Right(()))(one => Compiler().check(one.name, one.text, one.packages, one.path))
      }))

  /** Prints what each call of `inject` creates. */
  private def services(loaded: Loaded): Int = Compiler().injectionsIn(loaded) match
    case Left(errors) => failure(errors)
    case Right(all) =>
      println(if all.isEmpty then "nothing calls 'inject'" else all.mkString("\n\n"))
      0

  /** `name` is a file, or a part of the names of tests. */
  private def test(name: String, isSequential: Boolean)(using Access): Int =
    if !name.endsWith(".jez") then testProject(name, isSequential)
    else
      withSource(name) { one =>
        val folder = Option(Path.of(name).toAbsolutePath.getParent).getOrElse(Path.of(""))
        runTests(Loader.load(one.name, one.text, one.packages, one.path), folder, isSequential, _.file == one.name)
      }

  private def testProject(name: String, isSequential: Boolean)(using Access): Int = withModules { (project, modules) =>
    val files = project.files
    if files.isEmpty && project.native.isDefined then failure(s"the package '${project.name}' has no tests in '${Project.shown(project.test)}'")
    else if files.isEmpty then failure(s"the project '${project.name}' has no files in '${Project.shown(project.source)}'")
    else
      val loaded = Loader.loadAll(modules.files(withTests = true), files.map(_._2).distinct)
      runTests(loaded, project.folder, isSequential, test => name.isEmpty || s"${test.fullName}: ${test.text}".contains(name))
  }

  private def runTests(loaded: Loaded, folder: Path, isSequential: Boolean, isChosen: Test => Boolean): Int =
    val executable = Files.createTempFile("jez-test", "")
    executable.toFile.deleteOnExit()
    try
      Compiler().compileTests(loaded, executable) match
        case Left(errors) => failure(errors)
        case Right(all) =>
          val chosen = all.zipWithIndex.filter((test, _) => isChosen(test))
          if chosen.isEmpty then failure(if all.isEmpty then "there are no tests. A test is a function with '@test' before it" else "there is no such test")
          else
            var failed = 0
            TestRunner.run(executable, chosen, folder, isSequential) { outcome =>
              if !outcome.isPassed then failed += 1
              println(TestRunner.show(outcome))
            }
            println(s"\n${chosen.length - failed} passed, $failed failed")
            if failed == 0 then 0 else 1
    finally Files.deleteIfExists(executable): Unit

  private def finished(result: Either[String, Unit]): Int = result.fold(failure, _ => 0)

  private def compile(source: Source, mode: BuildMode, executable: Path, checkMemory: Boolean = false, report: Option[Report] = None): Either[String, Unit] =
    safely(Compiler(checkMemory = checkMemory, report = report).compile(source.name, source.text, mode, executable, source.packages, source.path))

  private def safely(action: => Either[String, Unit]): Either[String, Unit] =
    try action
    catch case e: FileSystemException => Left(s"could not read ${e.getFile}: $e")

  private def printTree(file: String, source: String): Int =
    Parser.parse(source) match
      case Left(error) => failure(error.render(file, source))
      case Right(tree) =>
        val text = indented(tree, "") + "\n"
        System.out.write(text.getBytes(UTF_8))
        System.out.flush()
        0

  /** Puts each part of a node on its own line, unless the node has no parts below it. */
  private def indented(value: Any, margin: String): String =
    def parts(name: String, items: Iterator[Any]): String =
      items.map(item => s"\n$margin  ${indented(item, margin + "  ")}").mkString(name, "", "")
    value match
      case text: String                           => s"\"$text\""
      case Nil                                    => "Nil"
      case list: List[?]                          => parts("List", list.iterator)
      case node: Product if node.productArity > 0 => parts(node.productPrefix, node.productIterator)
      case other                                  => other.toString
