package jez

import java.nio.file.Path

import jez.core.{Cancelling, Checker, Counting, Exits, Inlining, Leftovers, Loops, Pass, Program, Report, Views}
import jez.llvm.{Clang, Emitter, MathCode, Threads, ZoneCode}
import jez.lower.{BuildMode, Lowering}
import jez.syntax.SourceError
import jez.typed.{DatabaseQuery, Test, Typer}

/** The path from source text to a native executable. With `checkMemory`, the
  * program reports data that it didn't free when it ends. `options` are for clang.
  * With `verifies`, it also looks at the internal tree after each step.
  * `report` gets what it did to make the program faster.
  */
final class Compiler(
    clang: Clang = Clang(),
    checkMemory: Boolean = false,
    options: List[String] = Nil,
    threads: Threads = Threads.default,
    without: Set[Pass] = Pass.leftOut,
    verifies: Boolean = sys.env.contains("JEZ_VERIFY"),
    report: Option[Report] = None
):

  /** Compiles a source file, and what it uses from `packages`. `file` is its name in messages, and `path` its package. Returns the errors as text if there are any. */
  def compile(file: String, source: String, mode: BuildMode, executable: Path, packages: Packages = Packages.none, path: List[String] = Nil): Either[String, Unit] =
    lowered(file, source, mode, packages, path).flatMap(compile(_, executable))

  /** Finds the errors of a program without making an executable. */
  def check(file: String, source: String, packages: Packages, path: List[String]): Either[String, Unit] =
    lowered(file, source, BuildMode.Development, packages, path).map(_ => ())

  /** Finds the errors in all files of these packages. That includes those which only show when the
    * functions become machine code, such as changeable data that two `Future`s share.
    */
  def checkFiles(packages: Packages, paths: List[List[String]]): Either[String, Unit] =
    val loaded = Loader.loadAll(packages, paths)
    loaded.files.flatMap(Typer.checkFiles) match
      case Left(errors)   => Left(shown(errors, loaded))
      case Right(program) =>
        Lowering.lower(program, BuildMode.Development, loaded.sources, without).flatMap { lowered =>
          val problems = Checker.check(lowered)
          if problems.isEmpty then Right(()) else Left(problems.mkString("\n"))
        }

  /** Finds the queries for a database in these files. */
  def queriesIn(loaded: Loaded): Either[String, List[DatabaseQuery]] = loaded.files.flatMap(Typer.queriesIn).left.map(shown(_, loaded))

  /** Tells what the calls of `inject` in these files create. */
  def injectionsIn(loaded: Loaded): Either[String, List[String]] =
    loaded.files.flatMap(Typer.injectionsIn).left.map(shown(_, loaded))
      .map(_.map(one => (s"${loaded.sources.place(one.span)}: ${one.lines.head}" :: one.lines.tail).mkString("\n")))

  /** Makes an executable out of all tests in these files. With an index as its argument, it runs that one. */
  def compileTests(loaded: Loaded, executable: Path): Either[String, List[Test]] =
    for
      (program, tests) <- loaded.files.flatMap(Typer.checkTests).left.map(shown(_, loaded))
      lowered <- if tests.isEmpty then Right(None) else Lowering.lower(program, BuildMode.Development, loaded.sources, without).map(Some(_))
      _ <- lowered.fold(Right(()))(compile(_, executable))
    yield tests

  private def shown(errors: List[SourceError], loaded: Loaded): String = errors.map(loaded.sources.render).mkString("\n\n")

  private def lowered(file: String, source: String, mode: BuildMode, packages: Packages, path: List[String]): Either[String, Program] =
    val loaded = Loader.load(file, source, packages, path)
    loaded.files.flatMap(Typer.checkAll) match
      case Left(errors)   => Left(shown(errors, loaded))
      case Right(program) => Lowering.lower(program, mode, loaded.sources, without, report)

  /** Compiles the internal tree. */
  def compile(program: Program, executable: Path): Either[String, Unit] =
    Checker.check(program) match
      case Nil =>
        // Only a program with a `Future` or a `Dataset` has to pay for several threads.
        val threads = if program.taskRunner.isDefined && this.threads.isOne then Threads.Several else this.threads
        val all = threads.options ++ Option.when(checkMemory)("-DJEZ_CHECK_MEMORY") ++ options
        val steps = List[(String, Program => Program, Program => List[String])](
          ("Inlining", if without(Pass.Inlining) then identity else Inlining.inline, Checker.check),
          ("Views", if without(Pass.Views) then identity else Views.insert, Checker.check),
          ("Loops", if without(Pass.Loops) then identity else Loops.simplify(_, report), Checker.check),
          ("Cancelling", Cancelling.insert, Checker.check),
          ("Exits", Exits.remove, program => Checker.check(program) ++ Leftovers.returns(program)),
          ("Counting", Counting.insert, program => Checker.check(program) ++ Leftovers.borrowed(program))
        )
        val counted = steps.foldLeft[Either[String, Program]](Right(program)) { case (before, (name, change, check)) =>
          before.flatMap { program =>
            val changed = change(program)
            val problems = if verifies then check(changed) else Nil
            if problems.isEmpty then Right(changed) else Left(problems.map(problem => s"after $name: $problem").mkString("\n"))
          }
        }
        counted.flatMap { counted =>
          report.foreach(_.addCounting(counted))
          val text = Emitter.emit(counted, checkMemory, threads, sanitizer = options.collectFirst { case s"-fsanitize=$name" => name }, reuses = !without(Pass.Reuse), verifies = verifies, locates = report.isDefined)
          clang.link(text, executable, all, MathCode.of(program) ++ ZoneCode.of(program) ++ program.parts, report.map(report => report.addRecord))
        }
      case problems => Left(problems.mkString("\n"))
