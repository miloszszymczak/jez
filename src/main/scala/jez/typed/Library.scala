package jez.typed

import java.nio.charset.StandardCharsets.UTF_8

import scala.collection.mutable
import scala.jdk.CollectionConverters.*
import scala.util.Using

import jez.syntax.{Import, Parser, Source, SourceError, Sources}
import jez.typed.Typer.LibraryFile

/** The part of jez that is written in jez. Every program can use what is in
  * `library.jez` without an import. The packages have files of their own, which
  * are only read when a program imports them. The code of a function is only
  * checked when a program calls it, and only then is it compiled into the program.
  *
  * Names that start with `_` are for the library itself, so programs can't use them.
  */
final class Library private (core: LibraryFile):

  /** The types that programs can name. */
  val visibleTypes: Map[String, DataType] = core.types.filter((name, _) => !name.startsWith("_") && name != DataType.Option.name)

  def function(name: String): Signature = core.functions(name)

  /** A type of a package. */
  def requirement(path: List[String], name: String): DataType = filesIn(path).flatMap(_.types.get(name)).head

  /** A function of a package. */
  def function(path: List[String], name: String): Signature = filesIn(path).flatMap(_.functions.get(name)).head

  /** The names in a package that programs can import, and whether they are private. Empty if there is no such package. */
  def definitions(path: List[String]): Option[Map[String, Boolean]] =
    Option(filesIn(path)).filter(_.nonEmpty).map(_.flatMap(file => file.extensionMethods ++ file.definitions).groupMapReduce(_._1)(_._2)(_ && _))

  /** The packages that something has imported so far. */
  private val packages = mutable.LinkedHashMap.empty[List[String], Library.Package]
  private val stops = mutable.Map.empty[Set[List[String]], Stops]

  private[typed] def filesIn(path: List[String]): List[LibraryFile] = Library.synchronized {
    if !packages.contains(path) && Library.hasPackage(path) then load(path)
    packages.get(path).toList.flatMap(_.files)
  }

  /** Reads a package together with those that it imports, because they can import each other. */
  private def load(path: List[String]): Unit =
    val parsed = mutable.LinkedHashMap.empty[List[String], List[ProgramFile]]
    val waiting = mutable.Queue(path)
    def importsOf(files: List[ProgramFile]) = files.flatMap(_.tree.statements).collect { case one: Import => one.path }.distinct
    while waiting.nonEmpty do
      val next = waiting.dequeue()
      if !parsed.contains(next) && !packages.contains(next) then
        parsed(next) = Library.sourcesOf(next)
        val imports = importsOf(parsed(next))
        for one <- imports if !Library.hasPackage(one) do throw BrokenPackage(s"'${next.mkString(".")}' imports '${one.mkString(".")}', which isn't a package of the library")
        waiting ++= imports
    // The compiled program tells definitions apart by their package, also private ones.
    for (path, files) <- parsed do
      val names = files.flatMap(_.tree.definitions.keys)
      val twice = names.diff(names.distinct)
      if twice.nonEmpty then
        val message = s"two files of '${path.mkString(".")}' define ${twice.mkString(", ")}"
        throw (if Library.nativesIn(List(path)).isEmpty then IllegalStateException(message) else BrokenPackage(message))
    val checked = Typer.library(parsed.values.flatten.toList, core :: packages.values.flatMap(_.files).toList, Library.fail).groupBy(_.path)
    for (path, files) <- parsed do packages(path) = Library.Package(checked(path), importsOf(files))

  /** Tells what can stop a program that imports these packages. */
  def stopsWith(imported: List[List[String]]): Stops = Library.synchronized {
    val needed = mutable.LinkedHashSet.empty[List[String]]
    def add(path: List[String]): Unit = if filesIn(path).nonEmpty && needed.add(path) then packages(path).imports.foreach(add)
    imported.foreach(add)
    stops.getOrElseUpdate(needed.toSet, Stops((core :: needed.toList.flatMap(packages(_).files)).flatMap(_.signatures)))
  }

  /** Checks all code of the library, for the tests. */
  def checkAll(): Unit = check(core :: Library.packageFiles.keys.toList.flatMap(filesIn))

  /** Checks all code of a package. */
  def checkAll(path: List[String]): Unit = check(filesIn(path))

  private def check(files: List[LibraryFile]): Unit =
    for file <- files; signature <- file.signatures do signature.body: Unit

/** Finds the functions and methods of the library that can stop the program.
  * They get the place of their call, so that the message can name a line of the
  * program and not one of the library. `signatures` are those that the program could reach.
  */
final class Stops private[typed] (signatures: List[Signature]):

  /** A function, or a class whose objects are created. */
  private type Part = Signature | DataType

  private val methodsByName = signatures.filter(_.self.isDefined).groupBy(_.name)
  private val decided = mutable.Map.empty[Part, Boolean]

  def canStop(function: Signature): Boolean = function.isLibrary && Library.synchronized(decide(function))

  /** Whether a trait's method can stop the program for some type of the library that extends the trait. */
  def canStopBehind(method: Signature): Boolean = Library.synchronized((method :: behind(method)).exists(canStop))

  /** Whether creating an object can stop the program. */
  def canStop(definition: DataType): Boolean = definition.isLibrary && Library.synchronized(decide(definition))

  /** Whether code of the library can stop the program. */
  def canStop(code: Expr): Boolean = Library.synchronized {
    val uses = Uses(code)
    uses.stops || uses.parts.exists(decide)
  }

  /** Looks only at what `start` uses, because reading code means that it must be checked. */
  private def decide(start: Part): Boolean =
    val used = mutable.LinkedHashMap.empty[Part, Set[Part]]
    val waiting = mutable.Queue(start)
    def spread(): Unit =
      val found = used.collect { case (part, parts) if !decided.contains(part) && parts.exists(decided.getOrElse(_, false)) => part }.toList
      for part <- found do decided(part) = true
      if found.nonEmpty then spread()
    while waiting.nonEmpty && !decided.contains(start) do
      val part = waiting.dequeue()
      if !used.contains(part) then
        if !decided.contains(part) then
          val uses = Uses(codeOf(part))
          used(part) = uses.parts.toSet
          if uses.stops then decided(part) = true else waiting ++= uses.parts
        if decided.getOrElse(part, false) then spread()
    // Nothing that is left leads to something that stops.
    if !decided.contains(start) then for part <- used.keys if !decided.contains(part) do decided(part) = false
    decided(start)

  private def codeOf(part: Part): Any = part match
    case function: Signature  => function.body
    case definition: DataType => definition.constructor.map(made => (made.before, made.after))

  /** What some code calls and creates, and whether it can stop the program by itself. */
  private final class Uses(code: Any):
    var stops = false
    val parts = mutable.LinkedHashSet.empty[Part]
    visit(code)

    private def visit(part: Any): Unit = part match
      case Expr.Builtin(Operation.Stop | Operation.StopAt | Operation.Fail | Operation.Add | Operation.TooBig(_) | _: Operation.WriteJson | _: Operation.ReadJson | _: Operation.CheckJson | _: Operation.ReadJsonKey | _: Operation.MakeJson | _: Operation.ReadRow | _: Operation.WriteRow | _: Operation.SqlTable | _: Operation.SqlValues | _: Operation.SqlValue, _, _) => stops = true
      case call: Expr.Call =>
        parts += call.function
        parts ++= behind(call.function)
        call.receiver.foreach(visit)
        call.args.foreach(visit)
      case Expr.Create(dataCase, _, args, _) =>
        parts += dataCase.definition
        args.foreach(visit)
      case _: (DataType | Signature | DataCase | Variable | Type) => ()
      case parts: Iterable[?] => parts.foreach(visit)
      case part: Product      => part.productIterator.foreach(visit)
      case _                  => ()

  /** A call of a trait's method can lead to any type that extends the trait. */
  private def behind(function: Signature): List[Signature] = function.owner.filter(_.isTrait).toList.flatMap { owner =>
    methodsByName.getOrElse(function.name, Nil).filter(_.owner.exists(one => Members.ancestors(one.self).exists(_.definition eq owner)))
  }

object Library:

  private final class Package(val files: List[LibraryFile], val imports: List[List[String]])

  /** The files of each package. Every `packages.txt` on the class path counts,
    * so the tests can have packages of their own.
    */
  private lazy val packageFiles: Map[List[String], List[String]] =
    val lists = getClass.getClassLoader.getResources("jez/packages.txt").asScala.toList
    val lines = lists.flatMap(list => String(Using.resource(list.openStream())(_.readAllBytes()), UTF_8).linesIterator)
    lines.map(_.trim).filter(_.nonEmpty).distinct.sorted.map { line =>
      val Array(path, file) = line.split(" +"): @unchecked
      path.split('.').toList -> file
    }.groupMap(_._1)(_._2)

  /** The native packages that programs have used so far. */
  private val natives = mutable.LinkedHashMap.empty[List[String], NativePackage]

  /** Makes a native package a part of the library, and returns its path. Each version of its files has a path of its own. */
  def add(one: NativePackage): List[String] = synchronized {
    natives.collectFirst { case (path, known) if known == one => path }.getOrElse {
      val path = List("jez", s"${one.name}${jez.Dependencies.mark}${natives.size + 1}")
      natives(path) = one
      path
    }
  }

  /** The native packages among some imports. */
  def nativesIn(imported: List[List[String]]): List[NativePackage] = synchronized(imported.distinct.flatMap(natives.get))

  private def hasPackage(path: List[String]): Boolean = natives.contains(path) || packageFiles.contains(path)

  private def sourcesOf(path: List[String]): List[ProgramFile] = natives.get(path) match
    case Some(one) => one.sources.map((name, text) => parse(name, text, path))
    case None      => packageFiles(path).map(file => parse(file, textOf(file), path))

  /** The files that have been read. */
  private val sources = mutable.ListBuffer.empty[Source]

  private def parse(file: String, text: String, path: List[String]): ProgramFile =
    val source = Source(file, text, sources.lastOption.fold(0)(_.next))
    sources += source
    Parser.parse(text, source.start).fold(error => fail(List(error)), ProgramFile(_, path.mkString("."), path))

  /** An error in the library is one of the compiler, except in a native package. */
  private def fail(errors: List[SourceError]): Nothing =
    val all = Sources(sources.toList)
    val message = errors.map(all.render).mkString("\n\n")
    val own = natives.values.flatMap(_.sources.map(_._1)).toSet
    if errors.exists(error => sources.findLast(_.start <= error.span.start).exists(source => own(source.name))) then throw BrokenPackage(message)
    else throw IllegalStateException(message)

  /** Where the definitions of the library are. */
  private[jez] val notes: Notes = Notes(onlyDefinitions = true)

  /** The files that have been read so far. */
  private[jez] def readSources: List[Source] = synchronized(sources.toList)

  /** The packages with the texts of their files. */
  private[jez] def packageTexts: Map[List[String], List[String]] = packageFiles.view.mapValues(_.map(textOf)).toMap

  /** Whether programs can't use a method that a type of the library gets from its traits. */
  private[jez] def lacks(tpe: String, isUnordered: Boolean, method: String): Boolean =
    tpe == DataType.Dataset.name && !Datasets.visible(method) || isUnordered && Bodies.needsPositions(method)

  /** All files of the library with their packages, names and texts. */
  private[jez] def packageFilesWithTexts: List[(List[String], String, String)] =
    ((Nil, "library.jez") :: packageFiles.toList.flatMap((path, files) => files.map(path -> _))).map((path, file) => (path, file, textOf(file)))

  private def textOf(file: String): String = String(Using.resource(getClass.getResourceAsStream(s"/jez/$file"))(_.readAllBytes()), UTF_8)

  lazy val standard: Library = synchronized(Library(Typer.library(List(parse("library.jez", textOf("library.jez"), Nil)), Nil, fail).head))
