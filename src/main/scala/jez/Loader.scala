package jez

import java.nio.charset.StandardCharsets.UTF_8
import java.io.IOException
import java.nio.file.LinkOption.NOFOLLOW_LINKS
import java.nio.file.{Files, InvalidPathException, Path}

import scala.annotation.unused
import scala.collection.mutable
import scala.collection.mutable.ListBuffer
import scala.jdk.CollectionConverters.*
import scala.util.Using

import jez.syntax.{Annotation, Expr, Import, ImportSelector, Node, Parser, Source, SourceError, SourceFile, Sources, Span, TextPiece}
import jez.typed.{Library, ProgramFile, TypeImport, UnreadFile}

/** Where a program finds its other files. */
trait Packages:
  /** The names and texts of the source files in a package, without the main file. The main file's package has an empty path. */
  def files(path: List[String]): List[(String, String)]

  /** What a path in an import stands for in a file of the package `from`. Packages of other projects have names of their own. */
  def pathFor(@unused from: List[String], path: List[String]): List[String] = path

  /** The packages of the program itself, where `inject` looks for services. */
  def folders: List[List[String]] = Nil

  /** Whether a file with this name belongs to the tests of the program. */
  def isTest(@unused name: String): Boolean = false

object Packages:
  /** For a program in a single file. */
  val none: Packages = _ => Nil

  /** The folder of the main file, and those below it. */
  def around(main: Path, read: Path => String = read): Packages = new Packages:
    private val root = Option(main.getParent).getOrElse(Path.of(""))
    def files(path: List[String]): List[(String, String)] = filesIn(root, path).filter(!Files.isSameFile(_, main)).map(file => file.toString -> read(file))
    override def folders: List[List[String]] = below(root, Nil)

  /** The folders that can be packages. Another project is none, and neither is a folder that nobody may read. */
  private def below(folder: Path, path: List[String]): List[List[String]] =
    val folders = try Using.resource(Files.list(folder))(_.iterator.asScala.toList) catch case _: IOException => Nil
    path :: folders.sorted.flatMap { one =>
      val name = one.getFileName.toString
      val isPackage = name.matches("[\\p{L}_][\\p{L}\\p{Nd}_]*") && Files.isDirectory(one, NOFOLLOW_LINKS) && !Files.exists(one.resolve(Project.fileName))
      if isPackage then below(one, path :+ name) else Nil
    }

  /** Several folders, whose files belong together if they have the same path. An editor can have newer texts of them. */
  def in(roots: List[Path], read: Path => String = read): Packages = path =>
    roots.flatMap(filesIn(_, path)).map(file => Project.shown(file) -> read(file))

  private def filesIn(root: Path, path: List[String]): List[Path] =
    // Linux without UTF-8 has no file names with some letters, and so no folder for them either.
    val folder = try Some(path.foldLeft(root)(_.resolve(_))) catch case _: InvalidPathException => None
    folder.filter(Files.isDirectory(_)).fold(Nil) { folder =>
      val found = Using.resource(Files.list(folder))(_.iterator.asScala.toList)
      found.filter(file => file.toString.endsWith(".jez") && Files.isRegularFile(file)).sorted
    }

  /** What isn't valid UTF-8 becomes a character that the lexer rejects, so such a file only matters if it is needed. */
  def read(file: Path): String = String(Files.readAllBytes(file), UTF_8)

/** The files of a program. The main one comes first. `errors` are about their syntax and their imports. */
final case class Loaded(sources: Sources, all: List[ProgramFile], errors: List[SourceError], broken: List[Span] = Nil, isIncomplete: Boolean = false):
  def files: Either[List[SourceError], List[ProgramFile]] = if errors.isEmpty then Right(all) else Left(errors)

/** Finds the files that a program needs. From a package, it takes only those
  * that define a name which the program mentions, so a folder can hold several
  * programs that have nothing to do with each other. Only for a program that
  * calls `inject`, it also takes all files with `@service`.
  */
object Loader:
  /** `path` is the package of the main file. */
  def load(name: String, text: String, packages: Packages, path: List[String] = Nil): Loaded = Loader(packages).load(name, text, path)

  /** Loads all files of these packages, whether something needs them or not. */
  def loadAll(packages: Packages, paths: List[List[String]]): Loaded = Loader(packages).loadAll(paths)

  /** The same for an editor, with trees also for files with errors. */
  def recoverAll(packages: Packages, paths: List[List[String]]): Loaded = Loader(packages, recovers = true).loadAll(paths)
  def recover(name: String, text: String, packages: Packages): Loaded = Loader(packages, recovers = true).load(name, text, Nil)

  /** Every name in a file, whatever it stands for. */
  private def mentions(file: SourceFile): Set[String] =
    val found = mutable.Set.empty[String]
    def visit(part: Any): Unit = part match
      case name: String            => found += name
      case _: TextPiece.Characters => ()
      case parts: Iterable[?]      => parts.foreach(visit)
      case part: Product           => part.productIterator.foreach(visit)
      case _                       => ()
    visit(file)
    found.toSet

  private def exists(part: Any)(isRight: PartialFunction[Any, Boolean]): Boolean =
    isRight.applyOrElse(part, _ => false) || (part match
      case parts: Iterable[?] => parts.exists(exists(_)(isRight))
      case part: Product      => part.productIterator.exists(exists(_)(isRight))
      case _                  => false
    )

  /** Whether some code has `inject[...]` in it. */
  private def injects(file: SourceFile): Boolean = exists(file) { case Expr.Brackets(Expr.Name("inject"), _, _) => true }

  private def services(part: Any): Int = part match
    case Annotation("service", _) => 1
    case parts: Iterable[?]       => parts.iterator.map(services).sum
    case part: Product            => part.productIterator.map(services).sum
    case _                        => 0

private final class Loader(packages: Packages, recovers: Boolean = false):
  import Loader.*

  private final class File(val source: Source, val path: List[String]):
    val tree: Either[SourceError, SourceFile] = parse(source).map(withPaths)

    private def withPaths(tree: SourceFile): SourceFile = tree.copy(statements = tree.statements.map {
      case one: Import => located(one, path)
      case other       => other
    })(using tree.span)

    /** What can be read of a file with a syntax error. */
    lazy val readable: SourceFile = tree.getOrElse(withPaths(Parser.recover(source.text, source.start).tree))

    private def writtenServices = "@\\s*service\\b".r.findAllIn(source.text).length
    def hasServices: Boolean = writtenServices > 0 && (tree.isLeft || services(readable) > 0)

    /** Whether a syntax error hides that there is a service. */
    def losesServices: Boolean = tree.isLeft && services(readable) < writtenServices
    val defined: Map[String, Boolean] = tree.fold(_ => Map.empty, _.definitions)

    private val extensionMethods: Map[String, Boolean] = tree.fold(_ => Map.empty, _.extensionMethods)

    def contains(name: String): Boolean = defined.contains(name) || extensionMethods.contains(name)

    /** Whether code in the package `from` can use a definition with this name. */
    def defines(name: String, from: List[String]): Boolean = defined.get(name).exists(isPrivate => !isPrivate || from == path)

    /** The same, also for a method of an extension. */
    def offers(name: String, from: List[String]): Boolean =
      defines(name, from) || extensionMethods.get(name).exists(isPrivate => !isPrivate || from == path)

  private def parse(source: Source): Either[SourceError, SourceFile] =
    if !recovers then Parser.parse(source.text, source.start)
    else
      val found = Parser.recover(source.text, source.start)
      errors ++= found.errors
      broken ++= found.broken
      isIncomplete ||= found.isIncomplete
      Right(found.tree)

  private val broken = ListBuffer.empty[Span]
  private var isIncomplete = false
  private val sources = ListBuffer.empty[Source]
  private val opened = mutable.Map.empty[List[String], List[File]]
  private val errors = ListBuffer.empty[SourceError]

  private def open(name: String, text: String, path: List[String]): File =
    val source = Source(name, text, sources.lastOption.fold(0)(_.next))
    sources += source
    File(source, path)

  /** The import with the path that its package has in the whole program. */
  private def located(one: Import, from: List[String]): Import = one.path match
    case Nil =>
      // `import money` can't have others with it.
      one.selectors match
        case List(selector @ (ImportSelector.Named(_) | ImportSelector.Renamed(_, _))) =>
          val (name, alias) = selector match
            case ImportSelector.Renamed(name, alias) => (name, alias)
            case ImportSelector.Named(name)          => (name, name)
          val path = packages.pathFor(from, List(name))
          if path == List(name) || path.isEmpty then one
          else Import(path.init, List(if path.last == alias then ImportSelector.Named(alias)(using selector.span) else ImportSelector.Renamed(path.last, alias)(using selector.span)))(using one.span)
        case _ => one
    case path => one.copy(path = packages.pathFor(from, path))(using one.span)

  /** The files of a package. */
  private def filesIn(path: List[String]): List[File] =
    opened.getOrElseUpdate(path, packages.files(path).map(open(_, _, path)))

  private def load(name: String, text: String, path: List[String]): Loaded =
    val main = open(name, text, path)
    opened(path) = main :: packages.files(path).filter(_._1 != name).map(open(_, _, path))
    loaded(List(main))

  private def loadAll(paths: List[List[String]]): Loaded = loaded(paths.flatMap(filesIn))

  /** Loads what these files need, and the files themselves. */
  private def loaded(start: List[File]): Loaded =
    val needed = mutable.LinkedHashSet.from(start)
    val waiting = mutable.Queue.from(start)
    val result = ListBuffer.empty[ProgramFile]
    val looked = ListBuffer.empty[(File, Set[String], List[File])]
    val usedBy = mutable.Map.empty[File, List[File]].withDefaultValue(Nil)

    /** With `isExtra`, only `inject` can need these files. Until it does, their mistakes don't matter. */
    def look(isExtra: Boolean): Unit = while waiting.nonEmpty do
      val file = waiting.dequeue()
      val before = errors.length
      for error <- file.tree.left do errors += error
      for tree <- if isExtra then Some(file.readable) else file.tree.toOption do
        val imports = tree.statements.collect { case one: Import => one }
        val byName = imports.flatMap(imported(_, file.path))
        val (fromPackages, fromTypes) = imports.partitionMap(one => typeOf(one, file.path).toRight(one))
        val whole = fromPackages.flatMap(one => one.selectors.collect { case ImportSelector.Named(name) => (name, one.path :+ name); case ImportSelector.Renamed(name, alias) => (alias, one.path :+ name) })
          .filter((_, path) => isPackage(path) && !offersAny(path.init, path.last, file.path))
        val open = file.path :: whole.map(_._2) ++ fromPackages.filter(_.selectors.exists(_.isInstanceOf[ImportSelector.All])).map(_.path)
        val candidates = open.distinct.filterNot(_.headOption.contains("jez")).flatMap(filesIn).filter(_ ne file)
        val names = mentions(tree) -- file.defined.keys
        val byMention = candidates.filter(other => names.exists(other.offers(_, file.path)))
        for other <- byName ++ byMention if needed.add(other) do waiting += other
        val unread = candidates.flatMap(other => other.tree.left.toOption.map(UnreadFile(other.source.text, _)))
        looked += ((file, names ++ imports.flatMap(_.selectors.flatMap(nameIn)), (candidates ++ imports.filterNot(one => isLibrary(one.path)).flatMap(one => filesIn(one.path))).distinct))
        usedBy(file) = byName ++ byMention
        val problems = Option.when(isExtra)(errors.drop(before).toList)
        if isExtra then errors.dropRightInPlace(errors.length - before)
        result += ProgramFile(tree, file.source.name, file.path, unread, packages = whole.toMap, fromTypes = fromTypes, source = Some(file.source), isTest = packages.isTest(file.source.name), extra = problems)

    look(isExtra = false)
    if looked.exists((file, names, _) => names("inject") && injects(file.readable) && !usedBy(file).exists(_.defines("inject", file.path))) then
      val withServices = packages.folders.flatMap(filesIn).filter(file => file.hasServices && !packages.isTest(file.source.name))
      for file <- withServices if needed.add(file) do waiting += file
      look(isExtra = !recovers)
      // Otherwise, a list would miss a service without a word about it.
      if !recovers then for file <- withServices if file.losesServices; error <- file.tree.left do errors += error
      // A name in a file with a syntax error is only known now.
      val unreadable = looked.toList.map(_._1).filter(_.tree.isLeft)
      if unreadable.nonEmpty then
        for (file, names, candidates) <- looked do
          usedBy(file) ++= unreadable.filter(other => (other ne file) && candidates.contains(other) && other.readable.definitions.keys.exists(names))
    val uses = usedBy.map((file, others) => file.source.start -> others.map(_.source.start).distinct)
    val found = errors.toList.distinct.sortBy(_.span.start)
    Loaded(Sources(sources.toList), result.toList.map(one => one.copy(uses = uses(one.source.get.start))), found, broken.toList, isIncomplete)

  private def isLibrary(path: List[String]): Boolean = path.headOption.contains("jez")

  private def isPackage(path: List[String]): Boolean =
    if isLibrary(path) then Library.standard.definitions(path).isDefined else filesIn(path).nonEmpty

  /** Whether a package has a definition with this name. */
  private def offersAny(path: List[String], name: String, from: List[String]): Boolean =
    if isLibrary(path) then Library.standard.definitions(path).exists(_.contains(name)) else filesIn(path).exists(_.offers(name, from))

  /** For an import whose path leads to a type, the package and the name of that type. */
  private def typeOf(one: Import, from: List[String]): Option[TypeImport] =
    if isPackage(one.path) then None
    else
      one.path.indices.reverse.map(one.path.splitAt).find((path, _) => isPackage(path) || path.isEmpty)
        .filter((path, names) => offersAny(path, names.head, from))
        .map((path, names) => TypeImport(path, names, one))

  private def nameIn(selector: ImportSelector): Option[String] = selector match
    case ImportSelector.Named(name)      => Some(name)
    case ImportSelector.Renamed(name, _) => Some(name)
    case ImportSelector.Hidden(name)     => Some(name)
    case ImportSelector.All()            => None

  /** Returns the files with the definitions that an import names. Reports what doesn't exist. */
  private def imported(one: Import, from: List[String]): List[File] =
    val path = one.path
    val shown = path.mkString(".")
    def report(message: String, node: Node): Unit = errors += SourceError(message, node.span)
    def missing(name: String) = s"the package '$shown' has no '$name'"
    def hidden(name: String) = s"'$name' is private in the package '$shown'"
    def isWhole(name: String) = isPackage(path :+ name)
    val ofType = typeOf(one, from)
    if ofType.isDefined then ofType.toList.filterNot(one => isLibrary(one.path)).flatMap(one => filesIn(one.path).filter(_.offers(one.names.head, from)))
    else if isLibrary(path) then
      Library.standard.definitions(path) match
        case None if path == List("jez") =>
          for selector <- one.selectors; name <- nameIn(selector) if !isWhole(name) do report(missing(name), selector)
        case None => report(s"there is no package '$shown'", one)
        case Some(definitions) =>
          for selector <- one.selectors; name <- nameIn(selector) if definitions.contains(name) || !isWhole(name) do
            if !definitions.contains(name) then report(missing(name), selector)
            else if definitions(name) then report(hidden(name), selector)
      Nil
    else if filesIn(path).isEmpty && path.nonEmpty && !one.selectors.exists(nameIn(_).exists(isWhole)) then
      report(s"there is no package '$shown'", one)
      Nil
    else
      one.selectors.flatMap { selector =>
        nameIn(selector).toList.flatMap { name =>
          val found = filesIn(path).filter(_.offers(name, from))
          val unread = filesIn(path).flatMap(_.tree.left.toOption)
          found match
            // Several files can extend different types with a method of the same name.
            case _ :: _ if found.count(_.defines(name, from)) <= 1 => ()
            case _ :: _ =>
              val files = found.filter(_.defines(name, from)).map(file => s"'${file.source.name}'")
              report(s"'$name' is defined in ${files.init.mkString(", ")} and ${files.last}, so it isn't clear which one is meant", selector)
            case Nil if name == "main"                              => report("'main' can't be imported", selector)
            case Nil if filesIn(path).exists(_.contains(name)) => report(hidden(name), selector)
            case Nil if unread.nonEmpty                             => errors ++= unread // one of them may define it
            case Nil if isWhole(name)                               => ()
            case Nil if path.isEmpty                                => report(s"there is no package '$name'", selector)
            case Nil                                                => report(missing(name), selector)
          if selector.isInstanceOf[ImportSelector.Hidden] then Nil else found
        }
      }
