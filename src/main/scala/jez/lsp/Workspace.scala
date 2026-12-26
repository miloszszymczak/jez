package jez.lsp

import java.nio.file.{Files, Path}

import scala.collection.mutable

import jez.{Dependencies, GitCache, Loaded, Loader, Modules, PackageIndex, Packages, Project}
import jez.llvm.ObjectCache
import jez.syntax.{Definition, Import, Names, Parser, SourceError}
import jez.typed.{Annotations, Library, Notes}

/** The files that an editor shows, and the projects around them. */
final class Workspace:

  /** The texts in the editor, which can be newer than those on disk. */
  val opened: mutable.Map[Path, String] = mutable.LinkedHashMap.empty

  def read(file: Path): String = opened.getOrElse(file.toAbsolutePath.normalize, Packages.read(file))

  /** The folder of the project that a file belongs to. */
  def projectOf(file: Path): Option[Path] =
    Option(file.getParent).flatMap(Project.around).filter { folder =>
      parsed(folder).toOption.exists(project => file.startsWith(project.source) || file.startsWith(project.test))
    }

  /** Only what is saved counts, because the packages of a project can come from the network. */
  private def parsed(folder: Path): Either[SourceError, Project] = Project.parse(folder, Packages.read(folder.resolve(Project.fileName)))

  /** The packages of a project stay the same as long as these texts do. */
  private val known = mutable.Map.empty[Path, (List[String], Either[String, Modules])]

  private def modulesOf(project: Project): Either[String, Modules] =
    def lock =
      val file = project.folder.resolve(Dependencies.lockName)
      if Files.exists(file) then Files.readString(file) else ""
    known.get(project.folder) match
      case Some((texts, modules)) if texts == List(project.text, lock) => modules
      case _ =>
        val cache = GitCache(ObjectCache.folder.getOrElse(Path.of(sys.props("java.io.tmpdir"), "jez")), isOffline = false)
        val index = sys.env.get("JEZ_INDEX").filter(_.nonEmpty).getOrElse(PackageIndex.usual)
        val modules = Dependencies(project, cache, Project.address(index)).modules()
        known(project.folder) = (List(project.text, lock), modules)
        modules

  /** What can be wrong with the file of a project. */
  def problemOf(folder: Path): Option[SourceError] = Project.parse(folder, read(folder.resolve(Project.fileName))) match
    case Left(error) => Some(error)
    case Right(_)    => parsed(folder).toOption.flatMap(modulesOf(_).left.toOption).map(message => SourceError(message.linesIterator.next(), jez.syntax.Span(0, 0)))

  /** Loads the project of a file, or the file with what it needs. */
  def load(file: Path): Loaded =
    val found = for
      folder  <- projectOf(file)
      project <- parsed(folder).toOption
    yield
      val packages = modulesOf(project).fold(_ => Packages.in(List(project.source, project.test), read), _.files(withTests = true, read))
      Loader.recoverAll(packages, paths(project))
    found.getOrElse(Loader.recover(file.toString, read(file), Packages.around(file, read)))

  private def paths(project: Project): List[List[String]] =
    project.files.map(_._2).distinct

  def check(file: Path): Analysis = Analysis(load(file))

  /** Finds the names that could stand in a place of a file. */
  def candidates(file: Path, offset: Int): List[Notes.Candidate] =
    val text = read(file)
    def isPart(c: Char) = c == '_' || c.isLetterOrDigit
    val start = text.lastIndexWhere(!isPart(_), offset - 1) + 1
    val end = text.indexWhere(!isPart(_), offset) match
      case -1  => text.length
      case end => end
    val marked = text.substring(0, offset) + Workspace.marker + text.substring(end)
    if start < text.length && start < offset && text(start).isDigit then Nil
    else withText(file, marked) {
      val loaded = load(file)
      loaded.sources.all.find(source => Workspace.isSame(source.name, file)) match
        case None => Nil
        case Some(source) =>
          val at = source.start + offset
          val statements = loaded.all.find(_.source.contains(source)).fold(Nil)(_.tree.statements)
          statements.collectFirst { case one: Import if one.span.start <= at && at <= one.span.end + Workspace.marker.length => one } match
            case Some(_) => imported(file, marked.substring(marked.lastIndexOf('\n', offset - 1) + 1, offset))
            case None =>
              val found = Analysis(loaded, Some(Notes.Marker(Workspace.marker, at))).notes.candidates
              // An annotation that still has nothing behind it could be any of them.
              def isAnnotation = Names.in(marked, 0).exists(one => one.isAnnotation && one.name.endsWith(Workspace.marker))
              if found.isEmpty && isAnnotation then Annotations.candidates() else found
    }

  /** Uses another text for a file for a moment. */
  def withText[T](file: Path, text: String)(use: => T): T = withTexts(Map(file -> text))(use)
  def withTexts[T](texts: Map[Path, String])(use: => T): T =
    val before = texts.keys.map(file => file -> opened.get(file)).toList
    for (file, text) <- texts do opened(file) = text
    try use
    finally for (file, old) <- before do old.fold(opened -= file)(opened(file) = _): Unit

  /** What can stand in an import after `line`. */
  private def imported(file: Path, line: String): List[Notes.Candidate] =
    val written = line.trim.stripPrefix("import").trim
    val path = written.takeWhile(_ != '{').split("\\.", -1).toList.init.map(_.trim)
    val all = exports(file)
    val packages = all.keys.filter(one => one.startsWith(path) && one.length > path.length).map(_(path.length)).toList.distinct
    packages.map(Notes.Candidate(_, Notes.Kind.Package, "")) ++ all.getOrElse(path, Nil)

  /** The names that a file can import, by their packages. */
  def exports(file: Path): Map[List[String], List[Notes.Candidate]] =
    val own = projectOf(file).flatMap(parsed(_).toOption) match
      case Some(project) =>
        val packages = modulesOf(project).toOption.toList.flatMap(_.imported.toList)
        def in(folder: Path, start: List[String]) = Project.files(folder).map((other, path) => (start ++ path) -> definitions(read(other)))
        in(project.source, Nil) ++ packages.flatMap((name, folder) => in(folder, List(name)))
      case None          => Nil
    Workspace.library ++ own.groupMap(_._1)(_._2).view.mapValues(_.flatten).toMap

  private def definitions(text: String): List[Notes.Candidate] = Workspace.definitions(text)

object Workspace:
  /** Letters that no program has. */
  val marker = "\ua66e\ua66e"

  def isSame(name: String, file: Path): Boolean = Path.of(name).toAbsolutePath.normalize == file.toAbsolutePath.normalize

  private lazy val library: Map[List[String], List[Notes.Candidate]] =
    Library.packageTexts.map((path, texts) => path -> texts.flatMap(definitions))

  private def definitions(text: String): List[Notes.Candidate] =
    import Notes.{Candidate, Kind}
    val tree = Parser.recover(text).tree
    val names = tree.definitions.filter((name, isPrivate) => !isPrivate && !name.startsWith("_")).keySet
    val own = tree.statements.flatMap {
      case Definition.Function(_, name, _, _, _, _, _) if names(name) => List(Candidate(name, Kind.Function, ""))
      case Definition.Value(_, _, target, _, _)                       => target.names.filter(names).map(Candidate(_, Kind.Value, ""))
      case _                                                          => Nil
    }
    val types = (names -- own.map(_.name)).toList.map(Candidate(_, Kind.Type, ""))
    val methods = tree.extensionMethods.collect { case (name, false) if !name.startsWith("_") && name.head.isLetter => Candidate(name, Kind.Method, "") }
    own ++ types ++ methods
