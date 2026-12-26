package jez

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}

import scala.collection.mutable

import jez.ProjectFile.{Fields, Items, Text, fail}
import jez.llvm.ObjectCache
import jez.syntax.{SourceError, Span}
import jez.typed.{Library, NativePackage}

/** An entry in `dependencies`. `span` is its place in `project.jp`. */
final case class Dependency(name: String, from: Dependency.From, span: Span)

object Dependency:
  enum From:
    /** From a Git repository, where versions are tags. */
    case Git(url: String, requirement: Requirement)

    /** The index knows the address. */
    case Index(name: String, requirement: Requirement)
    case Folder(path: Path)

/** A project with all packages that it needs. Each one, and the project itself
  * with the name "", has the names that it gives to others.
  */
final class Modules(project: Project, packages: Map[String, Modules.Module]):

  /** With `withTests`, the files in the test folder belong to the packages of the project too. */
  def files(withTests: Boolean, read: Path => String = Packages.read): Packages =
    val own = Packages.in(Option.when(project.native.isEmpty)(project.source).toList ++ Option.when(withTests)(project.test), read)
    val natives = packages.collect { case (name, Modules.Module(source, _, Some(own))) => name -> Library.add(NativePackage.in(own, source, read)) }
    new Packages:
      def files(path: List[String]): List[(String, String)] = path match
        case name :: rest if packages.contains(name) && name.nonEmpty => Packages.in(List(packages(name).source)).files(rest)
        case _                                                         => own.files(path)

      override def folders: List[List[String]] = (if project.native.isEmpty then Project.files(project.source) else Nil).map(_._2).distinct
      override def isTest(name: String): Boolean = Path.of(name).toAbsolutePath.normalize.startsWith(project.test.toAbsolutePath.normalize)

      override def pathFor(from: List[String], path: List[String]): List[String] =
        val module = from.headOption.filter(packages.contains).getOrElse("")
        def start(name: String) = natives.getOrElse(name, if name.isEmpty then Nil else List(name))
        if path.head == "jez" then path
        else
          packages(module).names.get(path.head) match
            case Some(other) => start(other) ++ path.tail
            case None if module.isEmpty && project.native.isDefined && path.head == project.name => start(module) ++ path.tail
            case None => (if module.isEmpty then Nil else List(module)) ++ path

  /** The native packages that the project itself can import, by the names that it gives them. */
  private def natives: Map[String, List[String]] =
    packages("").names.map((alias, name) => alias -> packages(name)).collect { case (alias, Modules.Module(source, _, Some(own))) =>
      alias -> Library.add(NativePackage.in(own, source, Packages.read))
    }

  /** The packages that the project itself can import: the folders of their files, by the names that it gives them. */
  def imported: Map[String, Path] = packages("").names.map((alias, name) => alias -> packages(name).source)

  /** For a program that imports the tools behind `jez sql` from the package `driver`, if the project has a driver. */
  def driver: Option[Packages] =
    natives.toList.sortBy(_._1).map(_._2).find(path => Library.standard.definitions(path).exists(_.contains("SqlTools"))).map { found =>
      new Packages:
        def files(path: List[String]): List[(String, String)] = Nil
        override def pathFor(from: List[String], path: List[String]): List[String] = if path.head == "driver" then found ++ path.tail else path
    }

object Modules:
  /** `native` is the name of a native package, which every program knows it by. */
  final case class Module(source: Path, names: Map[String, String], native: Option[String] = None)

/** Finds the versions of all packages that a project needs: the newest ones
  * that fit all, or those of `project.lock` as long as they fit. Different lines
  * of versions, such as 1.x and 2.x, can be there side by side.
  *
  * `isUpdated` tells for which packages the lock file doesn't count.
  */
final class Dependencies(project: Project, cache: GitCache, index: String, isLocked: Boolean = false, isUpdated: String => Boolean = _ => false):
  import Dependencies.*
  import Dependency.From

  private val lockFile = project.folder.resolve(lockName)
  private val written = if Files.exists(lockFile) then Files.readString(lockFile) else ""

  /** One line of versions of one repository. */
  private type Key = (String, (Int, Int))

  private lazy val locked: List[Locked] =
    ProjectFile.parse(written).flatMap(fields => attempt(entries(fields))).fold(error => throw Problem(error.render(Project.shown(lockFile), written)), identity)

  /** Returns what the project needs, and brings the lock file up to date. */
  def modules(): Either[String, Modules] =
    try
      val (modules, needed) = resolved()
      val text = show(needed)
      if text != written then
        if isLocked then throw Problem(s"$lockName doesn't fit ${Project.fileName}, and '--locked' doesn't change it")
        if needed.isEmpty then Files.deleteIfExists(lockFile): Unit else Files.writeString(lockFile, text): Unit
      Right(modules)
    catch case problem: Problem => Left(problem.message)

  private val chosen = mutable.Map.empty[(Key, Set[Requirement]), (Locked, Project)]
  private val versions = mutable.Map.empty[String, Map[Version, String]]
  private val folders = mutable.Map.empty[Path, Project]

  /** Other requirements lead to other versions, which can bring other requirements. So this starts again until nothing changes. */
  private def resolved(): (Modules, List[Locked]) =
    @annotation.tailrec def from(known: Map[Key, Set[Requirement]], rounds: Int): (Modules, List[Locked]) =
      val (modules, needed, found) = follow(known)
      if found == known then (modules, needed)
      else if rounds == 0 then throw Problem("the packages that this project needs don't fit together, whatever their versions are")
      else from(found, rounds - 1)
    from(Map.empty, 50)

  /** Goes through all packages from the project on. `known` are the requirements of the last time. */
  private def follow(known: Map[Key, Set[Requirement]]): (Modules, List[Locked], Map[Key, Set[Requirement]]) =
    val found = mutable.Map.empty[Key, Set[Requirement]]
    val names = mutable.Map[Path | Key, String](project.folder -> "")
    val modules = mutable.Map.empty[String, Modules.Module]
    val needed = mutable.LinkedHashMap.empty[Key, Locked]

    def nameFor(key: Path | Key, name: String): String =
      val all = names.values.toSet
      val made = Iterator.from(1).map(count => s"$name$mark${if count == 1 then "" else count}").find(!all(_)).get
      names(key) = made
      made

    def add(name: String, one: Project, isFromGit: Boolean): Unit =
      val others = one.dependencies.map { dependency =>
        def problem(message: String) = throw Problem(SourceError(message, dependency.span).render(Project.shown(one.folder.resolve(Project.fileName)), one.text))
        def fromGit(url: String, requirement: Requirement, indexName: Option[String]): String =
          val key = (url, requirement.line)
          found(key) = found.getOrElse(key, Set.empty) + requirement
          names.getOrElse(key, {
            val all = known.getOrElse(key, Set.empty) + requirement
            val (locked, other) = chosen.getOrElseUpdate((key, all), choose(dependency.name, url, all, indexName).fold(problem, identity))
            if other.native.isDefined && !isTrusted(url) then problem(s"'${other.name}' is a native package, and those only come from a folder or from github.com/jez-lang")
            for message <- problemWith(other) do problem(message)
            val name = nameFor(key, other.name)
            needed(key) = locked
            add(name, other, isFromGit = true)
            name
          })
        dependency.name -> (dependency.from match
          case From.Folder(path) =>
            if isFromGit then problem("a package from Git can't depend on a folder")
            names.getOrElse(path, {
              if !Files.isRegularFile(path.resolve(Project.fileName)) then problem(s"there is no ${Project.fileName} in ${Project.shown(path)}")
              val other = folders.getOrElseUpdate(path, Project.read(path).fold(message => throw Problem(message), identity))
              for message <- problemWith(other) do problem(message)
              val name = nameFor(path, other.name)
              add(name, other, isFromGit = false)
              name
            })
          case From.Git(url, requirement)    => fromGit(url, requirement, None)
          case From.Index(name, requirement) => fromGit(addressOf(name).fold(problem, identity), requirement, Some(name))
        )
      }
      modules(name) = Modules.Module(one.source, others.toMap, one.native.map(_ => one.name))

    /** What keeps this compiler from using a native package. All of them share the names of their functions in C. */
    def problemWith(one: Project): Option[String] =
      if one.native.exists(!NativePackage.versions(_)) then
        Some(s"'${one.name}' ${one.version} needs version ${one.native.get} of the native interface, and this jez has ${NativePackage.versions.toList.sorted.mkString(" and ")}. Use another version of either")
      else Option.when(one.native.isDefined && modules.values.exists(_.native.contains(one.name)))(s"a program can only have one version of '${one.name}', because it is a native package")

    for message <- problemWith(project) do throw Problem(message)
    add("", project, isFromGit = false)
    (Modules(project, modules.toMap), needed.values.toList, found.toMap)

  private val addresses = mutable.Map.empty[String, Either[String, String]]

  /** The address of a package in the index. */
  private def addressOf(name: String): Either[String, String] = addresses.getOrElseUpdate(name, {
    locked.find(one => one.index.contains(name) && !isUpdated(name)).map(one => Right(one.url)).getOrElse {
      PackageIndex(cache, index).find(name, isUpdated(name)).map(_.url)
    }
  })

  /** Finds the version of one package, and gets its files. */
  private def choose(name: String, url: String, all: Set[Requirement], indexName: Option[String]): Either[String, (Locked, Project)] =
    val old = locked.find(one => one.url == url && one.version.line == all.head.line && all.forall(_.fits(one.version)))
    old.filter(one => !isUpdated(one.name) && !isUpdated(name)) match
      case Some(one) =>
        val files = cache.existing(one.commit).map(Right(_)).getOrElse {
          for
            tag <- versionsOf(url).flatMap(_.get(one.version).toRight(s"$url has no version ${one.version} any more, but $lockName names it"))
            (commit, files) <- cache.copy(url, tag)
            _ <- Either.cond(commit == one.commit, (), s"the tag '$tag' of $url isn't the commit that $lockName names. Someone has moved it")
          yield files
        }
        for
          files <- files
          other <- read(name, files)
          _ <- Either.cond(checksum(other) == one.checksum, (), s"the files of '$name' ${one.version} aren't those that $lockName names. They are in $files")
        yield (one.copy(index = indexName), other)
      case None =>
        for
          versions <- versionsOf(url)
          version <- versions.keys.filter(version => all.forall(_.fits(version))).maxOption.toRight(noVersion(name, url, all, versions.keys.toList))
          (commit, files) <- cache.copy(url, versions(version))
          other <- read(name, files)
        yield (Locked(other.name, version, url, indexName, commit, checksum(other)), other)

  private def versionsOf(url: String): Either[String, Map[Version, String]] =
    versions.get(url).map(Right(_)).getOrElse(cache.versions(url).map { found =>
      versions(url) = found
      found
    })

  private def noVersion(name: String, url: String, all: Set[Requirement], versions: List[Version]): String =
    val wanted = all.map(one => s"\"${one.text}\"").toList.sorted
    if versions.isEmpty then s"$url has no versions. They are tags such as 'v1.2.0'"
    else if wanted.length == 1 then s"'$name' has no version that fits ${wanted.head}. The newest one is ${versions.max}"
    else s"'$name' has no version that fits ${wanted.init.mkString(", ")} and ${wanted.last}, which this project needs at the same time"

object Dependencies:
  val lockName = "project.lock"

  /** Stands behind the names of packages in paths, so that they can't be mistaken for folders. No source can have it. */
  val mark = '\u0001'

  /** Removes what the user didn't write. */
  def shown(message: String): String = message.replaceAll(s"jez\\.([a-z0-9_-]+)$mark\\d*", "$1").replaceAll(s"$mark\\d*", "")

  /** Whether a native package can come from this address. Those on this computer are the user's own. */
  private[jez] def isTrusted(url: String): Boolean =
    url.startsWith("file://") || url.matches("(https://|ssh://git@|git@)github\\.com[/:]jez-lang/[\\w.-]+")

  private final class Problem(val message: String) extends Exception(message, null, false, false)

  private final case class Locked(name: String, version: Version, url: String, index: Option[String], commit: String, checksum: String)

  private def attempt[A](action: => A): Either[SourceError, A] =
    try Right(action)
    catch case failure: ProjectFile.Failure => Left(failure.error)

  private def entries(fields: Fields): List[Locked] =
    fields.get("packages") match
      case Some(Items(values, _)) =>
        values.map {
          case one: Fields =>
            def optional(name: String) = one.get(name).map {
              case Text(text, _) => text
              case other         => fail("this needs a text", other.span)
            }
            def needed(name: String) = optional(name).getOrElse(fail(s"this entry has no '$name'", one.span.copy(end = one.span.start + 1)))
            val version = Version.parse(needed("version")).getOrElse(fail("a version has three numbers, as in 1.2.0", one.get("version").get.span))
            val commit = needed("commit")
            if !commit.matches("[0-9a-f]{40,64}") then fail("this isn't the name of a commit", one.get("commit").get.span)
            Locked(needed("name"), version, needed("git"), optional("index"), commit, needed("sha256"))
          case other => fail("this needs '{ ... }'", other.span)
        }
      case Some(other) => fail("'packages' needs a list", other.span)
      case None        => Nil

  private def show(all: List[Locked]): String =
    if all.isEmpty then ""
    else
      val entries = all.sortBy(one => (one.name, one.version.toString, one.url)).map { one =>
        val index = one.index.fold("")(name => s"    index = \"$name\"\n")
        s"""  {
           |    name = ${one.name}
           |    version = ${one.version}
           |    git = "${one.url}"
           |$index    commit = "${one.commit}"
           |    sha256 = "${one.checksum}"
           |  }
           |""".stripMargin
      }
      s"# jez writes this file. Keep it in Git, so that everyone gets the same versions.\npackages = [\n${entries.mkString}]\n"

  /** Reads the project of a package. `name` is only for messages. */
  private def read(name: String, folder: Path): Either[String, Project] =
    if !Files.isRegularFile(folder.resolve(Project.fileName)) then Left(s"'$name' isn't a package of jez, because it has no ${Project.fileName}")
    else Project.read(folder).left.map(error => s"'$name' can't be used, because of its ${Project.fileName}:\n$error")

  /** Covers everything that a build reads. */
  private def checksum(project: Project): String =
    val code = if project.native.isDefined then NativePackage.codeIn(project.source) else Nil
    val files = project.folder.resolve(Project.fileName) :: Project.files(project.source).map(_._1) ++ code
    ObjectCache.key(files.flatMap(file => List(project.folder.relativize(file).toString.getBytes(UTF_8), Files.readAllBytes(file))))
