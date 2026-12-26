package jez.doc

import java.nio.file.{Files, Path}

import jez.Project
import jez.syntax.Parser
import jez.typed.Library

/** The command `jez doc`. */
object Docs:

  /** The packages of the library. `library.jez` needs no import, so it has no package. */
  lazy val library: List[Api.Package] = Api.read(Library.packageFilesWithTexts.map((path, name, text) => Api.File(path, name, text)), isLibrary = true)

  /** Writes a page for each package of the project, and for each type with methods. Returns how many there are, or the errors. */
  def write(project: Project, folder: Path): Either[String, Int] =
    val read = Project.files(project.source).map((file, path) => Api.File(path, Project.shown(file), Files.readString(file)))
    val problems = read.flatMap(file => Parser.parse(file.text).left.toOption.map(_.render(file.name, file.text)))
    if problems.nonEmpty then Left(problems.mkString("\n\n"))
    else if read.isEmpty then Left(s"the project '${project.name}' has no files in '${Project.shown(project.source)}'")
    else
      // Others import the parts of a package by its name.
      val packages = Api.read(read, project.native.isDefined).map(one => if project.main.isDefined || one.path.isEmpty then one else one.copy(path = project.name :: one.path))
      val names = Pages.addresses(library, Pages.Options(Pages.absolute(Pages.site), Docs.core))
      val pages = Pages.of(packages, Pages.Options(Pages.relative, project.name, names))
      val list = pages.filter(_.file.endsWith("/index")).map(page => s"- [${page.title}](${page.file}.md)${if page.summary.isEmpty then "" else s": ${Pages.prose(page.summary)}"}")
      for (file, text) <- ("index", s"# ${project.name}\n\n${list.mkString("\n")}\n") :: pages.map(page => page.file -> s"# ${page.title}\n\n${page.text}") do
        val target = folder.resolve(s"$file.md")
        Files.createDirectories(target.getParent)
        Files.writeString(target, text)
      Right(pages.length + 1)

  /** The name for the part of the library that needs no import. */
  val core = "jez"
