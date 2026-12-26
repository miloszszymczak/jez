package jez

import java.nio.file.{Files, Path}

import scala.jdk.CollectionConverters.*
import scala.util.Using

import jez.doc.{Api, Docs, Pages}

/** The pages about the library and the native packages for the site. `sbt "Test/runMain jez.ApiSite"` writes them. */
object ApiSite:
  private val folder = Path.of("docs/src/content/docs/api")

  /** What the compiler makes itself, and what stands at the top of the packages. The file looks like the library, but
    * nobody compiles it.
    */
  private val added: List[Api.File] =
    val file = Path.of("docs/api/compiler.jez")
    "(?s)// === (\\S*) *\\n(.*?)(?=\\n// === |$)".r.findAllMatchIn(Files.readString(file)).toList.map(found => Api.File(found.group(1).split('.').toList.filter(_.nonEmpty), file.toString, found.group(2)))

  /** What programs can use of the library and of the packages in this repository. */
  val packages: List[Api.Package] =
    val library = jez.typed.Library.packageFilesWithTexts.filter(!_._1.contains("test")).map((path, name, text) => Api.File(path, name, text))
    val native = NativePackages.names.flatMap(name => Project.files(NativePackages.folder(name)).filter(!_._1.endsWith("tools.jez")).map((file, _) => Api.File(List(name), file.toString, Files.readString(file))))
    for file <- added; error <- jez.syntax.Parser.parse(file.text).left do throw IllegalStateException(error.render(file.name, file.text))
    // The files of the library tell at their start how they work, which is for those who change them.
    val texts = added.map(file => file.path -> file.text.linesIterator.takeWhile(_.startsWith("//")).map(_.stripPrefix("//").stripPrefix(" ")).mkString("\n")).toMap
    Api.read(library ++ added ++ native, isLibrary = true).map(one => one.copy(comment = texts.getOrElse(one.path, "")))

  def pages: List[Pages.Page] = Pages.of(packages, Pages.Options(Pages.absolute("/jez/api/"), Docs.core, lacks = (tpe, name) => jez.typed.Library.lacks(tpe.name, tpe.isUnordered, name)))

  def main(args: Array[String]): Unit =
    if Files.exists(folder) then Using.resource(Files.walk(folder))(_.iterator.asScala.toList).reverse.foreach(Files.delete)
    for page <- pages do
      val target = folder.resolve(s"${page.file}.md")
      Files.createDirectories(target.getParent)
      def quoted(text: String) = "\"" + text.replace("\\", "\\\\").replace("\"", "\\\"") + "\""
      // The list of a package comes before its types.
      val order = if page.file.endsWith("/index") then "sidebar:\n  order: 0\n  label: Overview\n" else ""
      val about = if page.summary.isEmpty then s"What programs can use of ${page.title}." else page.summary.replace("'", "")
      // Starlight would leave out the dots of the packages.
      val address = s"api/${page.file.toLowerCase.stripSuffix("/index")}"
      Files.writeString(target, s"---\ntitle: ${quoted(page.title)}\nslug: $address\ndescription: ${quoted(about)}\neditUrl: false\n$order---\n\n${page.text}")
    println(s"wrote ${pages.length} pages to $folder")
