package jez.doc

import jez.doc.Api.{Kinded, Member, Package}

/** Makes Markdown pages: one for each package, and one for each type that has methods. */
object Pages:

  /** `file` is the path below the folder of the pages, without its ending. */
  final case class Page(file: String, title: String, summary: String, text: String)

  /** Where the pages of the library are, which others can link to. */
  val site = "https://jez-lang.github.io/jez/api/"

  /** `link` turns the path of a page and a heading in it, which can be empty, into an address. It also gets the page that has the link.
    * `rootName` stands for the package without a name. `others` are the types of other pages, with their addresses.
    * `lacks` tells which methods a type doesn't get from its traits.
    */
  final case class Options(link: (String, String, String) => String, rootName: String, others: Map[String, String] = Map.empty, lacks: (Kinded, String) => Boolean = (_, _) => false)

  /** The pages of a file for GitHub and editors link to each other. */
  def relative(from: String, to: String, heading: String): String =
    val up = "../" * from.count(_ == '/')
    s"$up$to.md${if heading.isEmpty then "" else s"#$heading"}"

  def absolute(base: String)(@annotation.unused from: String, to: String, heading: String): String =
    s"$base${to.stripSuffix("index").toLowerCase}${if to.endsWith("index") then "" else "/"}${if heading.isEmpty then "" else s"#$heading"}"

  /** The types of some packages, with their addresses. */
  def addresses(packages: List[Package], options: Options): Map[String, String] =
    packages.reverse.flatMap(one => one.types.map(tpe => tpe.name -> placeOf(one, tpe, options.rootName))).toMap.view.mapValues((file, heading) => options.link("", file, heading)).toMap

  private def folderOf(one: Package, rootName: String): String = if one.path.isEmpty then rootName else one.name
  private def headingOf(name: String): String = name.toLowerCase.filter(c => c.isLetterOrDigit || c == '-' || c == '_')
  private def placeOf(one: Package, tpe: Kinded, rootName: String): (String, String) =
    val folder = folderOf(one, rootName)
    if tpe.isSmall then (s"$folder/index", headingOf(tpe.name)) else (s"$folder/${tpe.name}", "")

  def of(packages: List[Package], options: Options): List[Page] = packages.flatMap(one => Writer(one, packages, options).pages)

  private def escaped(code: String): String = code.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;")

  /** A comment is Markdown, in which `'name'` is code too. Nothing changes in blocks of code. */
  def prose(comment: String): String =
    var isCode = false
    comment.linesIterator.map { line =>
      if line.trim.startsWith("```") then
        isCode = !isCode
        line
      else if isCode then line
      else
        val quoted = "(?<![\\p{L}\\p{Nd}'`])'([^'`\\s](?:[^'`]*[^'`\\s])?)'(?=s\\b|[^\\p{L}\\p{Nd}']|$)".r.replaceAllIn(line, found => java.util.regex.Matcher.quoteReplacement(s"`${found.group(1)}`"))
        // Everything outside of code that looks like HTML is only text.
        quoted.split("(?=`)|(?<=`)", -1).foldLeft((List.empty[String], false)) { case ((parts, inCode), part) =>
          if part == "`" then (part :: parts, !inCode) else ((if inCode then part else part.replace("<", "&lt;")) :: parts, inCode)
        }._1.reverse.mkString
    }.mkString("\n")

  /** The first sentence, for lists. */
  def summary(comment: String): String =
    val first = comment.linesIterator.takeWhile(line => line.trim.nonEmpty && !line.trim.startsWith("```")).mkString(" ")
    "^.*?[.!?:](?=\\s+[\\p{Lu}`']|$)".r.findFirstIn(first).getOrElse(first).stripSuffix(":")

  private final class Writer(one: Package, packages: List[Package], options: Options):
    private val folder = folderOf(one, options.rootName)
    private val title = if one.path.isEmpty then options.rootName else one.name

    /** The name of a type means the one of this package first, then of one with a parent's name, and then of any other. */
    private val known: Map[String, (String, String)] =
      val others = packages.filter(_ != one)
      val all = others.flatMap(other => other.types.map(tpe => tpe.name -> placeOf(other, tpe, options.rootName))).groupMap(_._1)(_._2)
      // With several of the same name, a link could lead to the wrong one.
      val clear = all.collect { case (name, List(place)) => name -> place }
      clear ++ one.types.map(tpe => tpe.name -> placeOf(one, tpe, options.rootName))

    private def addressOf(name: String, from: String): Option[String] =
      known.get(name).map((file, heading) => options.link(from, file, heading)).orElse(options.others.get(name))

    /** The names of types in it are links. */
    private def code(signature: String, from: String, own: String): String =
      val text = "\"(?:[^\"\\\\]|\\\\.)*\"|(?<![\\w.@])[A-Z]\\w*(?:\\.[A-Z]\\w*)*".r.replaceAllIn(escaped(signature), found =>
        val name = found.matched
        java.util.regex.Matcher.quoteReplacement(if name == own || name.startsWith("\"") then name else addressOf(name, from).fold(name)(address => s"<a href=\"$address\">$name</a>"))
      )
      s"<pre class=\"api\"><code>$text</code></pre>"

    private def member(one: Member, from: String, level: String = "###"): String =
      s"$level `${one.name}`\n\n${code(one.signature, from, "")}\n" + (if one.comment.isEmpty then "" else s"\n${prose(one.comment)}\n")

    private def section(name: String, members: List[Member], from: String): String =
      if members.isEmpty then "" else s"\n## $name\n\n${members.map(member(_, from)).mkString("\n")}"

    private def body(tpe: Kinded, from: String): String =
      val signature = tpe.signature + (if tpe.cases.isEmpty then "" else tpe.cases.map(one => s"\n  case ${one.signature.replace("\n", "\n  ")}").mkString(" {", "", "\n}"))
      val cases = tpe.cases.filter(_.comment.nonEmpty).map(one => s"- `${one.name}`: ${prose(one.comment).linesIterator.mkString(" ")}")
      s"${code(signature, from, tpe.name)}\n" + (if tpe.comment.isEmpty then "" else s"\n${prose(tpe.comment)}\n") + (if cases.isEmpty then "" else cases.mkString("\n", "\n", "\n"))

    /** What a type gets from its traits. */
    private def inherited(tpe: Kinded, from: String): String =
      Api.ancestors(tpe, one.types ++ packages.flatMap(_.types)).flatMap { parent =>
        val names = parent.members.map(_.name).distinct.filterNot(name => tpe.members.exists(_.name == name) || options.lacks(tpe, name))
        Option.when(names.nonEmpty)(s"\nFrom [`${parent.name}`](${addressOf(parent.name, from).getOrElse("")}): ${names.map(name => s"`$name`").mkString(", ")}\n")
      }.mkString

    private def typePage(tpe: Kinded): Page =
      val file = s"$folder/${tpe.name}"
      val origin = if one.path.isEmpty then "" else s"In the package [`${one.name}`](${options.link(file, s"$folder/index", "")}).\n\n"
      val text = origin + body(tpe, file) + inherited(tpe, file) + section(if tpe.kind == Api.Kind.Trait then "Methods" else s"Methods of a value", tpe.members, file) +
        section(s"On `${tpe.name}` itself", tpe.statics, file)
      Page(file, tpe.name, summary(tpe.comment), text)

    def pages: List[Page] =
      val index = s"$folder/index"
      val (small, large) = one.types.partition(_.isSmall)
      val list = if large.isEmpty then "" else large.map { tpe =>
        val about = prose(summary(tpe.comment))
        s"| [`${tpe.name}`](${options.link(index, s"$folder/${tpe.name}", "")}) | ${about.replace("|", "\\|")} |"
      }.mkString("\n## Types\n\n| Type | |\n| --- | --- |\n", "\n", "\n")
      val others = if small.isEmpty then "" else small.map(tpe => s"### `${tpe.name}`\n\n${body(tpe, index)}").mkString(s"\n## ${if large.isEmpty then "Types" else "Small types"}\n\n", "\n", "")
      val added = one.extensions.map(extension => section(s"Added to `${extension.target}`", extension.members, index)).mkString
      val start = if one.comment.isEmpty then "" else s"${prose(one.comment)}\n"
      Page(index, title, summary(one.comment), start + list + section("Functions and values", one.functions, index) + added + others) :: large.map(typePage)
