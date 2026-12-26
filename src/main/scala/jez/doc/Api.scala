package jez.doc

import jez.lsp.Analysis
import jez.syntax.{Definition, Modifier, Node, Param, Parser, Source, SourceFile, Statement, Type}

/** What others can use of some files, with the comments above it. It only comes from the syntax: jez wants the types of
  * parameters and results in the code anyway.
  */
object Api:

  /** A file of the package `path`. */
  final case class File(path: List[String], name: String, text: String)

  /** A function, a value or a case. `signature` is how the code declares it, without what it does. */
  final case class Member(name: String, signature: String, comment: String, place: String)

  enum Kind(val word: String):
    case Record extends Kind("record")
    case Enum extends Kind("enum")
    case Class extends Kind("class")
    case Trait extends Kind("trait")
    case Object extends Kind("object")
    case Alias extends Kind("type")

  /** `isUnordered` stands for a collection of the library without the methods that need positions. `members` belong to its values and `statics` to the name of the type. `parents` are the names of its traits. */
  final case class Kinded(name: String, kind: Kind, signature: String, comment: String, place: String, parents: List[String], cases: List[Member], members: List[Member], statics: List[Member], isUnordered: Boolean = false):
    def isSmall: Boolean = members.isEmpty && statics.isEmpty

  /** The methods that an extension adds to `target`. */
  final case class Extension(target: String, members: List[Member])

  final case class Package(path: List[String], comment: String, types: List[Kinded], functions: List[Member], extensions: List[Extension]):
    def name: String = path.mkString(".")
    def isEmpty: Boolean = types.isEmpty && functions.isEmpty && extensions.isEmpty

  /** With `isLibrary`, names that start with `_` are private. Some of them have another name for programs. */
  def read(files: List[File], isLibrary: Boolean): List[Package] =
    val all = files.groupBy(_.path).toList.sortBy(_._1.mkString(".")).map { (path, files) =>
      val readers = files.sortBy(_.name).flatMap(file => Parser.parse(file.text).toOption.map(Reader(file, _, isLibrary)))
      val merged = readers.flatMap(_.types).groupBy(_.name).values.map(_.reduce(join)).toList.sortBy(_.name)
      val extensions = readers.flatMap(_.extensions).groupBy(_.target).toList.sortBy(_._1).map((target, all) => Extension(target, all.flatMap(_.members).sortBy(_.name)))
      Package(path, readers.map(_.comment).find(_.nonEmpty).getOrElse(""), merged, readers.flatMap(_.functions).sortBy(_.name), extensions)
    }.filter(!_.isEmpty)
    all.map(one => one.copy(types = one.types.map(inherit(_, one.types ++ all.flatMap(_.types)))))

  /** The traits of a type, and those of them. `all` has the types that they could be, with the nearest ones first. */
  def ancestors(tpe: Kinded, all: List[Kinded]): List[Kinded] =
    def above(names: List[String], seen: Set[String]): List[Kinded] =
      names.filterNot(seen).flatMap(name => all.find(_.name == name)).flatMap(found => found :: above(found.parents, seen + found.name))
    above(tpe.parents, Set(tpe.name)).distinctBy(_.name)

  /** A method without a comment does what the one of the trait says, if that has the same parameters. A function of the
    * type itself can have the comment of the method with its name.
    */
  private def inherit(tpe: Kinded, all: List[Kinded]): Kinded =
    lazy val known = ancestors(tpe, all).flatMap(_.members).filter(_.comment.nonEmpty)
    def filled(one: Member, from: => List[Member]): Member =
      if one.comment.nonEmpty then one
      else from.find(other => other.name == one.name && other.comment.nonEmpty && paramNames(other) == paramNames(one)).fold(one)(found => one.copy(comment = found.comment))
    val members = tpe.members.map(filled(_, known))
    tpe.copy(members = members, statics = tpe.statics.map(filled(_, members)))

  private def paramNames(one: Member): List[String] = "\\w+(?=:)".r.findAllIn(one.signature).toList

  /** Several types of the library can describe one type of programs. */
  private def join(first: Kinded, second: Kinded): Kinded =
    // The one with the methods says more.
    val (main, other) = if second.members.length > first.members.length then (second, first) else (first, second)
    main.copy(
      comment = if main.comment.nonEmpty then main.comment else other.comment,
      isUnordered = first.isUnordered || second.isUnordered,
      parents = (first.parents ++ second.parents).distinct,
      cases = first.cases ++ second.cases,
      members = (first.members ++ second.members).sortBy(_.name),
      statics = (first.statics ++ second.statics).sortBy(_.name)
    )

  /** How programs see these types of the library. */
  val shownNames: Map[String, String] = Map(
    "_Collection" -> "Collection", "_Items" -> "Collection", "_Same" -> "Same", "_SameText" -> "Same", "_Text" -> "String", "_Character" -> "Char", "_Whole" -> "Int", "_Bytes" -> "Bytes",
    "_Grouped" -> "Groups", "_ChunkedGroups" -> "ChunkedGroups", "_Number" -> "Number", "_Integer" -> "WholeNumber", "_Decimal" -> "DecimalNumber", "_Readable" -> "Readable",
    "_Written" -> "Writable", "_AvroReadable" -> "Readable", "_AvroWritten" -> "Writable", "_SqlRow" -> "Row", "_SqlTable" -> "TableRow", "_Runnable" -> "Runnable",
    "_Length" -> "Length", "_FromInstant" -> "FromInstant", "_FromTime" -> "FromTime", "_FromDateTime" -> "FromDateTime", "_FromZoned" -> "FromZoned", "_ToMap[T]" -> "Map[K, V]",
    "_ToSortedMap[T]" -> "SortedMap[K, V]"
  )

  private final class Reader(file: File, tree: SourceFile, isLibrary: Boolean):
    private val text = file.text
    private val source = Source(file.name, text, 0)

    private def isHidden(name: String): Boolean = isLibrary && name.startsWith("_") && !shownNames.contains(name)
    private def shown(name: String): String = if isLibrary then shownNames.getOrElse(name, name) else name
    private def isOpen(modifiers: Set[Modifier], name: String): Boolean = !modifiers(Modifier.Private) && !isHidden(name)

    private def commentOf(node: Node): String = Analysis.commentAbove(source, node.span)
    private def placeOf(node: Node): String = s"${file.name}:${text.take(node.span.start).count(_ == '\n') + 1}"

    /** One line stays one line, and several keep their indentation below the first one. */
    private def cut(start: Int, end: Int): String =
      val margin = start - text.lastIndexOf('\n', start - 1) - 1
      val lines = text.substring(start, end).stripTrailing.linesIterator.toList
      val joined = (lines.head :: lines.tail.map(line => line.drop(line.take(margin).takeWhile(_ == ' ').length))).mkString("\n")
      if !isLibrary then joined
      else
        // How the library makes some default values is nothing that programs can write.
        val plain = joined.replace("._create(", "(").replaceAll("Vector\\(_room\\[(.*?)\\]\\(0\\)\\)", "Vector[$1]()").replace(", _room[_Value](0)", "").replaceAll("= _\\w+(?=[,)\\n])", "= …")
        "(?<![\\w$])_(?:To(?:Sorted)?Map\\[T\\]|[A-Za-z]\\w*)".r.replaceAllIn(plain, found => java.util.regex.Matcher.quoteReplacement(shown(found.matched)))

    /** Annotations have a line of their own, and `override` says nothing to those who call it. */
    private def withoutOverride(signature: String): String = signature.replaceFirst("(^|\n| )override ", "$1")

    val comment: String =
      val first = text.linesIterator.takeWhile(_.startsWith("//")).map(_.stripPrefix("//").stripPrefix(" ")).toList
      // A comment that belongs to the first definition isn't one about the file.
      if first.isEmpty || text.linesIterator.drop(first.length).nextOption().exists(_.trim.nonEmpty) then "" else first.mkString("\n")

    private def function(one: Definition.Function): Member =
      val end = one.body.fold(one.span.end) { body =>
        val between = text.substring(one.result.span.end.min(body.span.start), body.span.start)
        body.span.start - between.length + between.takeWhile(_ != '=').length
      }
      Member(one.name, withoutOverride(cut(one.span.start, end)), commentOf(one), placeOf(one))

    /** The type of a value, or the value itself if it is short and the code doesn't name its type. */
    private def value(one: Definition.Value): List[Member] = one.target.names.filter(!isHidden(_)).map { name =>
      val word = if one.mutable then "mt" else "vl"
      val shown = one.tpe match
        case Some(tpe) => s"$word $name: ${cut(tpe.span.start, tpe.span.end)}"
        case None =>
          val code = cut(one.value.span.start, one.value.span.end)
          if code.contains('\n') || code.length > 60 || isLibrary && code.contains("_") then s"$word $name" else s"$word $name = $code"
      Member(name, shown, commentOf(one), placeOf(one))
    }

    private def membersOf(statements: List[Statement]): List[Member] = statements.flatMap {
      case one: Definition.Function if isOpen(one.modifiers, one.name)     => List(function(one))
      case one: Definition.Value if !one.modifiers(Modifier.Private)       => value(one)
      case _                                                               => Nil
    }.sortBy(_.name)

    /** What stands before the `{` with the members. */
    private def header(node: Node, params: List[Param], parents: List[Type], isOpaque: Boolean): String =
      val from = (params.map(_.span.end) ++ parents.map(_.span.end)).maxOption.getOrElse(node.span.start)
      val brace = text.indexOf('{', from)
      val end = if brace < 0 || brace >= node.span.end then node.span.end else brace
      val visible = parents.filter { case Type.Named(path, _) => !isLibrary || !path.last.startsWith("_"); case _ => true }
      if !isLibrary || !isOpaque && visible.length == parents.length then cut(node.span.start, end)
      else
        val paren = if params.isEmpty then -1 else text.lastIndexOf('(', params.head.span.start)
        // Annotations can have parentheses too, but the one of the parameters is the last before the first of them.
        val before =
          if params.isEmpty then
            val extend = parents.headOption.fold(end)(first => text.lastIndexOf("extends", first.span.start))
            cut(node.span.start, extend).stripTrailing.stripSuffix("()")
          else if isOpaque then cut(node.span.start, paren)
          else cut(node.span.start, text.indexOf(')', params.last.span.end) + 1)
        before + (if visible.isEmpty then "" else visible.map(one => cut(one.span.start, one.span.end)).mkString(" extends ", ", ", ""))

    private def caseOf(one: Definition.EnumCase): Member =
      // A short comment can stand behind the case.
      val comment = commentOf(one) match
        case ""    => text.substring(one.span.end).linesIterator.nextOption().map(_.trim).filter(_.startsWith("//")).fold("")(_.stripPrefix("//").trim)
        case above => above
      Member(one.name, cut(one.span.start, one.span.end).stripPrefix("case ").replaceFirst("^(@.*\\s)?case ", "$1"), comment, placeOf(one))

    private def typesIn(statements: List[Statement], outer: String): List[Kinded] = statements.flatMap { one =>
      def made(kind: Kind, name: String, params: List[Param], parents: List[Type], members: List[Statement]): List[Kinded] =
        val inside = members.collect { case Definition.Companion(inner) => inner }.flatten
        val full = outer + shown(name)
        val own = if kind == Kind.Object then Nil else membersOf(members)
        val statics = if kind == Kind.Object then membersOf(members) else membersOf(inside)
        val isOpaque = isLibrary && params.exists(_.name.startsWith("_"))
        val traits = parents.collect { case Type.Named(path, _) => shown(path.last) }.filter(!isHidden(_))
        val type_ = Kinded(full, kind, header(one, params, parents, isOpaque), commentOf(one), placeOf(one), traits, members.collect { case one: Definition.EnumCase if !isHidden(one.name) => caseOf(one) }, own, statics, isUnordered = isLibrary && parents.exists { case Type.Named(path, _) => path.last == "_Unordered"; case _ => false })
        type_ :: typesIn(members ++ inside, s"$full.")
      one match
        case it: Definition.Record if isOpen(it.modifiers, it.name) => made(Kind.Record, it.name, it.params, it.parents, it.members)
        case it: Definition.Class if isOpen(it.modifiers, it.name)  => made(Kind.Class, it.name, it.params, it.parents, it.members)
        case it: Definition.Trait if isOpen(it.modifiers, it.name)  => made(Kind.Trait, it.name, Nil, it.parents, it.members)
        case it: Definition.Enum if isOpen(it.modifiers, it.name)   => made(Kind.Enum, it.name, Nil, it.parents, it.members)
        case it: Definition.Object if isOpen(it.modifiers, it.name) => made(Kind.Object, it.name, Nil, it.parents, it.members)
        case it: Definition.Alias if isOpen(it.modifiers, it.name)  => List(Kinded(outer + it.name, Kind.Alias, cut(it.span.start, it.span.end), commentOf(it), placeOf(it), Nil, Nil, Nil, Nil))
        case _                                                      => Nil
    }

    val types: List[Kinded] = typesIn(tree.statements, "")
    val functions: List[Member] = membersOf(tree.statements).filter(_.name != "main")
    val extensions: List[Extension] = tree.statements.collect { case one: Definition.Extension =>
      // A parameter alone says nothing without what it has to be.
      val needed = one.typeParams.collect { case param if param.requirement.isDefined => cut(param.span.start, param.span.end) }
      val target = cut(one.target.tpe.span.start, one.target.tpe.span.end)
      Extension(needed.find(_.startsWith(s"$target:")).getOrElse(target), membersOf(one.members))
    }.filter(_.members.nonEmpty)
