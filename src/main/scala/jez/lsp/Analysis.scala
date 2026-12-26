package jez.lsp

import scala.collection.mutable

import jez.Loaded
import jez.syntax.{Definition, Expr, LambdaParam, NamePlace, Names, Pattern, Source, SourceError, Span}
import jez.typed.{Annotations, DataType, FileValue, Library, Members, Notes, ObjectField, ProgramFile, Signature, Type, TypeParam, Typer, Variable}

/** A definition by its place, so that it is the same in each check. */
final case class Key(isLibrary: Boolean, start: Int)

/** A name in a file, and what it stands for. `isSame` is false if it is another name for that, as after an 'as'. */
final case class Reference(place: Span, key: Option[Key], what: AnyRef, tpe: Option[Type], isDefinition: Boolean, isSame: Boolean)

/** Everything that a check found out about some files. Their names are paths. */
final class Analysis(loaded: Loaded, marker: Option[Notes.Marker] = None):

  val notes: Notes = Notes(marker)
  private val typeErrors = Typer.examine(loaded.all, notes)

  val sources: List[Source] = loaded.sources.all
  private val files = loaded.all.flatMap(file => file.source.map(_.name -> file)).toMap

  def source(name: String): Option[Source] = sources.find(_.name == name)
  def sourceAt(offset: Int): Source = sources.findLast(_.start <= offset).get
  def file(name: String): Option[ProgramFile] = files.get(name)

  /** After an error in the syntax, code can be missing, so errors around it could come only from that. */
  val errors: List[SourceError] =
    if loaded.isIncomplete then loaded.errors
    else loaded.errors ++ typeErrors.filterNot(error => loaded.broken.exists(one => one.start <= error.span.start && error.span.start <= one.end))

  // Names

  private val places = mutable.Map.empty[Source, Vector[NamePlace]]
  private def namesIn(source: Source): Vector[NamePlace] = places.getOrElseUpdate(source, Names.in(source.text, source.start))

  private lazy val librarySources = Library.readSources

  /** The names in a span. */
  private def within(source: Source, span: Span): Iterator[NamePlace] =
    val all = namesIn(source)
    var (low, high) = (0, all.length)
    while low < high do
      val middle = (low + high) / 2
      if all(middle).span.start < span.start then low = middle + 1 else high = middle
    all.iterator.drop(low).takeWhile(_.span.end <= span.end)

  /** Where the name of a definition is. */
  private def nameOf(source: Source, defined: Notes.Defined): Option[Span] =
    within(source, defined.span).find(one => one.name == defined.name && !one.isAnnotation).map(_.span)

  private val keys = java.util.IdentityHashMap[AnyRef, Option[(Key, Span)]]()

  /** The key of a definition, with the place of its name. */
  private def placeOf(what: AnyRef): Option[(Key, Span)] =
    val known = keys.get(what)
    if known != null then known
    else
      val own = Option(notes.definitions.get(what)).map { defined =>
        // An operator has no name, only a place.
        val span = nameOf(sourceAt(defined.span.start), defined).getOrElse(Span(defined.span.start, defined.span.start))
        Key(isLibrary = false, span.start) -> span
      }
      val found = own.orElse(Option(Library.notes.definitions.get(what)).map { defined =>
        val source = librarySources.findLast(_.start <= defined.span.start).get
        val span = nameOf(source, defined).getOrElse(Span(defined.span.start, defined.span.start))
        Key(isLibrary = true, span.start) -> span
      })
      keys.put(what, found)
      found

  def keyOf(what: AnyRef): Option[Key] = placeOf(what).map(_._1)

  /** The source of a definition, the place of its name, and that of the whole. */
  def definitionOf(what: AnyRef): Option[(Source, Span, Span, Boolean)] = placeOf(what).map { (key, name) =>
    if key.isLibrary then (librarySources.findLast(_.start <= name.start).get, name, Library.notes.definitions.get(what).span, true)
    else (sourceAt(name.start), name, notes.definitions.get(what).span, false)
  }

  /** All names that stand for something, in the order of the files. */
  lazy val references: Vector[Reference] =
    import Notes.Position
    val found = mutable.LinkedHashMap.empty[Span, Reference]
    def add(one: Reference): Unit = found.get(one.place) match
      case Some(other) if other.isDefinition || other.isSame && !one.isSame || other.isSame && other.key == one.key && other.tpe.isDefined => ()
      case _ => found(one.place) = one
    notes.definitions.keySet.forEach { what =>
      for (key, span) <- placeOf(what) if !key.isLibrary && span.end > span.start do add(Reference(span, Some(key), what, None, isDefinition = true, isSame = true))
    }
    for use <- notes.uses do
      val source = sourceAt(use.span.start)
      val names = within(source, use.span)
      val key = keyOf(use.what)
      val name = Option(notes.definitions.get(use.what)).orElse(Option(Library.notes.definitions.get(use.what))).map(_.name)
      val place = use.position match
        case Position.Last => names.foldLeft(Option.empty[NamePlace])((_, one) => Some(one))
        case Position.Path =>
          val first = names.nextOption()
          first.map(one => names.takeWhile(_.afterDot).foldLeft(one)((_, other) => other))
        // An argument without a name has no name to show.
        case Position.At(index) => names.drop(index).nextOption().filter(one => name.contains(one.name))
        case Position.Same => names.find(one => name.contains(one.name))
      for place <- place do add(Reference(place.span, key, use.what, use.tpe, isDefinition = false, isSame = name.contains(place.name)))
    found.values.toVector.sortBy(_.place.start)

  def at(offset: Int): Option[Reference] =
    // Between two names, the one that starts there counts.
    references.filter(one => one.place.start <= offset && offset <= one.place.end).lastOption

  // Methods that stand for each other

  /** The definitions that need the same name, because one replaces the other. */
  private lazy val families: Map[Key, Set[Key]] =
    val groups = mutable.Map.empty[Key, Set[Key]]
    def join(first: Key, second: Key): Unit =
      val all = groups.getOrElse(first, Set(first)) ++ groups.getOrElse(second, Set(second))
      for one <- all do groups(one) = all
    def joinAll(what: AnyRef, inherited: List[Members.Method]) =
      for key <- keyOf(what); one <- inherited; other <- keyOf(one.signature) do join(key, other)
    notes.definitions.forEach { (what, _) =>
      what match
        case data: DataType =>
          for method <- data.methods.values do joinAll(method, Members.inherited(data.self, method.name))
          for field <- data.fields do joinAll(field, Members.inherited(data.self, field.name))
          for one <- data.cases if data.isRecord; param <- one.parameters do joinAll(param.variable, Members.inherited(data.self, param.name))
          for (name, value) <- data.values if data.isObject do joinAll(value, Members.inherited(data.self, name))
          for added <- data.added; method <- added.methods.values do joinAll(method, Members.inherited(added.traits, method.name))
        case _ => ()
    }
    groups.toMap

  def family(key: Key): Set[Key] = families.getOrElse(key, Set(key))

  /** Whether the project has the file of a definition, and not only uses it. */
  def isEditable(key: Key): Boolean =
    val name = sourceAt(key.start).name
    !files.get(name).exists(_.path.headOption.exists(_.contains(jez.Dependencies.mark)))

  def referencesTo(key: Key): Vector[Reference] =
    val all = family(key)
    references.filter(_.key.exists(all))

  /** What a word of the language does that stands for no definition: an annotation or `inject`. */
  def wordAt(source: Source, offset: Int): Option[(Span, String)] =
    namesIn(source).filter(one => one.span.start <= offset && offset <= one.span.end).lastOption.flatMap { one =>
      val found =
        if one.isAnnotation then Annotations.meanings.get(one.name)
        else
          val calls = if one.name != "inject" then Nil else notes.injections.toList.filter(_.span.start == one.span.start)
          calls.headOption.map(call => s"```\n${call.lines.mkString("\n")}\n```")
      found.map(one.span -> _)
    }

  /** Where what a name stands for comes from: what `inject` gives a parameter, the types that extend a trait, or the
    * methods that replace one.
    */
  def implementationsOf(one: Reference): List[Span] =
    def nameOf(what: AnyRef) = placeOf(what).collect { case (key, span) if !key.isLibrary => span }
    val given_ = notes.injected.toList.filter(found => one.key.isDefined && keyOf(found.parameter) == one.key).map(_.source)
    val (passed, services) = given_.partitionMap {
      case span: Span                     => Left(span)
      case service: (DataType | Signature) => Right(service)
    }
    val extending = one.what match
      case data: DataType if data.isTrait =>
        notes.definitions.keySet.toArray.toList.collect {
          case other: DataType if (other ne data) && Members.ancestors(other.self).exists(_.definition eq data) => other
        }
      case method: Signature if method.self.isDefined =>
        val others = one.key.fold(Set.empty)(key => family(key) - key)
        notes.definitions.keySet.toArray.toList.filter(what => what.isInstanceOf[Signature | ObjectField | Variable | FileValue] && keyOf(what).exists(others) && isBelow(what, method))
      case _ => Nil
    val definitions = (services ++ extending).flatMap(nameOf).sortBy(_.start)
    (definitions ++ passed).distinct

  /** Whether something replaces `method`, and not the other way round. */
  private def isBelow(what: AnyRef, method: Signature): Boolean = !(what match
    case other: Signature => method.owner.exists(owner => other.owner.exists(above => Members.ancestors(owner.self).exists(_.definition eq above)))
    case _                => false
  )

  // What a name is

  private lazy val parameters: java.util.Set[AnyRef] = identities {
    case function: Signature => function.parameters.map(_.variable)
    case _                   => Nil
  }
  private lazy val recordFields: java.util.Set[AnyRef] = identities {
    case data: DataType => data.cases.flatMap(_.parameters.map(_.variable))
    case _              => Nil
  }
  private def identities(inside: AnyRef => List[AnyRef]): java.util.Set[AnyRef] =
    val result = java.util.Collections.newSetFromMap(java.util.IdentityHashMap[AnyRef, java.lang.Boolean]())
    def add(what: AnyRef): Unit = inside(what).foreach(result.add)
    notes.definitions.keySet.forEach(add(_))
    for use <- notes.uses do add(use.what)
    result

  enum Sort:
    case Class, Enum, Trait, Case, TypeName, TypeParameter, Parameter, Variable, Field, Function, Method

  /** The sort of a definition, and whether it can change. */
  def sortOf(what: AnyRef): (Sort, Boolean) = what match
    case variable: Variable =>
      if recordFields.contains(variable) then (Sort.Field, false)
      else if parameters.contains(variable) then (Sort.Parameter, false)
      else (Sort.Variable, variable.mutable)
    case field: ObjectField  => (Sort.Field, field.mutable)
    case _: FileValue        => (Sort.Variable, false)
    case function: Signature => (if function.self.isDefined then Sort.Method else Sort.Function, false)
    case _: TypeParam        => (Sort.TypeParameter, false)
    case data: DataType      => (if data.isEnum then Sort.Enum else if data.isTrait then Sort.Trait else Sort.Class, false)
    case _: jez.typed.DataCase => (Sort.Case, false)
    case _                   => (Sort.TypeName, false)

  // Types that nothing in the source says

  /** The names in a file that get their type from what stands behind them. */
  def withoutType(name: String): List[Span] =
    val found = List.newBuilder[Span]
    def visit(part: Any): Unit =
      part match
        case Definition.Value(_, _, target: Pattern.Bind, None, value) if !isObvious(value) => found += target.span
        case param @ LambdaParam(Some(_), None)                                          => found += param.span
        case _                                                                           => ()
      part match
        case parts: Iterable[?] => parts.foreach(visit)
        case part: Product      => part.productIterator.foreach(visit)
        case _                  => ()
    files.get(name).foreach(file => visit(file.tree))
    found.result()

  /** Whether the code itself names the type. */
  private def isObvious(value: Expr): Boolean = value match
    case _: (Expr.WholeNumber | Expr.DecimalNumber | Expr.Text | Expr.Bool | Expr.Character | Expr.UnitValue) => true
    case Expr.Call(Expr.Name(name), _)                                    => name.headOption.exists(_.isUpper)
    case Expr.Call(Expr.Brackets(Expr.Name(name), _, Some(_)), _)         => name.headOption.exists(_.isUpper)
    case Expr.Prefix("-", inner)                                          => isObvious(inner)
    case _                                                                => false

object Analysis:

  /** What stands in front of a definition to explain it. */
  def commentAbove(source: Source, definition: Span): String =
    val lineStart = source.text.lastIndexOf('\n', definition.start - source.start - 1) + 1
    val above = source.text.take(lineStart).linesIterator.toVector.reverseIterator.map(_.trim)
    val lines = above.takeWhile(_.startsWith("//")).toList.reverse.map(_.stripPrefix("//").stripPrefix(" "))
    if lines.nonEmpty then lines.mkString("\n")
    else
      val block = source.text.take(lineStart).stripTrailing
      if !block.endsWith("*/") || source.text.take(lineStart).stripSuffix("\n").endsWith("\n") then ""
      else
        val start = block.lastIndexOf("/*")
        block.substring(start.max(0)).stripPrefix("/**").stripPrefix("/*").stripSuffix("*/").linesIterator.map(_.trim.stripPrefix("*").trim).mkString("\n").trim
