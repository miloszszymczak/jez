package jez.typed

import scala.collection.mutable
import scala.collection.mutable.ListBuffer

import jez.syntax
import jez.syntax.{Definition, Import, ImportSelector, Lifting, LocalType, Modifier, ParamKind, Source, SourceError, SourceFile, Sources, Span, Variance}

/** A source file of a program. `path` is its package. `unread` are files that it
  * could use, but that have a syntax error. `localTypes` came out of functions
  * and other types. `packages` are those that it imports as a whole, by the
  * names that it gives them. `uses` are the starts of the files that it needs.
  * `extra` is set for a file that is only here because it has services. Its
  * errors, and those in `extra`, only matter if `inject` takes one of them.
  */
final case class ProgramFile(
    tree: SourceFile,
    name: String = "",
    path: List[String] = Nil,
    unread: List[UnreadFile] = Nil,
    localTypes: List[LocalType] = Nil,
    packages: Map[String, List[String]] = Map.empty,
    fromTypes: List[TypeImport] = Nil,
    source: Option[Source] = None,
    uses: List[Int] = Nil,
    isTest: Boolean = false,
    extra: Option[List[SourceError]] = None
):
  /** The imports of definitions in packages. */
  def imports: List[Import] =
    val others = fromTypes.map(_.source).toSet
    tree.statements.collect { case one: Import if !others(one) => one }

/** An import from a type of the package `path`, such as `import shop.Color.Red`. `names` leads from the package to the type. */
final case class TypeImport(path: List[String], names: List[String], source: Import):
  /** The name of the type in the file that has the import. */
  def typeName: String = (path ++ names).mkString(".")

final case class UnreadFile(text: String, error: SourceError):
  private lazy val words = "[\\p{L}_][\\p{L}\\p{Nd}_]*".r.findAllIn(text).toSet

  def mentions(name: String): Boolean = words(name)

/** Looks up names and checks types, and reports what the parser accepts but the
  * compiler can't handle as "can't be compiled yet".
  */
object Typer:

  /** Returns the program, or every error in the order of the source. */
  def check(file: SourceFile): Either[List[SourceError], Program] = checkAll(List(ProgramFile(file)))

  /** The same for a program with several files. The first one has `main`. */
  def checkAll(files: List[ProgramFile]): Either[List[SourceError], Program] =
    checked(files, _.main()).flatMap((main, imported, errors) => main.map(Program(_, imported)).toRight(errors))

  /** Makes a program out of all functions with `@test`. Its first argument is the index of the one to run. */
  def checkTests(files: List[ProgramFile]): Either[List[SourceError], (Program, List[Test])] =
    var all = List.empty[Typer]
    checked(files, _ => (), typers => all = typers).map { (_, imported, _) =>
      // Packages of others test themselves.
      val own = all.filter(!_.file.path.headOption.exists(_.contains(jez.Dependencies.mark)))
      val tests = own.flatMap(typer => typer.tests.map(test => Test(test.name, test.testText.getOrElse(""), typer.file.path, typer.file.name) -> test))
      (Program(all.head.startingTests(tests.map(_._2)), imported), tests.map(_._1))
    }

  /** Checks files too, and returns their queries for a database. */
  def queriesIn(files: List[ProgramFile]): Either[List[SourceError], List[DatabaseQuery]] =
    var all = List.empty[Typer]
    checked(files, _ => (), typers => all = typers).map(_ => all.headOption.fold(Nil)(_.shared.queries.toList.sortBy(_.span.start)))

  /** Checks files too, and returns what their calls of `inject` create. */
  def injectionsIn(files: List[ProgramFile]): Either[List[SourceError], List[Injection]] =
    var all = List.empty[Typer]
    checked(files, _ => (), typers => all = typers).map(_ => all.headOption.fold(Nil)(_.shared.injections.toList.sortBy(_.span.start)))

  /** Checks files that don't have to be a program. The result is one that does nothing, but has all their functions
    * and methods. Those with type parameters are there for `Int`, unless they need a certain trait.
    */
  def checkFiles(files: List[ProgramFile]): Either[List[SourceError], Program] =
    var all = List.empty[Typer]
    checked(files, _ => (), typers => all = typers).map { (_, imported, _) =>
      val start = Signature("main (check)", Place.File, Nil, Some(Nil), Type.Unit, isPrivate = false, isInfix = false, isOverride = false, isFinished = true)
      start.body = Expr.UnitValue
      val own = all.filter(!_.file.path.headOption.exists(_.contains(jez.Dependencies.mark)))
      val ofTypes = own.flatMap(_.ownTypes.values).collect { case data: DataType if !data.isTrait => data }.flatMap(_.methods.values)
      val found = (own.flatMap(_.ownFunctions.values) ++ ofTypes).filter(one => one.isFinished && one.typeParams.forall(_.requirement.isEmpty))
      Program(start, imported, found.map(one => one -> one.typeParams.map(_ => Type.Int)))
    }

  /** Checks files, and writes down what an editor wants to know. */
  private[jez] def examine(files: List[ProgramFile], notes: Notes): List[SourceError] =
    if files.isEmpty then Nil else checked(files, _ => (), notes = Some(notes)).left.getOrElse(Nil)

  /** `finish` gets the first file, once everything is known. */
  private def checked[A](
      files: List[ProgramFile],
      finish: Typer => A,
      before: List[Typer] => Unit = _ => (),
      notes: Option[Notes] = None
  ): Either[List[SourceError], (A, List[List[String]], List[SourceError])] =
    val shared = Shared(notes)
    val lifted = files.map { file =>
      val (tree, types) = Lifting.lift(file.tree)
      file.copy(tree = tree, localTypes = types)
    }
    val typers = lifted.zipWithIndex.map((file, index) => Typer(file, isMain = index == 0, shared, Some(Library.standard)))
    define(typers, shared)
    val found = finish(typers.head)
    val (kept, others) = needed(typers, shared)
    before(kept)
    val problems = kept.flatMap(_.file.extra).flatten
    val errors = if problems.nonEmpty then problems.sortBy(_.span.start) else shared.errors.all.filterNot(error => others.exists(_.file.source.exists(_.holds(error.span))))
    val imported = kept.map(_.file).flatMap(file => file.imports.map(_.path) ++ file.packages.values ++ file.fromTypes.map(_.path)).filter(_.headOption.contains("jez")).distinct
    if errors.isEmpty then Right((found, imported, errors)) else Left(errors)

  /** The files that the program needs, and those that are only here because they have services which `inject` didn't take. */
  private def needed(typers: List[Typer], shared: Shared): (List[Typer], List[Typer]) =
    val (extra, others) = typers.partition(_.file.extra.isDefined)
    if extra.isEmpty then (typers, Nil)
    else
      def startOf(typer: Typer) = typer.file.source.fold(0)(_.start)
      val taken = shared.taken.toList.groupMap(_._1)(_._2.source)
      val uses = typers.map(typer => startOf(typer) -> (typer.file.uses ++ taken.getOrElse(startOf(typer), Nil))).toMap
      val found = scala.collection.mutable.Set.empty[Int]
      def visit(start: Int): Unit = if found.add(start) then uses.getOrElse(start, Nil).foreach(visit)
      others.foreach(typer => visit(startOf(typer)))
      typers.partition(typer => found(startOf(typer)))

  /** Checks files of the library, which can use what is in `others`. The file
    * without a package fills in the definitions of `DataType`. The code of most
    * functions is only checked when something reads it, so `fail` can also be called later.
    */
  private[typed] def library(files: List[ProgramFile], others: List[LibraryFile], fail: List[SourceError] => Nothing): List[LibraryFile] =
    val shared = Shared(Some(Library.notes))
    shared.fail = fail
    val typers = files.map(file => Typer(file, isMain = file.path.isEmpty, shared, None))
    define(typers, shared, others.map(_.typer))
    if shared.errors.count > 0 then fail(shared.errors.all)
    typers.map(LibraryFile(_))

  /** A checked file of the library. */
  private[typed] final class LibraryFile(private[Typer] val typer: Typer):
    def path: List[String] = typer.file.path
    def types: Map[String, DataType] = typer.ownTypes
    def functions: Map[String, Signature] = typer.ownFunctions
    def extensionMethods: Map[String, Boolean] = typer.file.tree.extensionMethods

    /** The names that other files can use, and whether they are private. */
    def definitions: Map[String, Boolean] = typer.definitions

    /** All functions and methods. */
    def signatures: List[Signature] =
      functions.values.toList ++ typer.ownExtensions.values.flatten ++ types.values.flatMap(data => data.methods.values ++ data.companion.values)

  /** Files can refer to each other in a circle, so each step goes through all of them. */
  private def define(typers: List[Typer], shared: Shared, others: List[Typer] = Nil): Unit =
    typers.foreach(_.declareTypes())
    typers.foreach(_.declareValues())
    typers.foreach(_.findNames(others ++ typers))
    typers.foreach(_.fillInParents())
    typers.foreach(_.findExtended())
    typers.foreach(_.rejectCircles())
    typers.foreach(_.fillInTypes())
    typers.foreach(_.fillInExtensions())
    typers.foreach(_.declareFunctions())
    typers.foreach(_.findFunctions(others ++ typers))
    typers.foreach(_.checkTypes())
    for check <- shared.later.toList do check()
    for complete <- shared.constructors.values.toList do complete()
    for complete <- shared.values.values.toList do complete()
    shared.finish()

  /** What the files of a program have in common. */
  private[typed] final class Shared(val notes: Option[Notes]):
    val errors = Errors()

    /** What can only be checked once all definitions are known. */
    val later = ListBuffer.empty[() => Unit]

    /** What can only be checked once every open type is known. */
    val atEnd = ListBuffer.empty[() => Unit]

    /** The queries of the program, which `jez sql check` looks at. */
    val queries = ListBuffer.empty[DatabaseQuery]

    /** The types with `@service`. */
    val services = ListBuffer.empty[Service]

    /** The services that `inject` takes, with the start of the file that calls it. */
    val taken = ListBuffer.empty[(Int, Service)]

    /** What the calls of `inject` create, which `jez check --services` shows. */
    val injections = ListBuffer.empty[Injection]

    /** Runs the checks in `atEnd`, which can lead to others. */
    def finish(): Unit = while atEnd.nonEmpty do atEnd.remove(0)()

    /** Reports errors in the library, which stop the compiler. */
    var fail: List[SourceError] => Nothing = errors => throw IllegalStateException(errors.mkString("\n"))

    /** The extensions that add traits to a type. */
    val extensions = mutable.Map.empty[DataType, List[ExtensionSource]]

    /** Checks the body of a class. Something else can need the type of a field earlier. */
    val constructors = mutable.LinkedHashMap.empty[DataType, () => Unit]

    /** Checks a value outside of functions. Code that uses it can need its type earlier. */
    val values = mutable.LinkedHashMap.empty[FileValue, () => Unit]

  /** An `extension` in the source. `added` are the traits that it adds to its
    * type, whose methods see the type parameters in `names`. `partly` is set if it
    * adds them only to some types of a definition, or to a type of the library.
    */
  private[typed] final case class ExtensionSource(
      source: Definition.Extension,
      extension: Extension,
      added: List[Type.Data],
      names: TypeNames,
      partly: Option[Added] = None,
      isBroken: Boolean = false
  ):
    val functions: List[Definition.Function] = source.members.collect { case function: Definition.Function => function }

    /** The names of what the traits have. */
    def inTraits: Set[String] =
      (added.flatMap(one => one :: Members.ancestors(one)) ++ partly.fold(Nil)(_.traits)).flatMap(_.definition.methods.values.filter(!_.isPrivate).map(_.name)).toSet

  /** A definition that a file can use, with its name in the file that has it. */
  private final case class Origin(typer: Typer, name: String):
    /** Whether the compiler knows what the definition stands for. */
    def isKnown: Boolean = typer.ownTypes.contains(name) || typer.ownAliases.contains(name) || typer.ownFunctions.contains(name) || typer.ownValues.contains(name)

  private def opposite(place: Variance): Variance = place match
    case Variance.In    => Variance.Out
    case Variance.Out   => Variance.In
    case Variance.Exact => Variance.Exact

  /** `type Name[T] = ...` in the file of `typer`. */
  private final class Alias(val typer: Typer, val source: Definition.Alias):
    var isStarted = false

    /** Its type parameters, and the type that it stands for. */
    var meaning: Option[(List[TypeParam], Type)] = None

  private val basicTypes =
    (Type.wholes ++ List(Type.Half, Type.Float, Type.Double, Type.Bool, Type.Unit, Type.Char, Type.String)).map(t => t.name -> t).toMap + ("Bytes" -> Type.bytes)

  /** The type parameters that can be named at some place. */
  private[typed] type TypeNames = Map[String, TypeParam]

  private final case class CaseSource(name: String, params: Option[List[syntax.Param]], span: Span, annotations: List[syntax.Annotation] = Nil)

  /** A type definition, with what the source says about it. `name` is the one after `Lifting`. */
  private final case class DataSource(
      name: String,
      data: DataType,
      typeParams: List[syntax.TypeParam],
      cases: List[CaseSource],
      parents: List[syntax.Type],
      members: List[syntax.Statement],
      span: Span,
      annotations: List[syntax.Annotation]
  )

/** Finds the definitions of a file, and leaves the code in them to `Bodies`. */
private final class Typer(private val file: ProgramFile, isMain: Boolean, private[typed] val shared: Typer.Shared, standard: Option[Library]):
  import Typer.*
  import shared.{atEnd, constructors, errors, later}
  private[typed] val notes: Option[Notes] = shared.notes

  /** Whether this checks the library itself. */
  val isLibrary: Boolean = standard.isEmpty

  private val statements = file.tree.statements
  private val origin = if isMain then "" else file.name
  private val fileFunctions = statements.collect { case function: Definition.Function => function }
  private val sources = statements.flatMap(dataSource)
  private var ownTypes = Map.empty[String, DataType]
  private var ownAliases = Map.empty[String, Alias]
  private var ownFunctions = Map.empty[String, Signature]
  private var ownValues = Map.empty[String, FileValue]
  private var extensions = List.empty[ExtensionSource]
  private var ownExtensions = Map.empty[String, List[Signature]]

  /** What the file can use from other files. A name with several origins is ambiguous. */
  private var outside = Map.empty[String, List[Origin]]

  /** The types that the file can name. It can define others with the names of those in the library. */
  private var types = Map.empty[String, DataType]
  private var aliases = Map.empty[String, Alias]
  private var functions = Map.empty[String, Signature]
  private var values = Map.empty[String, FileValue]

  /** The methods of extensions that the file can use. Those in the first list come first. */
  private var visibleExtensions = List.empty[Map[String, List[Signature]]]
  private lazy val bodies = Bodies(this, errors, types, functions, values, name => visibleExtensions.flatMap(_.get(name)))

  /** The names that other files can use, and whether they are private. */
  def definitions: Map[String, Boolean] = file.tree.definitions

  private def declareTypes(): Unit =
    for source <- sources do
      val name = source.name
      if ownTypes.contains(name) then errors.report(s"'$name' is defined twice", source.span)
      else if isBuiltIn(name) then errors.report(s"'$name' is already a type of jez", source.span)
      else ownTypes += name -> source.data
      for notes <- notes do notes.define(source.data, name, source.span)
    for case source: Definition.Alias <- statements do
      if ownTypes.contains(source.name) || ownAliases.contains(source.name) then errors.report(s"'${source.name}' is defined twice", source.span)
      else if isBuiltIn(source.name) then errors.report(s"'${source.name}' is already a type of jez", source.span)
      else
        ownAliases += source.name -> Alias(this, source)
        for notes <- notes do notes.define(ownAliases(source.name), source.name, source.span)

  /** Finds the values outside of functions. `fillInValues` looks at what the source says about them. */
  private def declareValues(): Unit =
    for case definition: Definition.Value <- statements; name <- definition.target.names do
      if ownTypes.contains(name) || ownAliases.contains(name) || ownValues.contains(name) then errors.report(s"'$name' is defined twice", definition.span)
      else
        ownValues += name -> FileValue(name, origin, isLibrary, definition.span)
        for notes <- notes do notes.define(ownValues(name), name, definition.span)

  private def isBuiltIn(name: String): Boolean = basicTypes.contains(name) || name == DataType.Array.name && !isLibrary

  /** Finds what the names from other files stand for. The file's own definitions
    * come first, then what it imports by name, then what it imports with `*`,
    * then the rest of its package, and the library last.
    */
  private def findNames(typers: List[Typer]): Unit =
    val own = ownTypes.keySet ++ ownAliases.keySet ++ ownValues.keySet ++ fileFunctions.map(_.name)
    def originsIn(path: List[String]) =
      for typer <- typers.filter(_.file.path == path) ++ standard.toList.flatMap(_.filesIn(path).map(_.typer)); (name, isPrivate) <- typer.definitions if !isPrivate || path == file.path
      yield Origin(typer, name)
    def grouped(found: List[(String, Origin)]) = found.distinct.groupMap(_._1)(_._2)

    val imports = file.imports
    /** What an import brings in, together with the types inside of it. */
    def under(name: String, alias: String, path: List[String]) = originsIn(path).collect {
      case found if found.name == name               => (alias, found)
      case found if found.name.startsWith(s"$name.") => (alias + found.name.drop(name.length), found)
    }
    val chosen = (for one <- imports; selector <- one.selectors yield (one.path, "", selector))
      ++ (for one <- file.fromTypes; selector <- one.source.selectors yield (one.path, one.names.map(_ + ".").mkString, selector))
    val named = for
      (path, before, selector) <- chosen
      (name, alias) <- selector match
        case ImportSelector.Named(name)          => List((name, name))
        case ImportSelector.Renamed(name, alias) => List((name, alias))
        case _                                   => Nil
      (known, found) <- under(before + name, alias, path)
    yield (known, found, selector.span)
    for ((alias, found, span), index) <- named.zipWithIndex do
      if own(alias) && found != Origin(this, alias) then errors.report(s"'$alias' is already defined in this file", span)
      else if isBuiltIn(alias) then errors.report(s"'$alias' is already a type of jez", span)
      else if named.take(index).exists(other => other._1 == alias && other._2 != found) then
        errors.report(s"'$alias' is imported twice", span)
    val all = for
      one <- imports if one.selectors.exists(_.isInstanceOf[ImportSelector.All])
      // The other selectors say what happens to these names.
      listed = one.selectors.collect { case ImportSelector.Renamed(name, _) => name; case ImportSelector.Hidden(name) => name }
      found <- originsIn(one.path) if !listed.contains(found.name.takeWhile(_ != '.'))
    yield found.name -> found
    val inTypes = for
      one <- file.fromTypes if one.source.selectors.exists(_.isInstanceOf[ImportSelector.All])
      before = one.names.map(_ + ".").mkString
      found <- originsIn(one.path) if found.name.startsWith(before)
    yield found.name.drop(before.length) -> found
    // Names with a dot, which code can write but no definition can have.
    val inPackages = for (alias, path) <- file.packages.toList; found <- originsIn(path) yield s"$alias.${found.name}" -> found
    val ofTypes = file.fromTypes.flatMap(one => under(one.names.mkString("."), one.typeName, one.path))

    // The packages of the library can use what needs no import too.
    val everywhere = if isLibrary && file.path.nonEmpty then originsIn(Nil) else Nil
    outside = grouped(everywhere.map(found => found.name -> found))
      ++ grouped(originsIn(file.path).map(found => found.name -> found))
      ++ grouped(all ++ inTypes) ++ grouped(inPackages ++ ofTypes) ++ named.filterNot(one => isBuiltIn(one._1)).groupMapReduce(_._1)(one => List(one._2))((first, _) => first) -- own
    types = standard.fold(Map.empty)(_.visibleTypes) -- outside.keys
      ++ (for case (name, List(found)) <- outside; data <- found.typer.ownTypes.get(found.name) yield name -> data)
      ++ ownTypes
      -- ownAliases.keys
    aliases = (for case (name, List(found)) <- outside; alias <- found.typer.ownAliases.get(found.name) yield name -> alias) ++ ownAliases

  /** A function that only the compiler calls, from a package of the library that this file imports. */
  def importedFunction(name: String): Option[Signature] =
    val paths = file.imports.map(_.path) ++ file.packages.values ++ file.fromTypes.map(_.path)
    standard.flatMap(library => paths.distinct.flatMap(library.filesIn).flatMap(_.functions.get(name)).headOption)

  /** Whether several files define a name that this file can use. */
  def isAmbiguous(name: String): Boolean = outside.get(name).exists(_.length > 1)

  /** Reports a name that stands for nothing. */
  def undefined(name: String, message: String, span: Span): Unit =
    if isAmbiguous(name) then
      val files = outside(name).map(found => s"'${found.typer.file.name}'")
      errors.report(s"'$name' is defined in ${files.init.mkString(", ")} and ${files.last}, so it isn't clear which one is meant", span)
    // What can't be compiled yet is reported where it is defined.
    else if outside.get(name).forall(_.exists(_.isKnown)) then
      val around = file.localTypes.find(one => one.span.start <= span.start && span.end <= one.span.end && one.outside(name))
      errors.report(around match
        case Some(LocalType(_, _, Some(owner)))      => s"a type inside '$owner' can't use '$name' without the name in front of it"
        case Some(_)                                 => s"a type inside a function can't use '$name' of the function. Give it a field for that"
        case None if name.contains('.') && isPackage(name.takeWhile(_ != '.')) =>
          val (alias, rest) = name.span(_ != '.')
          s"the package '${file.packages(alias).mkString(".")}' has no '${rest.drop(1)}'"
        case None if isPackage(name)                 => s"'$name' is the package '${file.packages(name).mkString(".")}', so it needs a name after it"
        case None                                    => message
      , span)
      if around.isEmpty then for notes <- notes do notes.undefined += Notes.Undefined(name, span, isMember = false)
      // The definition may be in a file that could not be read.
      for unread <- file.unread if unread.mentions(name) do errors.report(unread.error)

  private def fillInParents(): Unit =
    for source <- sources do
      val typeNames = namesOf(source.data.typeParams)
      require(source.typeParams, typeNames)
      source.data.parents = source.parents.flatMap(parent(_, typeNames))

  /** Finds the types that extensions are for, and adds traits to them. */
  private def findExtended(): Unit =
    extensions = statements.collect { case source: Definition.Extension => source }.map { source =>
      val params = openTypeParams(source.typeParams)
      val names = namesOf(params)
      require(source.typeParams, names)
      val target = typeOf(source.target.tpe, names)
      if target != Type.Unknown then
        for (param, written) <- params.zip(source.typeParams) if !mentions(target, param) do
          errors.report(s"the extended type doesn't contain '${param.name}', so nothing says what it stands for", written.span)
      val extension = Extension(params, target)
      if source.parents.isEmpty then ExtensionSource(source, extension, Nil, names) else addTraits(source, extension)
    }
    for one <- extensions; case Type.Data(data, _) <- List(one.extension.target) if one.added.nonEmpty do
      shared.extensions(data) = shared.extensions.getOrElse(data, Nil) :+ one

  private def mentions(tpe: Type, param: TypeParam): Boolean = tpe.known match
    case Type.Param(found)             => found eq param
    case Type.Data(_, args)            => args.exists(mentions(_, param))
    case Type.Function(params, result) => (result :: params).exists(mentions(_, param))
    case _                             => false

  private def addTraits(source: Definition.Extension, extension: Extension): ExtensionSource =
    val (params, target) = (extension.typeParams, extension.target)
    val names = namesOf(params)
    // Whoever knows the type and the trait has to know this too.
    def isHere(one: DataType) = ownTypes.values.exists(_ eq one)
    def nothing(report: => Unit) =
      report
      ExtensionSource(source, extension, Nil, names, isBroken = true)

    /** Gives a trait to all types of a definition. */
    def toAll(data: DataType, names: TypeNames) =
      val found = source.parents.flatMap(tpe => parent(tpe, names).map(_ -> tpe.span))
      val existing = Members.ancestors(data.self).map(_.definition)
      for (one, span) <- found if existing.contains(one.definition) do errors.report(s"'${data.name}' already extends '${one.definition.name}'", span)
      val added = found.map(_._1).filterNot(one => existing.contains(one.definition))
      for one <- added.find(one => !isHere(data) && !isHere(one.definition)) do
        errors.report(s"'${data.name}' can only get the trait '${one.definition.name}' in the file that defines one of them", source.span)
      data.parents ++= added
      for other <- data.added; one <- other.traits.find(one => added.contains(one)) do
        errors.report(s"${other.target.show} gets the trait '${one.definition.name}' twice", source.span)
      ExtensionSource(source, extension, added, names)

    /** Gives a trait to a type of the library, or only to some types of a definition. */
    def toSome(definition: Option[DataType]) =
      val own = definition.filterNot(_.isLibrary)
      val found = source.parents.flatMap(tpe => parent(tpe, names).map(_ -> tpe.span))
      val problem = found.iterator.flatMap { (one, span) =>
        val name = one.definition.name
        val existing = own.fold(Nil)(data => Members.ancestors(data.self)).exists(_.definition eq one.definition)
        val twice = (own.fold(Nil)(_.added) ++ one.definition.added).find(other => other.traits.exists(_.definition eq one.definition) && overlap(other.target, target))
        val fromLibrary = (one :: Members.ancestors(one)).find(_.definition.isLibrary)
        val message =
          if existing then Some(s"'${own.get.name}' already extends '$name'")
          else if twice.isDefined then Some(s"${twice.get.target.show} already gets the trait '$name', and only one extension can say how")
          else if own.isEmpty && fromLibrary.isDefined then Some(s"${target.show} can't get the trait '$name', because ${if one.definition.isLibrary then "both are" else s"'${fromLibrary.get.definition.name}', which it extends, is"} part of the library")
          else if own.isEmpty && !isHere(one.definition) then Some(s"${target.show} can only get the trait '$name' in the file that defines the trait")
          else if own.exists(!isHere(_)) && !isHere(one.definition) then Some(s"'${own.get.name}' can only get the trait '$name' in the file that defines one of them")
          else None
        message.map(_ -> span)
      }.nextOption()
      problem match
        case Some((message, span)) => nothing(errors.report(message, span))
        case None =>
          val added = Added(params, target, found.map(_._1))
          own match
            case Some(data) => data.added :+= added
            case None       => for one <- added.traits.map(_.definition).distinct do one.added :+= added
          ExtensionSource(source, extension, Nil, names, Some(added))

    target match
      case Type.Unknown => nothing(())
      case Type.Data(data, args) if !data.isLibrary && !data.isTrait && args.distinct.length == args.length && args.forall(_.isInstanceOf[Type.Param]) =>
        val inside = args.zip(data.typeParams).collect { case (Type.Param(param), own) => param.name -> own }.toMap
        // With further requirements, only some types get the trait.
        if params.exists(param => param.requirement.isDefined && inside.get(param.name).exists(_.requirement.isEmpty)) then toSome(Some(data))
        else toAll(data, inside)
      case Type.Data(data, _) if !data.isTrait => toSome(Some(data))
      case _: Type.Basic if target != Type.Unit => toSome(None)
      case _: Type.Param => nothing(errors.report("an extension can't add a trait to every type", source.span))
      case other         => nothing(errors.report(s"an extension can't add a trait to ${other.show}. Only a record, an enum, a class or a type of the library can get one", source.span))

  /** Whether there can be a type that fits both. */
  private def overlap(first: Type, second: Type): Boolean = (first.known, second.known) match
    case (_: Type.Param, _) | (_, _: Type.Param)     => true
    case (Type.Data(a, args), Type.Data(b, others)) => (a eq b) && args.zip(others).forall(overlap(_, _))
    case (a, b)                                      => a == b

  /** Finds the methods of extensions. Those that a trait asks for become methods of the type. */
  private def fillInExtensions(): Unit =
    for one <- extensions if !one.isBroken do
      val target = one.source.target
      val (forTrait, others) = one.functions.partition(function => one.inTraits(internalName(function)))
      for added <- one.partly do
        added.methods = signatures(forTrait, Place.Extended(one.extension), one.names, Set.empty, Some(target.name), forTrait = true)
        added.methods.values.foreach(noteTarget(_, target))
      for case Type.Data(data, _) <- List(one.extension.target) if forTrait.nonEmpty && one.partly.isEmpty do
        val fieldNames = if data.isEnum then Nil else data.cases.flatMap(_.parameters.map(_.name)) ++ data.fields.map(_.name)
        val (existing, added) = forTrait.partition(f => data.methods.contains(internalName(f)) || fieldNames.contains(f.name))
        for function <- existing do errors.report(s"'${data.name}' already has '${function.name}'", function.span)
        data.methods ++= signatures(added, Place.Method(data), one.names, Set.empty, Some(target.name))
        for function <- added do
          checkMethod(function, data, one.names)
          for method <- data.methods.get(internalName(function)) do noteTarget(method, target)
      for function <- others do
        val made = signature(function, Place.Extended(one.extension), namesOf(one.extension.typeParams), Some(target.name))
        noteTarget(made, target)
        val known = ownExtensions.getOrElse(made.name, Nil)
        val isTwice = known.exists { other =>
          other.place match
            case Place.Extended(extension) => extension.target.show == one.extension.target.show
            case _                         => false
        }
        if isTwice then errors.report(s"'${function.name}' is defined twice for ${one.extension.target.show}", function.span)
        else ownExtensions += made.name -> (known :+ made)
        later += { () =>
          if bodies.alreadyHas(one.extension.target, made.name) then
            errors.report(s"${one.extension.target.show} already has '${function.name}', which an extension can't replace", function.span)
        }
      for other <- one.source.members if !other.isInstanceOf[Definition.Function] do
        errors.notYet(s"${Bodies.describe(other)} in an extension", other.span)

  /** The extended value has its own name in each method. */
  private def noteTarget(method: Signature, target: syntax.Param): Unit =
    for notes <- notes; self <- method.self do notes.defineLocal(self, target.name, target.span)

  private def rejectCircles(): Unit =
    for source <- sources do
      if Reach.from(source.data).contains(source.data) then
        errors.report(s"'${source.data.name}' extends itself", source.span)
        source.data.parents = Nil

  private def fillInTypes(): Unit =
    for case source: Definition.Alias <- statements; alias <- ownAliases.get(source.name) do meaningOf(alias)
    // Another name for a whole type can also create its values and take them apart.
    for (name, alias) <- aliases do
      meaningOf(alias) match
        case Some((params, Type.Data(data, args))) if args == params.map(Type.Param(_)) && !data.isTuple => types += name -> data
        case _                                                                                    => ()
    for source <- sources do fillIn(source)

  private def declareFunctions(): Unit =
    ownFunctions = signatures(fileFunctions, Place.File, Map.empty, ownTypes.keySet ++ ownAliases.keySet ++ ownValues.keySet)
    fillInValues()
    for other <- statements do
      other match
        case _: Definition.Function | _: Definition.Record | _: Definition.Enum | _: Definition.Class | _: Definition.Trait | _: Definition.Value | _: Definition.Extension | _: Definition.Alias | _: Definition.Object | _: Import => ()
        case _ => errors.notYet(Bodies.describe(other), other.span)

  /** Methods of extensions follow the same order as other names, but several can have the same name. */
  private def findExtensions(typers: List[Typer]): Unit =
    def methodsIn(path: List[String]): List[(String, Signature)] =
      for
        typer     <- typers.filter(_.file.path == path) ++ standard.toList.flatMap(_.filesIn(path).map(_.typer)) if typer ne this
        (_, some) <- typer.ownExtensions.toList
        method    <- some if !method.isPrivate || path == file.path
      yield method.name -> method
    val imports = file.imports
    val named = for
      one      <- imports
      selector <- one.selectors
      (name, alias) <- selector match
        case ImportSelector.Named(name)          => List((name, name))
        case ImportSelector.Renamed(name, alias) => List((name, alias))
        case _                                   => Nil
      (found, method) <- methodsIn(one.path) if found == name
    yield alias -> method
    val all = for
      one <- imports if one.selectors.exists(_.isInstanceOf[ImportSelector.All])
      listed = one.selectors.collect { case ImportSelector.Renamed(name, _) => name; case ImportSelector.Hidden(name) => name }
      (name, method) <- methodsIn(one.path) if !listed.contains(name)
    yield name -> method
    visibleExtensions = ownExtensions :: List(named, all, methodsIn(file.path)).map(_.distinct.groupMap(_._1)(_._2))

  private def findFunctions(typers: List[Typer]): Unit =
    findExtensions(typers)
    functions = (for case (name, List(found)) <- outside; function <- found.typer.ownFunctions.get(found.name) yield name -> function)
      ++ ownFunctions
    values = (for case (name, List(found)) <- outside; value <- found.typer.ownValues.get(found.name) yield name -> value)
      ++ ownValues
    for notes <- notes if !isLibrary do noteImports(notes)

  /** Writes down what the names in the imports stand for. */
  private def noteImports(notes: Notes): Unit =
    def named(imports: List[Import]) = for
      one <- imports
      selector <- one.selectors
      (name, alias) <- selector match
        case ImportSelector.Named(name)          => List((name, name))
        case ImportSelector.Renamed(name, alias) => List((name, alias))
        case _                                   => Nil
    yield (one, name, alias, selector.span)
    for (_, _, alias, span) <- named(file.imports) do
      val found = outside.getOrElse(alias, Nil).headOption.flatMap(one => one.typer.definitionOf(one.name))
      for what <- found.orElse(visibleExtensions.flatMap(_.getOrElse(alias, Nil)).headOption) do notes.use(what, span, Notes.Position.Path)
    for one <- file.fromTypes; data <- types.get(one.typeName); (_, name, _, span) <- named(List(one.source)) do
      for what <- data.findCase(name).orElse(data.companion.get(name)).orElse(data.values.get(name)).orElse(data.methods.get(name)) do notes.use(what, span, Notes.Position.Path)

  private def definitionOf(name: String): Option[AnyRef] =
    ownTypes.get(name).orElse(ownAliases.get(name)).orElse(ownFunctions.get(name)).orElse(ownValues.get(name))

  private def fillInValues(): Unit =
    for case definition: Definition.Value <- statements do
      if definition.mutable then errors.report("a value outside a function can't change. Use 'vl'", definition.span)
      if definition.modifiers(Modifier.Weak) then errors.report("only a field of a class can be 'weak'", definition.span)
      fillInValue(definition, ownValues.get(_).filter(_.span == definition.span), origin, scopeFor(Place.File, Map.empty), identity)

  /** Prepares the values of one definition, which `find` knows by their names. `complete` can add something to their code. */
  private def fillInValue(definition: Definition.Value, find: String => Option[FileValue], origin: String, scope: => Scope, complete: Expr => Expr): Unit =
    def later(value: FileValue)(expr: => Expr): Unit =
      var isStarted = false
      shared.values(value) = { () =>
        if !isStarted then
          isStarted = true
          value.expr = complete(expr)
          if value.tpe.isEmpty then value.tpe = Some(value.expr.tpe)
      }
    definition.target match
      case syntax.Pattern.Bind(name) =>
        for value <- find(name) do
          value.tpe = definition.tpe.map(typeOf(_, Map.empty))
          later(value)(bodies.valueOf(definition.value, value.tpe, scope))
      case target =>
        // One hidden value holds the whole, and each name takes its part.
        val whole = FileValue(target.names.mkString("(", ", ", ")"), origin, isLibrary, definition.span)
        whole.tpe = definition.tpe.map(typeOf(_, Map.empty))
        later(whole)(bodies.valueOf(definition.value, whole.tpe, scope))
        for name <- target.names; value <- find(name) do later(value)(bodies.partOf(whole, target, name, scope))

  /** The values of an object or a companion. `self` stands for the object in their code. */
  private def valuesIn(data: DataType, members: List[syntax.Statement], self: Option[Variable]): Map[String, FileValue] =
    var result = Map.empty[String, FileValue]
    val place = s"$origin#${data.name}"
    for case definition: Definition.Value <- members do
      if definition.mutable then errors.report("a value of an object can't change. Use 'vl', and put what changes into a 'Shared'", definition.span)
      if definition.modifiers(Modifier.Weak) then errors.report("only a field of a class can be 'weak'", definition.span)
      for name <- definition.target.names do
        if result.contains(name) || (if data.isObject then data.methods else data.companion).contains(name) || data.isEnum && data.findCase(name).isDefined then
          errors.report(s"'$name' is defined twice", definition.span)
        else
          result += name -> FileValue(s"${data.name}.$name", place, isLibrary, definition.span, definition.modifiers(Modifier.Private))
          for notes <- notes do notes.define(result(name), name, definition.span)
      def scope = scopeFor(if data.isObject then Place.Method(data) else Place.Companion(data), Map.empty).copy(self = self)
      val named = result
      fillInValue(definition, named.get(_).filter(_.span == definition.span), place, scope, { code =>
        self.fold(code)(self => Expr.Block(List(Statement.Define(self, Expr.Create(data.cases.head, Nil, Nil))), code))
      })
    result

  /** The type of a value outside of functions. If it isn't written, it is that of what stands behind the `=`. */
  def valueType(value: FileValue, span: Span): Type =
    if value.tpe.isEmpty then for complete <- shared.values.get(value) do complete()
    value.tpe.getOrElse {
      errors.report(s"the type of '${value.name}' depends on itself here. Write it after the name", span)
      Type.Unknown
    }

  private def checkTypes(): Unit = if !isLibrary then
    checkTypeImports()
    for source <- sources do checkTraits(source)
    for one <- extensions; added <- one.partly do checkAdded(one, added)

  /** The function to start from. For a `main` with arguments or a `Result`, that is one that calls it. */
  private def main(): Option[Signature] =
    fileFunctions.find(_.name == "main") match
      case None => errors.report("the program needs a 'fn main(): Unit' to start from", Span(0, 0))
      case Some(function) =>
        function.params match
          case None         => errors.report("'main' needs parentheses: 'fn main(): Unit'", function.span)
          case Some(Nil)    => ()
          case Some(_) =>
            for main <- functions.get("main") do
              val fits = main.parameters.map(p => (p.variable.tpe, p.kind)) == List((Type.array(Type.String), ParamKind.Single))
              if !fits && !main.parameters.exists(_.variable.tpe == Type.Unknown) then
                errors.report("'main' can only have one parameter, an 'Array[String]' with the arguments of the program", function.span)
        for param <- function.typeParams.headOption do errors.report("'main' can't have type parameters", param.span)
        for signature <- functions.get("main") do
          signature.result match
            case Type.Unit | Type.Unknown => ()
            case Type.Data(DataType.Result, List(Type.Unit, error)) =>
              if Members.holdsFunction(error) || error == Type.Unit then errors.report(s"'main' can't end with ${error.show}, because it can't be printed", function.result.span)
            case _ => errors.report("'main' must have the result type 'Unit' or a 'Result[Unit, ...]'", function.result.span)
    functions.get("main").map(main => if main.parameters.isEmpty && main.result == Type.Unit then main else starting(main))

  /** The functions with `@test`. */
  private def tests: List[Signature] = fileFunctions.flatMap(function => functions.get(function.name)).filter(_.testText.isDefined)

  /** The function that runs the chosen test. Its result is the exit status. */
  private def startingTests(tests: List[Signature]): Signature =
    val library = Library.standard
    val place = Span(0, 0)
    def call(function: Signature, args: Expr*) =
      Expr.Call(function, Nil, None, function.parameters.zip(args).map(Argument(_, _)), isExact = false)(place)
    val runs = tests.zipWithIndex.map { (test, index) =>
      val called = call(test)
      val run = test.result match
        case Type.Data(DataType.Result, List(_, tpe)) =>
          val List(ok, err) = DataType.Result.cases: @unchecked
          val error = Variable("error", tpe, mutable = false)
          val message = Expr.Format(List(PrintPiece.Characters("the test ended with an error: "), PrintPiece.Value(Expr.Read(error))))
          Expr.Match(called, List(
            Branch(Pattern.Fits(ok, List(Pattern.Anything)), None, Expr.UnitValue),
            Branch(Pattern.Fits(err, List(Pattern.Bind(error, Pattern.Anything))), None, call(library.function("_test_failed"), message))
          ))
        case _ => called
      Statement.Run(Expr.If(call(library.function("_test_chosen"), Expr.WholeNumber(index, Type.Int)), run, Expr.UnitValue))
    }
    val start = Signature("main (tests)", Place.File, Nil, Some(Nil), Type.Long, isPrivate = false, isInfix = false, isOverride = false, isFinished = true)
    start.body = Expr.Block(runs, call(library.function("_test_status")))
    start

  /** Checks how a function with `@test` looks. */
  private def checkTest(function: Definition.Function, signature: Signature): Unit =
    if function.params.isEmpty then errors.report(s"a test needs parentheses: 'fn ${function.name}(): Unit'", function.span)
    for param <- function.params.getOrElse(Nil).headOption do errors.report("a test can't have parameters", param.span)
    for param <- function.typeParams.headOption do errors.report("a test can't have type parameters", param.span)
    signature.result match
      case Type.Unit | Type.Unknown => ()
      case Type.Data(DataType.Result, List(Type.Unit, error)) if !Members.holdsFunction(error) && error != Type.Unit => ()
      case _ => errors.report("a test must have the result type 'Unit' or a 'Result[Unit, ...]'", function.result.span)

  /** Shows a place of this file as `file:line:column`. */
  private[typed] def placeOf(span: Span): String = file.source.fold("")(source => Sources(List(source)).place(span))

  /** The code at a place, in one line. */
  private[typed] def codeAt(span: Span): String =
    file.source.fold("")(source => source.text.substring(span.start - source.start, span.end - source.start).linesIterator.map(_.trim).mkString(" "))

  /** The function that gives `main` the arguments, and prints the error that it returns. Its result is the exit status. */
  private def starting(main: Signature): Signature =
    val library = Library.standard
    val place = Span(0, 0)
    def call(function: Signature, args: Expr*) =
      Expr.Call(function, Nil, None, function.parameters.zip(args).map(Argument(_, _)), isExact = false)(place)
    val called = call(main, main.parameters.map(_ => call(library.function("_arguments")))*)
    val body = main.result match
      case Type.Data(DataType.Result, List(_, tpe)) =>
        val List(ok, err) = DataType.Result.cases: @unchecked
        val error = Variable("error", tpe, mutable = false)
        val message = Members.as(tpe, library.visibleTypes("Error")).fold(Expr.Format(List(PrintPiece.Value(Expr.Read(error))))) { data =>
          val method = data.definition.methods("message")
          Expr.Call(method, Members.ownerArguments(tpe, method), Some(Expr.Read(error)), Nil, isExact = false)(place)
        }
        val failed = Expr.Block(List(Statement.Run(call(library.function("_print_error"), message))), Expr.WholeNumber(1, Type.Long))
        Expr.Match(called, List(
          Branch(Pattern.Fits(ok, List(Pattern.Anything)), None, Expr.WholeNumber(0, Type.Long)),
          Branch(Pattern.Fits(err, List(Pattern.Bind(error, Pattern.Anything))), None, failed)
        ))
      case _ => Expr.Block(List(Statement.Run(called)), Expr.WholeNumber(0, Type.Long))
    val start = Signature("main (start)", Place.File, Nil, Some(Nil), Type.Long, isPrivate = false, isInfix = false, isOverride = false, isFinished = true)
    start.body = body
    start

  // Types that the file defines

  private def dataSource(statement: syntax.Statement): Option[DataSource] =
    def source(
        kind: DataKind,
        name: String,
        typeParams: List[syntax.TypeParam],
        cases: List[CaseSource],
        parents: List[syntax.Type],
        members: List[syntax.Statement],
        annotations: List[syntax.Annotation] = Nil
    ) =
      val known = if isLibrary && isMain then DataType.known.find(_.name == name) else None
      val shown = Lifting.shown(name)
      // Its number tells a type in a function apart from others of the file.
      val place = if shown == name then origin else s"$origin#${name.drop(shown.length + 1)}"
      Some(DataSource(name, known.getOrElse(DataType(shown, openTypeParams(typeParams), kind, isLibrary, place)), typeParams, cases, parents, members, statement.span, annotations))

    statement match
      case Definition.Record(_, name, typeParams, params, parents, members, annotations) =>
        source(DataKind.Record, name, typeParams, List(CaseSource(Lifting.shown(name), Some(params), statement.span)), parents, members, annotations)
      case Definition.Class(_, name, typeParams, params, parents, members, annotations) =>
        source(DataKind.Class, name, typeParams, List(CaseSource(Lifting.shown(name), Some(params), statement.span)), parents, members, annotations)
      case Definition.Enum(_, name, typeParams, parents, members, annotations) =>
        val cases = members.collect { case one: Definition.EnumCase => CaseSource(one.name, one.params, one.span, one.annotations) }
        source(DataKind.Enum, name, typeParams, cases, parents, members, annotations)
      case Definition.Trait(_, name, typeParams, parents, members) =>
        source(DataKind.Trait, name, typeParams, Nil, parents, members)
      case Definition.Object(_, name, parents, members, annotations) =>
        val result = source(DataKind.Record, name, Nil, List(CaseSource(Lifting.shown(name), None, statement.span)), parents, members, annotations)
        result.foreach(_.data.isObject = true)
        result
      case _ => None

  private def openTypeParams(params: List[syntax.TypeParam]): List[TypeParam] =
    for duplicate <- params.diff(params.distinctBy(_.name)) do
      errors.report(s"the type parameter '${duplicate.name}' is defined twice", duplicate.span)
    params.map { param =>
      val made = TypeParam(param.name, param.variance)
      for notes <- notes do notes.defineLocal(made, param.name, param.span)
      made
    }

  private def namesOf(params: List[TypeParam]): TypeNames = params.map(p => p.name -> p).toMap

  /** Fills in the traits that type parameters require. `T: Same` means `T: Same[T]` if `Same` has a type parameter. */
  private def require(params: List[syntax.TypeParam], typeNames: TypeNames): Unit =
    for param <- params; written <- param.requirement do
      val self = syntax.Type.Named(List(param.name), Nil)(using written.span)
      val complete = written match
        case syntax.Type.Named(List(name), Nil) if types.get(name).exists(_.typeParams.length == 1) =>
          syntax.Type.Named(List(name), List(self))(using written.span)
        case other => other
      typeNames(param.name).requirement = traitOf(complete, typeNames)

  private def parent(tpe: syntax.Type, typeNames: TypeNames): Option[Type.Data] =
    checkVariance(tpe, typeNames, Variance.Out)
    traitOf(tpe, typeNames)

  private def traitOf(tpe: syntax.Type, typeNames: TypeNames): Option[Type.Data] = typeOf(tpe, typeNames) match
    case data: Type.Data if data.definition.isTrait => Some(data)
    case Type.Unknown                               => None
    case other =>
      errors.report(s"'${other.show}' is not a trait", tpe.span)
      None

  /** Reports later if a type doesn't extend the traits that the parameters require. */
  def checkRequirements(params: List[TypeParam], args: List[Type], replacements: Map[TypeParam, Type], span: Span): Unit =
    atEnd += { () =>
      for (param, arg) <- params.zip(args); written <- param.requirement if arg.known != Type.Unknown do
        val needed = written.replace(replacements)
        def numbers(fits: Boolean, needed: String): Option[String] = Option.when(!fits)(s"this needs $needed, not ${arg.show}${if arg.isExact then ", which has methods of its own, such as 'x.abs'" else ""}")
        val isBasic = (written.definition eq DataType.Ordered) && arg.isOrdered
        val isRequired = arg.known match
          case Type.Param(param) => param.requirement.exists(_.definition eq written.definition)
          case _                 => false
        val numberProblem = written.definition match
          case _ if isRequired  => None
          case DataType.Number  => numbers(arg.isNumber, "a number")
          case DataType.Integer => numbers(arg.isWhole && !arg.isUnsigned, if arg.isUnsigned then "an Int or a Long" else "a whole number")
          case DataType.Decimal =>
            numbers(arg.isDecimal, "a Double or a Float").map(_ + (if arg.isWhole then ". Convert it with '.toDouble'" else ""))
          case _ => None
        val isForNumbers = Set(DataType.Number, DataType.Integer, DataType.Decimal)(written.definition)
        val isForJson = JsonCode.needs(written.definition).isDefined
        for problem <- numberProblem.orElse(JsonCode.message(written.definition, arg)) do errors.report(problem, span)
        if !isBasic && !isForNumbers && !isForJson && !Members.as(arg, written.definition).exists(found => Inference(errors).same(found, needed) || Members.isSpecial(found, needed)) then
          errors.report(s"${arg.show} doesn't extend ${needed.show}, which '${param.name}' requires", span)
    }

  /** Notes that this file needs a service. */
  def takes(service: Service): Unit = shared.taken += file.source.fold(0)(_.start) -> service

  /** Runs a check once every open type is known. */
  def whenKnown(check: => Unit): Unit = atEnd += (() => check)

  /** The type of a field. If it isn't written, it is that of the field's value. */
  def fieldType(owner: DataType, field: ObjectField, span: Span): Type =
    if field.tpe.isEmpty then for complete <- constructors.get(owner) do complete()
    field.tpe.getOrElse {
      errors.report(s"the type of '${field.name}' depends on itself here. Write it after the name", span)
      Type.Unknown
    }

  private val insideFunction = "a service has to stand outside of functions"

  private def addService(definition: DataType | Signature, annotation: syntax.Annotation, span: Span): Unit =
    if file.isTest then errors.report("a file in the test folder can't have services, because the tests would find two of everything. Pass the object to 'inject'", annotation.span)
    // What packages of others need is up to the program.
    else if !file.path.headOption.exists(_.contains(jez.Dependencies.mark)) then shared.services += Service(definition, placeOf(span), file.name, span, file.source.fold(0)(_.start))

  private def fillIn(source: DataSource): Unit =
    val data = source.data
    val typeNames = namesOf(data.typeParams)

    for duplicate <- source.cases.diff(source.cases.distinctBy(_.name)) do
      errors.report(s"the case '${duplicate.name}' is defined twice", duplicate.span)
    data.cases = source.cases.zipWithIndex.map { (one, index) =>
      DataCase(data, one.name, index, one.params.map(parameters(_, typeNames, scopeFor(Place.File, typeNames))))
    }
    for notes <- notes; (made, one) <- data.cases.zip(source.cases) if data.isEnum do notes.define(made, one.name, one.span)
    Annotations(errors, notes).read(data, source.annotations, data.cases.zip(source.cases).map((made, one) => (made, one.annotations, one.params.getOrElse(Nil))))
    for annotation <- source.annotations.find(_.name == "service") if (data.isClass || data.isObject) && data.typeParams.isEmpty do
      if Lifting.isLifted(source.name) then errors.report(insideFunction, annotation.span) else addService(data, annotation, source.span)
    if data.isClass then
      for one <- source.cases; param <- one.params.getOrElse(Nil) if param.kind == ParamKind.OnDemand do
        errors.report("a class parameter can't be evaluated only when used", param.span)
    for one <- source.cases; param <- one.params.getOrElse(Nil) if !data.isClass || param.field.isDefined do
      checkVariance(param.tpe, typeNames, if param.field.exists(_.mutable) then Variance.Exact else Variance.Out)
    if data.isClass || data.isRecord && !data.isObject then fillInFields(source, typeNames)

    val methods = source.members.collect { case function: Definition.Function => function }
    val fieldNames = if data.isEnum then Set.empty else (data.cases.flatMap(_.parameters.map(_.name)) ++ data.fields.map(_.name)).toSet
    data.methods = signatures(methods, Place.Method(data), typeNames, fieldNames)
    for method <- methods do checkMethod(method, data, typeNames)
    if data.isObject then data.values = valuesIn(data, source.members, Some(Variable("this", data.self, mutable = false)))
    if data.path.isDefined || data.methods.values.exists(_.route.isDefined) then whenKnown(Routes(errors).checkController(data, source.span))

    for member <- source.members do
      member match
        case Definition.Companion(members) =>
          val inside = members.collect { case function: Definition.Function => function }
          val caseNames = if data.isEnum then data.cases.map(_.name).toSet else Set.empty
          data.companion = signatures(inside, Place.Companion(data), Map.empty, caseNames)
          data.values = valuesIn(data, members, None)
          for other <- members if !other.isInstanceOf[Definition.Function | Definition.Value] do
            errors.report(s"${Bodies.describe(other)} has to stand outside of objects", other.span)
        case _: Definition.Function | _: Definition.EnumCase => ()
        case _: Definition.Value | _: syntax.Expr if data.isClass => ()
        case _: Definition.Value if data.isRecord => ()
        case other if data.isObject || data.isClass => errors.report(s"${Bodies.describe(other)} has to stand outside of ${if data.isObject then "objects" else "types"}", other.span)
        case other                   => errors.notYet(s"${Bodies.describe(other)} in a type", other.span)

  /** The fields of a class, or the values in the body of a record. */
  private def fillInFields(source: DataSource, typeNames: TypeNames): Unit =
    val data = source.data
    val values = source.members.collect { case value: Definition.Value => value }
    val params = source.cases.filter(_ => data.isClass).flatMap(_.params.getOrElse(Nil)).zip(data.cases.head.parameters).map { (param, typed) =>
      val access = param.field.fold(Access.Unmarked)(field => if field.isPrivate then Access.Private else Access.Public)
      val field = ObjectField(param.name, param.field.exists(_.mutable), access)
      field.tpe = Some(typed.variable.tpe)
      for notes <- notes do notes.define(field, param.name, param.span)
      field
    }
    val others = values.flatMap { value =>
      for tpe <- value.tpe do checkVariance(tpe, typeNames, if value.mutable then Variance.Exact else Variance.Out)
      val access = if value.modifiers(Modifier.Private) then Access.Private else Access.Public
      val isWhole = value.target.isInstanceOf[syntax.Pattern.Bind]
      if value.modifiers(Modifier.Weak) && data.isRecord then errors.report("only a field of a class can be 'weak'", value.span)
      else if value.modifiers(Modifier.Weak) && !isWhole then errors.report("a value that is taken apart can't be 'weak'", value.span)
      value.target.names.map { name =>
        val field = ObjectField(name, value.mutable, access, isWeak = isWhole && data.isClass && value.modifiers(Modifier.Weak), value.span)
        if isWhole then field.tpe = value.tpe.map(typeOf(_, typeNames))
        for notes <- notes do notes.define(field, name, value.span)
        (field, value)
      }
    }
    data.fields = params
    for (field, value) <- others do
      if data.fields.exists(_.name == field.name) || data.isRecord && data.cases.head.parameters.exists(_.name == field.name) then errors.report(s"'${field.name}' is defined twice", value.span)
      else data.fields :+= field
    var isStarted = false
    constructors(data) = { () =>
      if !isStarted then
        isStarted = true
        val code = source.members.collect { case statement: (Definition.Value | syntax.Expr) => statement }
        if data.isClass || others.nonEmpty then bodies.construct(data, code, scopeFor(Place.Method(data), typeNames))
    }

  /** Checks that a type fits together with the traits that it extends. */
  private def checkTraits(source: DataSource): Unit =
    val data = source.data
    if !data.isTrait && Routes.isController(data.self) then Routes(errors).addMethod(data, source.span)
    val extensions = shared.extensions.getOrElse(data, Nil)
    val members = source.members ++ extensions.flatMap(_.functions)
    val ancestors = Members.ancestors(data.self)
    for definition <- ancestors.map(_.definition).distinct if ancestors.count(_.definition eq definition) > 1 do
      errors.report(s"'${data.name}' extends '${definition.name}' with different types", source.span)
    val names = ancestors.flatMap(_.definition.methods.values.filter(!_.isPrivate).map(_.name)).distinct
    var missing = List.empty[Members.Method]

    def check(name: String): Unit =
      val inherited = Members.inherited(data.self, name)
      val finished = inherited.filter(_.signature.isFinished)
      def owner = finished.headOption.getOrElse(inherited.head).owner.definition.name
      val shown = Bodies.shownName(name)
      val span = members.collectFirst { case f: Definition.Function if internalName(f) == name => f.span }.getOrElse(source.span)
      val field =
        if data.isObject then data.values.get(name).map(v => (valueType(v, source.span), if v.isPrivate then Access.Private else Access.Public))
        else
          data.fields.find(f => f.name == name && f.access != Access.Unmarked).map(f => (fieldType(data, f, source.span), f.access))
            .orElse(data.cases.headOption.filter(_ => data.isRecord).flatMap(_.parameters.find(_.name == name)).map(p => (p.variable.tpe, Access.Public)))
      (data.methods.get(name), field) match
        case (Some(method), _) => checkReplacing(method, inherited, data.self, span)
        case (None, Some((tpe, access))) =>
          if access == Access.Private then errors.report(s"'$shown' can't be private, because '$owner' has it", span)
          else if finished.nonEmpty then errors.report(s"'$owner' already defines '$shown', so a field can't have this name", span)
          for one <- inherited.find(one => one.signature.params.isDefined || !Inference(errors).same(tpe, Members.result(one))) do
            errors.report(s"'$shown' doesn't fit '${one.owner.definition.name}', which has '${Members.show(one)}'", span)
          // Code that knows only the trait calls a method, which reads the value.
          for value <- data.values.get(name) if data.isObject do
            val reading = Signature(name, Place.Method(data), Nil, None, tpe, isPrivate = false, isInfix = false, isOverride = false, isFinished = true, origin = origin)
            reading.body = Expr.ReadValue(value, tpe)
            data.methods += name -> reading
        case (None, None) =>
          finished match
            case first :: second :: _ =>
              errors.report(
                s"'${first.owner.definition.name}' and '${second.owner.definition.name}' both define '$shown', so '${data.name}' needs its own",
                span
              )
            case _ if inherited.length > 1 && inherited.exists(one => !agrees(inherited.head.signature, one, inherited.head.owner)) =>
              errors.report(s"the traits of '${data.name}' have different versions of '$shown'", span)
            case Nil if !data.isTrait => missing :+= inherited.head
            case _                    => ()

    names.foreach(check)
    // What only an added trait asks for is missing in its extension.
    val byPlace = missing.groupBy(one => extensions.find(_.added.exists(Members.as(_, one.owner.definition).isDefined)).fold(source.span)(_.source.span))
    for (span, some) <- byPlace do
      for notes <- notes do notes.missingMethods += Notes.Missing(span, some.map(Members.show))
      errors.report(s"'${data.name}' has to define ${some.map(one => s"'${Members.show(one)}'").mkString(" and ")}", span)
    for case function: Definition.Function <- source.members if function.modifiers(Modifier.Override) && !names.contains(internalName(function)) do
      errors.report("there is nothing to override", function.span)

  /** Checks a method that stands for those of some traits, which a type extends. */
  private def checkReplacing(method: Signature, inherited: List[Members.Method], tpe: Type, span: Span): Unit =
    val finished = inherited.filter(_.signature.isFinished)
    val owner = finished.headOption.getOrElse(inherited.head).owner.definition.name
    val shown = Bodies.shownName(method.name)
    if method.isPrivate then errors.report(s"'$shown' can't be private, because '$owner' has it", span)
    if finished.nonEmpty && !method.isOverride then
      for notes <- notes do notes.replacements += Notes.Replacement("Add 'override'", Span(span.start, span.start), "override ")
      errors.report(s"'$shown' replaces the one of '$owner', so it needs 'override'", span)
    for one <- inherited.find(!agrees(method, _)) do
      errors.report(s"'$shown' doesn't fit '${one.owner.definition.name}', which has '${Members.show(one)}'", span)
    if method.parameters.exists(_.hasDefault) then errors.report(s"a default for '$shown' has to stand in '$owner', so that every call uses the same one", span)
    else
      for one <- inherited; (own, param) <- method.parameters.zip(one.signature.parameters) if param.hasDefault && own.inherited.isEmpty do
        val typeArgs = one.owner.definition.typeParams.zip(one.owner.args) ++ one.signature.ownTypeParams.zip(method.ownTypeParams.map(Type.Param(_)))
        own.inherited = Some(InheritedDefault(param, one.signature, typeArgs.toMap + (one.owner.definition.extender -> tpe)))

  /** Checks that an extension has what the traits need that it adds to some types. */
  private def checkAdded(source: ExtensionSource, added: Added): Unit =
    if added.traits.exists(Routes.isController) then errors.report("an extension can't make a controller. Only a class can be one", source.source.span)
    val names = added.traits.flatMap(_.definition.methods.values.filter(!_.isPrivate).map(_.name)).distinct
    val missing = names.flatMap { name =>
      val inherited = Members.inherited(added.traits, name)
      val finished = inherited.filter(_.signature.isFinished)
      added.methods.get(name) match
        case Some(method) =>
          val span = source.functions.find(internalName(_) == name).fold(source.source.span)(_.span)
          checkReplacing(method, inherited, added.target, span)
          None
        case None =>
          for second <- finished.lift(1) do
            errors.report(s"'${finished.head.owner.definition.name}' and '${second.owner.definition.name}' both define '${Bodies.shownName(name)}', so the extension needs its own", source.source.span)
          Option.when(finished.isEmpty)(inherited.head)
    }
    if missing.nonEmpty then
      for notes <- notes do notes.missingMethods += Notes.Missing(source.source.span, missing.map(Members.show))
      errors.report(s"the extension of ${added.target.show} has to define ${missing.map(one => s"'${Members.show(one)}'").mkString(" and ")}", source.source.span)

  /** Whether a method can stand for one of a trait. */
  private def agrees(method: Signature, inherited: Members.Method, owner: Type.Data): Boolean =
    agrees(Members.Method(method, owner), inherited)

  private def agrees(method: Signature, inherited: Members.Method): Boolean =
    agrees(Members.Method(method, method.owner.fold(inherited.owner)(_.self)), inherited)

  private def agrees(first: Members.Method, second: Members.Method): Boolean =
    val (a, b) = (first.signature, second.signature)
    // The type parameters of the methods can have different names.
    val renamed = b.ownTypeParams.zip(a.ownTypeParams.map(Type.Param(_))).toMap
    def requirements(method: Members.Method) =
      method.signature.ownTypeParams.map(_.requirement.map(r => Members.asSeen(r, method).replace(renamed)))
    def types(method: Members.Method) =
      (Members.result(method) :: Members.parameters(method)).map(_.replace(renamed))
    a.params.isDefined == b.params.isDefined && a.parameters.map(_.kind) == b.parameters.map(_.kind)
      && a.ownTypeParams.length == b.ownTypeParams.length && requirements(first) == requirements(second)
      && types(first).zip(types(second)).forall(Inference(errors).same(_, _))

  private def checkMethod(method: Definition.Function, data: DataType, typeNames: TypeNames): Unit =
    // A method's own type parameter can hide one of the type.
    val visible = typeNames -- method.typeParams.map(_.name)
    for param <- method.params.getOrElse(Nil) do checkVariance(param.tpe, visible, Variance.In)
    checkVariance(method.result, visible, Variance.Out)
    if data.isTrait then
      if method.body.isEmpty && method.modifiers(Modifier.Private) then
        errors.report(s"'${method.name}' is private, so no other type can define it. It needs a body", method.span)
    if method.name == "==" then
      for signature <- data.methods.get("==") do
        val params = signature.parameters.map(_.variable.tpe)
        val fits = signature.ownTypeParams.isEmpty && signature.result == Type.Bool && params == List(data.self)
        // One that replaces the one of a trait takes any value of the trait.
        if !fits then whenKnown {
          if !Members.inherited(data.self, "==").exists(one => Members.parameters(one) == params) then
            errors.report(s"'==' must take one ${data.self.show} and return Bool", method.span)
        }
      for param <- method.params.getOrElse(Nil); default <- param.default do
        errors.report("the parameter of '==' can't have a default", default.span)

  /** Checks that `in` parameters stand only where values go in, and `out` ones
    * where they come out. `place` is what the type stands for.
    */
  private def checkVariance(tpe: syntax.Type, typeNames: TypeNames, place: Variance): Unit =
    val opposite = Typer.opposite(place)
    tpe match
      case _ if isLibrary => () // the compiler knows how its types are stored
      case syntax.Type.Named(List(name), Nil) =>
        for param <- typeNames.get(name) if param.variance != Variance.Exact && param.variance != place do
          val (mark, direction) = if param.variance == Variance.Out then ("out", "comes out") else ("in", "goes in")
          errors.report(s"'$name' is marked '$mark', so it can only be the type of what $direction", tpe.span)
      case syntax.Type.Named(List(name), args) if aliases.contains(name) =>
        for (params, meaning) <- meaningOf(aliases(name)).toList; (param, arg) <- params.zip(args); inside <- places(meaning, param, place) do
          checkVariance(arg, typeNames, inside)
      case syntax.Type.Named(List(name), args) =>
        for data <- types.get(name); (param, arg) <- data.typeParams.zip(args) do
          val inside = param.variance match
            case Variance.Out   => place
            case Variance.In    => opposite
            case Variance.Exact => Variance.Exact
          checkVariance(arg, typeNames, inside)
      case syntax.Type.Function(params, result) =>
        for param <- params do checkVariance(param, typeNames, opposite)
        checkVariance(result, typeNames, place)
      case syntax.Type.Tuple(elements) => for element <- elements do checkVariance(element, typeNames, place)
      case syntax.Type.Optional(value) => checkVariance(value, typeNames, place)
      case _                           => ()

  /** Where a type parameter stands in a type, as in `checkVariance`. */
  private def places(tpe: Type, param: TypeParam, place: Variance): Set[Variance] = tpe.known match
    case Type.Param(found) => if found eq param then Set(place) else Set.empty
    case Type.Data(definition, args) =>
      definition.typeParams.zip(args).flatMap { (inside, arg) =>
        places(arg, param, inside.variance match
          case Variance.Out   => place
          case Variance.In    => opposite(place)
          case Variance.Exact => Variance.Exact
        )
      }.toSet
    case Type.Function(params, result) => params.flatMap(places(_, param, opposite(place))).toSet ++ places(result, param, place)
    case _                             => Set.empty

  // Functions

  /** `taken` holds names that these functions can't have. */
  private def signatures(
      definitions: List[Definition.Function],
      place: Place,
      typeNames: TypeNames,
      taken: Set[String],
      receiverName: Option[String] = None,
      forTrait: Boolean = false
  ): Map[String, Signature] =
    var result = Map.empty[String, Signature]
    for function <- definitions do
      val made = signature(function, place, typeNames, receiverName, forTrait)
      if result.contains(made.name) || taken(made.name) then errors.report(s"'${function.name}' is defined twice", function.span)
      else result += made.name -> made
    result

  /** `receiverName` is set in an extension. */
  private def signature(function: Definition.Function, place: Place, outerTypes: TypeNames, receiverName: Option[String], forTrait: Boolean = false): Signature =
    val typeParams = openTypeParams(function.typeParams)
    val typeNames = outerTypes ++ namesOf(typeParams)
    require(function.typeParams, typeNames)
    val name = internalName(function)
    if function.modifiers(Modifier.Override) && !place.isInstanceOf[Place.Method] && !forTrait then
      errors.report("there is nothing to override", function.span)
    for param <- function.params.getOrElse(Nil) if receiverName.contains(param.name) do
      errors.report(s"'${param.name}' is already the name of the extended value", param.span)
    // Defaults see what the function sees, except for its parameters and `this`.
    val outside = place match
      case Place.Method(_) => Place.File
      case other           => other
    val params = function.params.map(parameters(_, typeNames, scopeFor(outside, typeNames)))
    val signature = Signature(
      name,
      place,
      typeParams,
      params,
      typeOf(function.result, typeNames),
      isPrivate = function.modifiers(Modifier.Private),
      isInfix = function.modifiers(Modifier.Infix),
      isOverride = function.modifiers(Modifier.Override),
      isFinished = function.body.isDefined,
      isLibrary = isLibrary,
      origin = origin,
      receiverName = receiverName
    )
    Annotations(errors, notes).readFunction(signature, function)
    for annotation <- function.annotations.find(_.name == "service") if signature.isService do addService(signature, annotation, function.span)
    for notes <- notes do notes.define(signature, function.name, function.span)
    later += { () =>
      val locals = entriesOf(signature)
      val ending = Some(Ending(Some(signature.result)))
      // An extension sees a type from outside, and its value only by the name that it gives it.
      val scope = receiverName match
        case Some(name) => scopeFor(Place.File, typeNames).copy(names = locals ++ signature.self.map(name -> Entry.Defined(_)), ending = ending)
        case None       => scopeFor(place, typeNames).copy(names = locals, self = signature.self, ending = ending)
      val complete = scope.copy(typeParams = signature.typeParams)
      if signature.testText.isDefined then checkTest(function, signature)
      for body <- function.body if notes.forall(_.needs(function.span)) do
        def checked =
          if signature.testText.isDefined then bodies.testBody(body, signature.result, complete)
          else bodies.complete(body, signature.result, complete)
        // How an object is stored depends on whether a method reads a parameter without `vl` or `mt`.
        val isNeeded = signature.owner.exists(_.fields.exists(_.access == Access.Unmarked))
        if !isLibrary || isNeeded then signature.body = checked
        else
          signature.checkBodyLater { () =>
            val result = checked
            shared.finish()
            if errors.count > 0 then shared.fail(errors.all)
            result
          }
    }
    signature

  /** Functions next to each other inside another function, which can call each other. Returns the scope for the code after them. */
  def locals(functions: List[Definition.Function], scope: Scope): Scope =
    val checks = ListBuffer.empty[() => Unit]
    // As in a function value, what can change outside can only be read.
    val changeable = scope.names.values.collect { case Entry.Defined(variable) if variable.mutable => variable }.toSet
    val outer = scope.names.map {
      case (name, Entry.Defined(variable)) if scope.unfinished.exists(_(variable)) => name -> Entry.Unfinished
      case (name, _: Entry.Column) => name -> Entry.Unusable(s"a function inside this argument can't use the column '$name'. Give it a parameter")
      case other                   => other
    }
    val made = functions.map { function =>
      val typeParams = openTypeParams(function.typeParams)
      val typeNames = scope.typeNames ++ namesOf(typeParams)
      require(function.typeParams, typeNames)
      val around = scope.copy(names = outer, typeNames = typeNames, typeParams = scope.typeParams ++ typeParams, placeholders = Nil, outside = scope.outside ++ changeable, ending = None, rows = None)
      val params = function.params.map(parameters(_, typeNames, around, checks))
      val signature = Signature(function.name, Place.Local(scope.typeParams), typeParams, params, typeOf(function.result, typeNames), isPrivate = false, isInfix = false, isOverride = false, isFinished = true, origin = origin)
      for annotation <- function.annotations.find(_.name == "service") do errors.report(insideFunction, annotation.span)
      for notes <- notes do notes.defineLocal(signature, function.name, function.span)
      (function, signature, around)
    }
    for (function, index) <- functions.zipWithIndex if scope.names.get(function.name).exists(_ != Entry.Later) || functions.take(index).exists(_.name == function.name) do
      errors.report(s"'${function.name}' is defined twice in this block", function.span)
    val names = made.map((_, signature, _) => signature.name -> Entry.Function(signature))
    for (function, signature, around) <- made; body <- function.body do
      val inside = around.copy(names = around.names ++ names ++ entriesOf(signature), ending = Some(Ending(Some(signature.result))))
      signature.body = bodies.complete(body, signature.result, inside)
    checks.foreach(_())
    scope.copy(names = scope.names ++ names)

  private def entriesOf(signature: Signature): Map[String, Entry] = signature.parameters.map { p =>
    p.name -> (if p.kind == ParamKind.OnDemand then Entry.OnDemand(p.variable) else Entry.Defined(p.variable))
  }.toMap

  /** `-v` and `a - b` can be defined next to each other. */
  private def internalName(function: Definition.Function): String =
    if function.name == "-" && function.params.contains(Nil) then Bodies.negation else function.name

  private def scopeFor(place: Place, typeNames: TypeNames): Scope =
    val owner = place match
      case Place.File | Place.Extended(_) | Place.Local(_) => None
      case Place.Method(owner)                             => Some(owner)
      case Place.Companion(owner)                          => Some(owner)
    Scope(Map.empty, typeNames, owner, None, typeParams = typeNames.values.toList)

  /** `checks` gets what can only be checked later. */
  private def parameters(params: List[syntax.Param], typeNames: TypeNames, scope: Scope, checks: ListBuffer[() => Unit] = later): List[Parameter] =
    for duplicate <- params.diff(params.distinctBy(_.name)) do
      errors.report(s"the parameter '${duplicate.name}' is defined twice", duplicate.span)
    params.map { param =>
      val written = typeOf(param.tpe, typeNames)
      val tpe = param.kind match
        case _ if written == Type.Unknown => written
        case ParamKind.Single             => written
        case ParamKind.Repeated           => Type.Data(DataType.Vector, List(written))
        case ParamKind.OnDemand           => Type.Function(Nil, written)
      val result = Parameter(Variable(param.name, tpe, mutable = false), param.default.isDefined, param.kind)
      for notes <- notes do notes.define(result.variable, param.name, param.span)
      for default <- param.default do
        val value = if param.kind == ParamKind.OnDemand then Bodies.onDemand(default) else default
        checks += (() => result.default = Some(bodies.complete(value, result.variable.tpe, scope)))
      result
    }

  // Types

  /** Whether `first.second` is the name of something that this file can use. */
  def isJoined(name: String): Boolean = outside.contains(name) || ownTypes.contains(name) || ownAliases.contains(name)

  /** Whether a name only stands for a package. */
  def isPackage(name: String): Boolean = file.packages.contains(name) && !outside.contains(name) && !definitions.contains(name)

  /** Whether some names have several parts. */
  lazy val hasJoined: Boolean = file.packages.nonEmpty || outside.keysIterator.exists(_.contains('.')) || ownTypes.keysIterator.exists(_.contains('.')) || ownAliases.keysIterator.exists(_.contains('.'))

  /** What a name that is imported from a type stands for: the type, as this file knows it, and the name in it. */
  def memberOf(name: String): Option[(String, String)] =
    def find(isNamed: Boolean) = file.fromTypes.flatMap { one =>
      val key = one.typeName
      val chosen = one.source.selectors.collect {
        case ImportSelector.Named(`name`) if isNamed          => name
        case ImportSelector.Renamed(from, `name`) if isNamed  => from
        case ImportSelector.All() if !isNamed && !one.source.selectors.exists { case ImportSelector.Renamed(`name`, _) | ImportSelector.Hidden(`name`) => true; case _ => false } => name
      }
      for data <- types.get(key).toList; member <- chosen if Members.isStatic(data, member) yield key -> member
    }
    if file.fromTypes.isEmpty then None else find(isNamed = true).headOption.orElse(find(isNamed = false).headOption)

  /** Reports imports from types that don't have what the import names. */
  private def checkTypeImports(): Unit =
    for one <- file.fromTypes; selector <- one.source.selectors do
      val name = selector match
        case ImportSelector.Named(name)      => Some(name)
        case ImportSelector.Renamed(name, _) => Some(name)
        case ImportSelector.Hidden(name)     => Some(name)
        case ImportSelector.All()            => None
      types.get(one.typeName) match
        case Some(data) =>
          for name <- name if !Members.isStatic(data, name) && !isJoined(s"${one.typeName}.$name") do errors.report(s"'${data.name}' has no '$name'", selector.span)
        case None => errors.report(s"'${one.names.mkString(".")}' is not a type", one.source.span)

  def typeOf(tpe: syntax.Type, typeNames: TypeNames): Type =
    for notes <- notes do noteType(tpe, typeNames, notes)
    typeIn(tpe, typeNames)

  private def noteType(tpe: syntax.Type, typeNames: TypeNames, notes: Notes): Unit = tpe match
    case syntax.Type.Named(path, _) =>
      val name = path.mkString(".")
      if notes.isMarked(name) then notes.offer(typeCandidates(name, typeNames))
      for what <- typeNames.get(name).orElse(aliases.get(name)).orElse(types.get(name)) do notes.use(what, tpe.span, Notes.Position.Path)
      if path.length > 1 then
        for outer <- types.get(path.init.mkString(".")) do notes.use(outer, Span(tpe.span.start, tpe.span.start + path.init.mkString(".").length), Notes.Position.Path)
    case _ => ()

  /** The types that could stand where the name has the marker at its end. */
  private[typed] def typeCandidates(name: String, typeNames: TypeNames): List[Notes.Candidate] =
    import Notes.{Candidate, Kind}
    val before = name.take(name.lastIndexOf('.') + 1)
    def inside(names: Iterable[(String, AnyRef)]) = names.toList.collect {
      case (name, what) if name.startsWith(before) && !name.drop(before.length).contains('.') && !name.contains('_') && !Lifting.isLifted(name) => Candidate(name.drop(before.length), Kind.Type, "", Some(what))
    }
    val basic = if before.nonEmpty then Nil else basicTypes.keys.toList.map(Candidate(_, Kind.Type, "")) ++ file.packages.keys.map(Candidate(_, Kind.Package, ""))
    inside(typeNames) ++ inside(types) ++ inside(aliases) ++ basic

  /** The names of all methods of extensions that this file can use. */
  private[typed] def extensionNames: List[String] = visibleExtensions.flatMap(_.keys).distinct

  /** The packages that this file knows by a name. */
  private[typed] def packageNames: List[String] = file.packages.keys.toList

  private def typeIn(tpe: syntax.Type, typeNames: TypeNames): Type = tpe match
    case syntax.Type.Named(path, args) if path.length > 1 && isJoined(path.mkString(".")) => typeOf(syntax.Type.Named(List(path.mkString(".")), args)(using tpe.span), typeNames)
    case syntax.Type.Named(List(name), args) if typeNames.contains(name) =>
      if args.nonEmpty then errors.report(s"'$name' takes no type arguments", tpe.span)
      Type.Param(typeNames(name))
    case syntax.Type.Named(List("_Same"), List(element)) if isLibrary =>
      Type.Same(Type.Param(DataType.Collection.extender), typeOf(element, typeNames))
    case syntax.Type.Named(List("_SameText"), List(element)) if isLibrary => Type.Same(Type.String, typeOf(element, typeNames))
    case syntax.Type.Named(List("_ToMap"), List(element)) if isLibrary =>
      Type.Same(Type.Data(DataType.Map, List(Type.Unit, Type.Unit)), typeOf(element, typeNames))
    case syntax.Type.Named(List("_ToSortedMap"), List(element)) if isLibrary =>
      Type.Same(Type.Data(DataType.SortedMap, List(Type.Unit, Type.Unit)), typeOf(element, typeNames))
    case syntax.Type.Named(List(name), args) if aliases.contains(name) =>
      val typeArgs = args.map(typeOf(_, typeNames))
      meaningOf(aliases(name)) match
        case Some((params, _)) if params.length != args.length =>
          errors.report(s"'$name' takes ${Bodies.count(params.length, "type argument")}, not ${args.length}", tpe.span)
          Type.Unknown
        case Some((params, meaning)) =>
          val replacements = params.zip(typeArgs).toMap
          checkRequirements(params, typeArgs, replacements, tpe.span)
          val result = meaning.replace(replacements)
          if params.nonEmpty then checkAllKeys(result, tpe.span)
          result
        case None =>
          errors.report(s"'$name' stands for itself", tpe.span)
          Type.Unknown
    case syntax.Type.Named(List(name), args) if types.contains(name) =>
      val data = types(name)
      val typeArgs = args.map(typeOf(_, typeNames))
      if args.length == data.typeParams.length then
        checkKeys(data, typeArgs, tpe.span)
        checkRequirements(data.typeParams, typeArgs, data.typeParams.zip(typeArgs).toMap, tpe.span)
        Type.Data(data, typeArgs)
      else
        errors.report(s"'$name' takes ${Bodies.count(data.typeParams.length, "type argument")}, not ${args.length}", tpe.span)
        Type.Unknown
    case syntax.Type.Named(path, args) =>
      val name = path.mkString(".")
      basicTypes.get(name) match
        case Some(basic) =>
          if args.nonEmpty then errors.report(s"'$name' takes no type arguments", tpe.span)
          basic
        case None =>
          val help = if name == "Boolean" then ", but 'Bool' for true and false" else ""
          undefined(if isPackage(path.head) then name else path.head, s"there is no type '$name'$help", tpe.span)
          Type.Unknown
    case syntax.Type.Tuple(elements) if elements.length > DataType.largestTuple =>
      errors.report(s"a tuple can't have more than ${DataType.largestTuple} values", tpe.span)
      Type.Unknown
    case syntax.Type.Tuple(elements) => Type.tuple(elements.map(typeOf(_, typeNames)))
    case syntax.Type.Function(params, result) =>
      Type.Function(params.map(typeOf(_, typeNames)), typeOf(result, typeNames))
    case syntax.Type.Optional(value) => Type.option(typeOf(value, typeNames))

  /** What an alias stands for. Empty while something is finding that out. */
  private def meaningOf(alias: Alias): Option[(List[TypeParam], Type)] =
    if !alias.isStarted then
      alias.isStarted = true
      alias.meaning = Some(alias.typer.read(alias.source))
    alias.meaning

  private def read(source: Definition.Alias): (List[TypeParam], Type) =
    val params = openTypeParams(source.typeParams)
    for param <- source.typeParams if param.variance != Variance.Exact do
      errors.report("a type parameter of an alias takes no 'in' or 'out', because the type behind it has them", param.span)
    val names = namesOf(params)
    require(source.typeParams, names)
    (params, typeOf(source.tpe, names))

  /** Whether a name stands for a type, but not for one whose values it can create. */
  def isAlias(name: String): Boolean = aliases.contains(name)

  private def checkAllKeys(tpe: Type, span: Span): Unit = tpe.known match
    case Type.Data(data, args) =>
      checkKeys(data, args, span)
      args.foreach(checkAllKeys(_, span))
    case Type.Function(params, result) => (result :: params).foreach(checkAllKeys(_, span))
    case _                             => ()

  /** Reports later if the keys of a map or the elements of a set can't be told apart by their content, or have no order. */
  def checkKeys(data: DataType, args: List[Type], span: Span): Unit =
    if !isLibrary then
      for parent <- Members.ancestors(Type.Data(data, args)) do
        if parent.definition eq DataType.Keyed then whenKnown(checkKey(parent.args.head, span))
        else if parent.definition eq DataType.Sorted then
          whenKnown {
            val key = parent.args.head
            if key.known != Type.Unknown && !bodies.isOrdered(key) then
              errors.report(s"${key.show} can't be what a ${data.name} is sorted by, because it doesn't extend Ordered[${key.show}]", span)
          }

  def checkKey(tpe: Type, span: Span): Unit =
    for reason <- keyProblem(tpe) do errors.report(s"${tpe.show} can't be the key of a map or an element of a set, because $reason", span)

  def canBeKey(tpe: Type): Boolean = keyProblem(tpe).isEmpty

  private def keyProblem(tpe: Type): Option[String] =
    def problem(tpe: Type): Option[String] = tpe.known match
      case _: Type.Function => Some("functions can't be compared")
      case Type.Data(data, _) if data.isChangeable => Some(s"the content of ${tpe.show} can change")
      case found: Type.Data if !found.definition.isLibrary && Members.equality(found).isDefined => Some(s"${tpe.show} has its own '=='")
      case Type.Data(data, args) if data.isLibrary => args.flatMap(problem).headOption
      case _ => None
    problem(tpe)

/** Follows `extends`, also in a circle. */
private object Reach:
  def from(data: DataType): Set[DataType] =
    val found = mutable.Set.empty[DataType]
    def visit(one: DataType): Unit =
      for parent <- one.parents if found.add(parent.definition) do visit(parent.definition)
    visit(data)
    found.toSet
