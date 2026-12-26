package jez.typed

import jez.typed.Notes.{Candidate, Kind}

/** Finds the names that could stand at some place, for an editor. */
private final class Completions(
    bodies: Bodies,
    typer: Typer,
    types: Map[String, DataType],
    functions: Map[String, Signature],
    values: Map[String, FileValue],
    extensions: String => List[List[Signature]]
):

  private def isName(name: String): Boolean = name.nonEmpty && (name.head.isLetter || name.head == '_') && !jez.syntax.Lifting.isLifted(name)
  private def isVisible(name: String): Boolean = isName(name) && !name.startsWith("_")

  /** A function or a method as its definition shows it. */
  private def of(function: Signature, kind: Kind): Candidate = Candidate(function.name, kind, Descriptions.function(function, isShort = true), Some(function))

  /** What can stand behind the dot after a value. */
  def members(tpe: Type, scope: Scope): List[Candidate] =
    def isInside(definition: DataType) = scope.owner.contains(definition)
    def inData(data: Type.Data): List[Candidate] =
      val Type.Data(definition, args) = data
      val replaced = definition.typeParams.zip(args).toMap
      val recordFields = if !definition.isRecord || definition.isObject || definition.isTuple then Nil else definition.cases.head.parameters.zip(definition.cases.head.fieldTypes(args)).map { (field, tpe) =>
        Candidate(field.name, Kind.Field, tpe.show, Some(field.variable))
      }
      val objectFields = definition.fields.filter(field => isInside(definition) || field.access == Access.Public)
        .map(field => Candidate(field.name, Kind.Field, field.tpe.fold("")(_.replace(replaced).show), Some(field)))
      val inObject = if !definition.isObject then Nil else valuesOf(definition, scope)
      val names = (definition.methods.keys ++ Members.ancestors(data).flatMap(_.definition.methods.keys)).toList.distinct
      val methods = names.flatMap(Members.method(data, _)).filter(one => !one.signature.isPrivate || isInside(definition)).map { one =>
        Candidate(one.signature.name, Kind.Method, Members.show(one), Some(one.signature))
      }
      val operations = (definition match
        case DataType.Dataset        => Datasets.operations
        case DataType.Grouped        => Set("agg", "toMap")
        case DataType.ChunkedDataset => Datasets.chunkedOperations + "sorted"
        case DataType.ChunkedGroups  => Set("agg")
        case _                       => SqlQueries.operationsOf(definition)
      ).toList.map(Candidate(_, Kind.Method, ""))
      val copy = Option.when(definition.isRecord && !definition.isObject && !definition.isLibrary)(Candidate("copy", Kind.Method, s"fn copy(...): ${data.show}"))
      (operations ++ recordFields ++ objectFields ++ inObject ++ methods ++ copy).filter(one => !bodies.isHidden(definition, one.name))
    val own = Members.dataOf(tpe).toList.flatMap(inData) ++ bodies.methodsOf(tpe).toList.flatMap(data => inData(data.self))
    val conversions =
      if tpe.isNumeric then (Bodies.conversions.toList.map((name, to) => Candidate(name, Kind.Method, to.show)) :+ Candidate("toDecimal", Kind.Method, "Decimal")).filter(_.detail != tpe.show)
      else if tpe.known == Type.Char then List(Candidate("toInt", Kind.Method, "Int"))
      else if tpe.known == Type.String then List(Candidate("size", Kind.Method, "Int"))
      else Nil
    val added = for
      name <- typer.extensionNames if isVisible(name)
      method <- extensions(name).flatten.find(one => bodies.extensionOf(one).exists(bodies.fits(_, tpe, strictly = false)))
    yield of(method, Kind.Method)
    val fromTraits = for
      one <- types.values.toList if one.isTrait && one.added.nonEmpty
      found <- Members.as(tpe, one).toList
      method <- found.definition.methods.values if !method.isPrivate
    yield of(method, Kind.Method)
    distinct(own ++ conversions ++ added ++ fromTraits :+ Candidate("toString", Kind.Method, "String"))

  private def valuesOf(data: DataType, scope: Scope): List[Candidate] =
    data.values.toList.filter((_, value) => !value.isPrivate || scope.owner.contains(data)).map((name, value) => Candidate(name, Kind.Value, value.tpe.fold("")(_.show), Some(value)))

  /** What can stand behind the dot after the name of a type. */
  def static(data: DataType, scope: Scope): List[Candidate] =
    val cases = if data.isEnum then data.cases.map(ofCase) else Nil
    val inside = data.companion.values.filter(one => !one.isPrivate || scope.owner.contains(data)).map(of(_, Kind.Function))
    val all = if data.isEnum && data.cases.forall(_.params.isEmpty) then List(Candidate("values", Kind.Value, s"Vector[${data.name}]")) else Nil
    val arrays = if data eq DataType.Array then List("fill", "tabulate").map(Candidate(_, Kind.Function, "")) else Nil
    distinct(cases ++ inside ++ valuesOf(data, scope) ++ all ++ arrays)

  private def ofCase(one: DataCase): Candidate = Candidate(one.name, Kind.Case, Descriptions.fields(one), Some(one))

  /** The names that code can use. `name` is the one with the marker, which can start with a package. */
  def visible(name: String, hint: Option[Type], scope: Scope): List[Candidate] =
    val before = name.take(name.lastIndexOf('.') + 1)
    def inside[T](names: Map[String, T])(make: (String, T) => Candidate) = names.toList.collect {
      case (name, what) if name.startsWith(before) && !name.drop(before.length).contains('.') => make(name.drop(before.length), what)
    }
    val definitions = inside(functions)((name, one) => of(one, Kind.Function).copy(name = name))
      ++ inside(values)((name, one) => Candidate(name, Kind.Value, one.tpe.fold("")(_.show), Some(one)))
      ++ typer.typeCandidates(name, scope.typeNames)
    if before.nonEmpty then distinct(definitions)
    else
      val needed = hint.map(_.known).toList.collect { case Type.Data(data, _) if data.isEnum => data.cases.map(ofCase) }.flatten
      val local = scope.names.toList.collect {
        case (name, Entry.Defined(variable))     => Candidate(name, Kind.Variable, variable.tpe.show, Some(variable))
        case (name, Entry.OnDemand(variable))    => Candidate(name, Kind.Variable, variable.tpe.known match { case Type.Function(_, result) => result.show; case other => other.show }, Some(variable))
        case (_, Entry.Function(function))       => of(function, Kind.Function)
        case (name, Entry.Column(value))         => Candidate(name, Kind.Field, value.tpe.show)
        case (name, _: (Entry.Window))           => Candidate(name, Kind.Variable, "Window")
        case (name, Entry.Broken)                => Candidate(name, Kind.Variable, "")
      }
      val own = scope.self.toList.flatMap(self => members(self.tpe, scope)) ++ scope.owner.toList.flatMap(static(_, scope))
      val always = List(DataType.Option, DataType.Result).flatMap(_.cases).map(ofCase) :+ Candidate("Nil", Kind.Case, "List")
      val others = List("print" -> "fn print(value): Unit", "printch" -> "fn printch(value): Unit", "input" -> "fn input(): String+", "inject" -> "inject[T](values)").map(Candidate(_, Kind.Function, _))
      val inTests = if scope.test.isEmpty then Nil else List("check", "given", "when", "then").map(Candidate(_, Kind.Function, ""))
      val words = List("if", "else", "match", "case", "for", "while", "yield", "vl", "mt", "fn", "true", "false", "this").map(Candidate(_, Kind.Word, ""))
      distinct(local ++ needed ++ own ++ definitions ++ inTests ++ always ++ others ++ words)

  /** What can stand in a pattern for a value of this type. */
  def patterns(tpe: Type): List[Candidate] =
    val cases = Members.dataOf(tpe).toList.flatMap(data => if data.definition.isEnum then data.definition.cases else Nil).map(ofCase)
    val records = types.toList.filter((_, data) => (data.isRecord && !data.isObject || data.isEnum) && !data.isLibrary).map((name, data) => Candidate(name, Kind.Type, "", Some(data)))
    distinct(cases ++ records)

  private def distinct(all: List[Candidate]): List[Candidate] = all.filter(one => isVisible(one.name) || one.what.exists(isOwn(_, one.name))).distinctBy(_.name)

  /** A program can have names that start with '_' too. */
  private def isOwn(what: AnyRef, name: String): Boolean = isName(name) && (what match
    case function: Signature => !function.isLibrary
    case data: DataType      => !data.isLibrary
    case value: FileValue    => !value.isLibrary
    case one: DataCase       => !one.definition.isLibrary
    case _: Variable         => true
    case _                   => false
  )
