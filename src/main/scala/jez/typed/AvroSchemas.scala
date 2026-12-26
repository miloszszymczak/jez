package jez.typed

import scala.collection.mutable

/** Makes the Avro schema of a type. Values go to Avro and back as the JSON that `JsonCode` makes, so a schema also says
  * what Avro has no word for: `tag` and `case` for the cases of an enum, and `tuple`. Other programs ignore these.
  */
private[jez] object AvroSchemas:
  import JsonCode.{elementOf, entryOf, hasOnlyNames, hasOwnText, isCollection, isJson, isOption, quoted}

  /** The package with the format. The compiler only knows what it needs of a type. */
  val packageName: String = "avro"

  /** The schema of a type, or of a row with these columns. */
  def of(tpe: Type, columns: List[(String, Type)] = Nil): String =
    val made = Schemas()
    if columns.isEmpty then made.schema(tpe, None) else made.row(columns)

  private type Digits = Option[(Int, Int)]

  private def logical(name: String): Option[String] = name match
    case "Date"     => Some("""{"type":"int","logicalType":"date"}""")
    case "Time"     => Some("""{"type":"long","logicalType":"time-micros"}""")
    case "Instant"  => Some("""{"type":"long","logicalType":"timestamp-micros"}""")
    case "DateTime" => Some("""{"type":"long","logicalType":"local-timestamp-micros"}""")
    case _          => None

  private final class Schemas:
    /** What was written once is only named afterwards. */
    private val written = mutable.Map.empty[(Type, Int), String]

    def row(columns: List[(String, Type)]): String =
      val name = free("Row")
      written((Type.Unit, 0)) = name
      record(name, columns.map((name, tpe) => field(Naming(name), tpe, None)))

    def schema(tpe: Type, digits: Digits): String = tpe.known match
      case Type.String | Type.Char               => "\"string\""
      case Type.Bool                          => "\"boolean\""
      case whole: Type.Whole                     => if whole.calculatesAs == Type.Int then "\"int\"" else "\"long\""
      case Type.Float | Type.Half                => "\"float\""
      case Type.Double                           => "\"double\""
      case tpe if tpe == Type.bytes              => "\"bytes\""
      case tpe if tpe.isExact =>
        val (precision, scale) = digits.getOrElse((38, 0))
        s"""{"type":"bytes","logicalType":"decimal","precision":$precision,"scale":$scale}"""
      case Type.Data(DataType.Option, List(inner)) =>
        val one = schema(inner, digits)
        if one.startsWith("[") then s"""["null",${one.drop(1)}""" else s"""["null",$one]"""
      case data: Type.Data if hasOwnText(data) => logical(data.definition.name).getOrElse("\"string\"")
      case data: Type.Data if data.definition.isTuple =>
        named(data, 0, "Tuple") { name =>
          record(name, data.args.zipWithIndex.map((tpe, index) => field(Naming(s"value${index + 1}"), tpe, digits)), ""","tuple":true""")
        }
      case data: Type.Data if isCollection(data) =>
        entryOf(data) match
          case Some((_, value)) => s"""{"type":"map","values":${schema(value, digits)}}"""
          case None             => s"""{"type":"array","items":${schema(elementOf(data), digits)}}"""
      case data: Type.Data =>
        val definition = data.definition
        if definition.isRecord then named(data, 0, data.show)(record(_, fields(definition.cases.head, data)))
        else if hasOnlyNames(definition) then
          named(data, 0, data.show)(name => s"""{"type":"enum","name":"$name","symbols":${definition.cases.map(one => quoted(one.naming.name)).mkString("[", ",", "]")}}""")
        else
          definition.cases.map { one =>
            named(data, one.index + 1, one.naming.name) { name =>
              val label = if name == one.naming.name then "" else s""","case":${quoted(one.naming.name)}"""
              record(name, fields(one, data), s""","tag":${quoted(definition.tag)}$label${aliases(one.naming)}""")
            }
          }.mkString("[", ",", "]")
      case Type.Unknown => "\"null\"" // An error is known already.
      case other => throw IllegalArgumentException(s"$other has no form in Avro")

    /** Each case of an enum is a type of its own, so `index` tells them apart. */
    private def named(data: Type, index: Int, wanted: String)(make: String => String): String =
      written.get((data, index)) match
        case Some(name) => quoted(name)
        case None =>
          val name = free(wanted.map(c => if c < 128 && c.isLetterOrDigit then c else '_').mkString.replaceAll("_+$", ""))
          written((data, index)) = name
          make(name)

    private def free(wanted: String): String =
      (wanted +: LazyList.from(2).map(i => s"$wanted$i")).find(name => !written.values.exists(_ == name)).get

    private def fields(dataCase: DataCase, data: Type.Data): List[String] =
      for (one, tpe) <- dataCase.parameters.zip(dataCase.fieldTypes(data.args)) if !one.naming.isSkipped yield field(one.naming, tpe, one.naming.digits, one.default)

    private def record(name: String, fields: List[String], more: String = ""): String =
      s"""{"type":"record","name":"$name"$more,"fields":${fields.mkString("[", ",", "]")}}"""

    private def field(naming: Naming, tpe: Type, digits: Digits, default: Option[Expr] = None): String =
      val value = if isOption(tpe) then if default.forall(literal(_).contains("null")) then Some("null") else None else default.flatMap(literal)
      s"""{"name":${quoted(naming.name)}${aliases(naming)},"type":${schema(tpe, digits)}${value.fold("")(value => s""","default":$value""")}}"""

    private def aliases(naming: Naming): String =
      if naming.aliases.isEmpty then "" else naming.aliases.map(quoted).mkString(""","aliases":[""", ",", "]")

  /** A default value that a schema can have too. Others only exist in the program. */
  private def literal(value: Expr): Option[String] = value match
    case Expr.WholeNumber(number, tpe) if tpe.known.holdsWhole => Some(number.toString)
    case Expr.DecimalNumber(number, _) if !number.isNaN && !number.isInfinite     => Some(number.toString)
    case Expr.Bool(value)                                                        => Some(value.toString)
    case Expr.Text(text)                                                         => Some(quoted(text))
    case Expr.Create(one, _, Nil, _) if one eq DataType.Option.cases.last        => Some("null")
    case Expr.Create(one, _, Nil, _) if hasOnlyNames(one.definition)             => Some(quoted(one.naming.name))
    case Expr.FromArray(Expr.MakeArray(_, Nil), tpe) =>
      tpe.known match
        case data: Type.Data if isCollection(data) => Some(if entryOf(data).isDefined then "{}" else "[]")
        case _                                     => None
    case _ => None

  /** The message for a type that can't be written in Avro or read from it. */
  def message(tpe: Type, reads: Boolean): Option[String] =
    problem(tpe, reads, None).map(reason => s"${tpe.show} can't be ${if reads then "read from" else "turned into"} Avro, because $reason")

  /** The same for the columns of a row. */
  def columnMessage(columns: List[(String, Type)]): Option[String] =
    columns.flatMap { (name, tpe) =>
      if !isName(name) then Some(s"the column '$name' has a name that Avro doesn't allow. It can have letters from A to Z, digits and '_'")
      else problem(tpe, reads = false, Some(s"the column '$name'"))
        .map(reason => s"the rows can't be turned into Avro, because $reason")
    }.headOption

  private def isName(name: String): Boolean = name.matches("[A-Za-z_][A-Za-z0-9_]*")

  private def problem(tpe: Type, reads: Boolean, place: Option[String]): Option[String] =
    JsonCode.problem(tpe, reads, "Avro", place.getOrElse("")).orElse(own(tpe, place.getOrElse("")))

  /** What JSON allows, but not Avro. */
  private def own(tpe: Type, place: String): Option[String] =
    val seen = mutable.Set.empty[Type]
    def it(path: String) = if path.isEmpty then "it" else path

    def look(tpe: Type, path: String, digits: Digits, isOptional: Boolean): Option[String] = tpe.known match
      case tpe if tpe.isExact =>
        Option.when(digits.isEmpty) {
          val where = if path.startsWith("the field") then "Write '@decimal(38, 2)' before the field" else "Use a record whose field has '@decimal(38, 2)'"
          s"${it(path)} is a Decimal, and Avro has to know its digits. $where, with how many there are in all and behind the point"
        }
      case Type.ULong => Some(s"${it(path)} is a ULong, and the numbers of Avro end at the largest Long. Use a Long, or a Decimal with '@decimal(20, 0)'")
      case data: Type.Data if isJson(data) => Some(s"${it(path)} is a Json, which can have any form. Use a type of your own")
      case Type.Data(DataType.Option, List(inner)) =>
        if isOptional then Some(s"${it(path)} is optional twice, and Avro only has one null") else look(inner, path, digits, isOptional = true)
      case data: Type.Data if hasOwnText(data) || data == Type.bytes => None
      case data: Type.Data if data.definition.isTuple                => data.args.flatMap(look(_, path, digits, isOptional = false)).headOption
      case data: Type.Data if isCollection(data)                     => look(entryOf(data).fold(elementOf(data))(_._2), path, digits, isOptional = false)
      case data: Type.Data if !seen.add(data)                        => None
      case data: Type.Data =>
        val definition = data.definition
        def rule(what: String, name: String) =
          Option.when(!isName(name))(s"$what has the name '$name', which Avro doesn't allow. It can have letters from A to Z, digits and '_'")
        val ofType = rule("the type", definition.name)
        val ofCases = if definition.isEnum then definition.cases.flatMap(one => rule(s"the case '${one.name}' of ${definition.name}", one.naming.name)) else Nil
        val ofFields =
          for one <- definition.cases; (field, tpe) <- one.parameters.zip(one.fieldTypes(data.args)) if !field.naming.isSkipped yield
            val what = s"the field '${field.name}' of ${one.name}"
            (field.naming.name :: field.naming.aliases).flatMap(rule(what, _)).headOption.orElse(look(tpe, what, field.naming.digits, isOptional = false))
        (ofType ++ ofCases ++ ofFields.flatten).headOption
      case _ => None

    look(tpe, place, None, isOptional = false)
