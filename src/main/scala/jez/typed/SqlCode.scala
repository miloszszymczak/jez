package jez.typed

import scala.collection.mutable

import jez.syntax.Span

/** Makes the code that reads the rows of a database into values, and that turns values into those of a query. The rest is
  * in `sql.jez`, and what reads the bytes in `postgres.c`. All types here are complete, without type parameters.
  *
  * A row has a list of fields, whatever its type is: those of a record, those of all parts of a tuple, or only one. The
  * database finds the column for each of them once. After that, only their numbers count.
  */
final class SqlCode(json: JsonCode):
  import JsonCode.{ifPresent, none, some}
  import SqlCode.*

  /** A line for each field, as `_choose` in `postgres.jez` reads it. */
  def fields(tpe: Type): Expr = Expr.Text(shapeOf(tpe).fields.map(_.line).mkString("\n"))

  /** Reads the row where the reader is. The result is `None` after a mistake, which the reader remembers. */
  def read(tpe: Type, rows: Expr): Expr = readShape(shapeOf(tpe), 0, rows)

  private def readShape(shape: Shape, start: Int, rows: Expr): Expr = shape match
    case Shape.Leaf(field) => readField(field, number(start), rows)
    case Shape.Group(data, isOptional, parts) =>
      val dataCase = data.definition.cases.head
      val starts = parts.scanLeft(start)(_ + _._2.fields.length)
      val read = mutable.ListBuffer.empty[Statement]
      val values = parts.zip(starts).map { case ((parameter, part), place) =>
        val variable = Variable("part", Type.option(part.tpe), mutable = false)
        val value = readShape(part, place, rows)
        val hasDefault = part match
          case Shape.Leaf(field) => field.parameter.exists(_.hasDefault)
          case _                 => false
        val chosen = if !hasDefault then value else Expr.If(call("_sql_has", rows, number(place)), value, some(Expr.Default(parameter, dataCase, data.args)))
        read += Statement.Define(variable, chosen)
        (parameter, Expr.Read(variable), part.tpe)
      }
      val made = Expr.Block(read.toList, complete(data, dataCase, values, Nil))
      if !isOptional then made
      else
        val present = ifPresent(made, data)(found => some(some(found)))(none(shape.tpe))
        Expr.If(call("_sql_are_null", rows, number(start), number(starts.last)), some(none(data)), present)

  /** Creates the data if all parts of it are there. */
  private def complete(data: Type.Data, dataCase: DataCase, rest: List[(Parameter, Expr, Type)], args: List[Argument]): Expr = rest match
    case Nil                              => some(Expr.Create(dataCase, data.args, args.reverse))
    case (parameter, value, tpe) :: others => ifPresent(value, tpe)(found => complete(data, dataCase, others, Argument(parameter, found) :: args))(none(data))

  private def readField(field: Field, place: Expr, rows: Expr): Expr =
    if !isOption(field.tpe) then readValue(field, field.tpe, place, rows)
    else
      val inner = field.tpe.known.asInstanceOf[Type.Data].args.head
      Expr.If(call("_sql_is_null", rows, place), some(none(inner)), ifPresent(readValue(field, inner, place, rows), inner)(found => some(some(found)))(none(field.tpe)))

  private def readValue(field: Field, tpe: Type, place: Expr, rows: Expr): Expr =
    if !field.isArray then readOne(field.kind, tpe, place, rows)
    else
      val data = tpe.known.asInstanceOf[Type.Data]
      val element = JsonCode.elementOf(data)
      val items = Variable("items", Type.array(element), mutable = true)
      val inner = if isOption(element) then element.known.asInstanceOf[Type.Data].args.head else element
      val item = readOne(field.kind, inner, number(-1), rows)
      val one =
        if isOption(element) then Expr.If(call("_sql_is_null", rows, number(-1)), some(none(inner)), ifPresent(item, inner)(found => some(some(found)))(none(element)))
        else item
      val loop = Expr.While(call("_sql_next_item", rows), ifPresent(one, element)(found => Expr.Collect(items, found))(Expr.UnitValue))()
      val all = Variable("all", Type.array(element), mutable = false)
      val made = Expr.If(call("_sql_is_right", rows), some(json.madeFrom(data, Expr.Read(all))), none(tpe))
      Expr.Block(List(Statement.Define(all, Expr.Collected(items, element, Some(call("_sql_items", rows, place)), loop))), made)

  private def readOne(kind: Char, tpe: Type, place: Expr, rows: Expr): Expr = kind match
    case 'e' =>
      val text = Variable("text", Type.String, mutable = false)
      val data = tpe.known.asInstanceOf[Type.Data]
      val unknown = Expr.Block(List(Statement.Run(call("_unknownCase", rows, place, Expr.Text(JsonCode.expectedNames(data)), Expr.Read(text)))), none(data))
      val branches = data.definition.cases.map { one =>
        val names = (one.naming.name :: one.naming.aliases).map(name => Pattern.Is(Expr.Text(name)))
        Branch(JsonCode.oneOf(names), None, some(Expr.Create(one, data.args, Nil)))
      }
      Expr.Block(List(Statement.Define(text, call("_sql_text", rows, place))), Expr.Match(Expr.Read(text), branches :+ Branch(Pattern.Anything, None, unknown)))
    case 'j' => callOf("_sqlJson", List(tpe), rows, place)
    case 'w' =>
      val whole = tpe.known.asInstanceOf[Type.Whole]
      some(Expr.Convert(call("_sql_whole", rows, place, number(whole.signedBits)), whole)(nowhere))
    case 'r' => some(call("_sql_real", rows, place))
    case 'f' => some(Expr.Convert(call("_sql_real", rows, place), Type.Float)(nowhere))
    case 'b' => some(call("_sql_flag", rows, place))
    case 's' => some(call("_sql_text", rows, place))
    case 'y' => some(call("_sqlBytes", rows, place))
    case 'x' => some(call("_sqlExact", rows, place))
    case _   => some(call(s"_sql${tpe.known.show}", rows, place))

  def table(tpe: Type): Expr = Expr.Text(tableOf(tpe.known.asInstanceOf[Type.Data].definition))

  /** The values of all columns of a row. */
  def values(tpe: Type, row: Expr): Expr = Expr.MakeArray(call("_emptyValue").tpe, valuesOf(shapeOf(tpe), row))

  private def valuesOf(shape: Shape, value: Expr): List[Expr] = shape match
    case Shape.Group(data, false, parts) =>
      val dataCase = data.definition.cases.head
      parts.flatMap((parameter, part) => valuesOf(part, Expr.Field(value, dataCase, dataCase.parameters.indexOf(parameter), part.tpe)))
    case Shape.Group(data, true, parts) =>
      // Without the record, all of its columns are empty.
      val dataCase = data.definition.cases.head
      parts.map((parameter, part) => ifPresent(value, data)(found => this.value(part.tpe, Expr.Field(found, dataCase, dataCase.parameters.indexOf(parameter), part.tpe)))(call("_emptyValue")))
    case Shape.Leaf(_) => List(this.value(shape.tpe, value))

  /** Writes a row for COPY: all fields as text, with tabs between them. */
  def write(tpe: Type, row: Expr): Expr =
    val values = valuesOf(shapeOf(tpe), row)
    val parts = values.zipWithIndex.flatMap((value, index) => List(call("_pg_put_byte", number(if index == 0 then '\n' else '\t')), call("_copyValue", value)))
    JsonCode.inOrder(parts.tail :+ call("_pg_put_byte", number('\n')))

  // Values for queries

  def value(tpe: Type, given_ : Expr): Expr = tpe.known match
    case Type.Data(DataType.Option, List(inner)) => ifPresent(given_, inner)(value(inner, _))(call("_emptyValue"))
    case known =>
      kindOf(known).get match
        case ('e', false) =>
          val data = known.asInstanceOf[Type.Data]
          Expr.Match(given_, data.definition.cases.map(one => Branch(Pattern.Fits(one, Nil), None, call("_wordsValue", Expr.Text(one.naming.name)))))
        case ('j', false) => call("_jsonValue", callOf("_jsonTextOf", List(known), given_))
        case (_, true) =>
          val element = JsonCode.elementOf(known.asInstanceOf[Type.Data])
          val items = Variable("items", call("_roomForValues").tpe, mutable = true)
          val item = Variable("item", element, mutable = false)
          val loop = Expr.ForEach(item, given_, Expr.Collect(items, value(element, Expr.Read(item))))()
          call("_manyValues", Expr.Collected(items, call("_emptyValue").tpe, None, loop))
        case ('w', _)       => call("_wholeValue", Expr.Convert(given_, Type.Long)(nowhere))
        case ('r' | 'f', _) => call("_realValue", if known == Type.Double then given_ else Expr.Convert(given_, Type.Double)(nowhere))
        case ('b', _)       => call("_flagValue", given_)
        case ('s', _)       => call("_wordsValue", given_)
        case ('y', _)       => call("_rawValue", given_)
        case ('x', _)       => call("_exactValue", given_)
        case _ =>
          val name = known.show
          call(s"_${name.head.toLower}${name.tail}Value", given_)

/** A query for `jez sql check`. There is no text if only the running program knows it. `fields` is what the rows need, and
  * `values` has a line of the same form for each value.
  */
final case class DatabaseQuery(text: Option[String], fields: String, values: List[String], span: Span)

private[jez] object SqlCode:
  private val nowhere = Span(0, 0)
  val path: List[String] = List("jez", "sql")

  /** `kind` is how `postgres.c` calls the type of a column that fits. */
  final case class Field(name: String, kind: Char, isArray: Boolean, tpe: Type, parameter: Option[Parameter]):
    def line: String =
      val flags = (if isArray then "a" else "") + (if JsonCode.isOption(tpe) then "n" else "") + (if parameter.exists(_.hasDefault) then "d" else "")
      s"$kind ${if flags.isEmpty then "-" else flags} ${tpe.show.replace(" ", "_")} $name"

  /** What a row consists of: a column, or a record or tuple with several. */
  enum Shape:
    case Leaf(field: Field)
    case Group(data: Type.Data, isOptional: Boolean, parts: List[(Parameter, Shape)])

    def tpe: Type = this match
      case Leaf(field)                => field.tpe
      case Group(data, isOptional, _) => if isOptional then Type.option(data) else data
    def fields: List[Field] = this match
      case Leaf(field)        => List(field)
      case Group(_, _, parts) => parts.flatMap(_._2.fields)

  def callOf(name: String, typeArgs: List[Type], args: Expr*): Expr =
    val function = Library.standard.function(path, name)
    Expr.Call(function, typeArgs, None, function.parameters.zip(args).map(Argument(_, _)), isExact = false)(nowhere)
  def call(name: String, args: Expr*): Expr = callOf(name, Nil, args*)
  def number(value: Int): Expr = Expr.WholeNumber(value, Type.Int)

  def isSql(tpe: Type): Boolean = isOwn(tpe, "Sql")

  private def linesOf(tpe: Type): String = shapeOf(tpe).fields.map(_.line).mkString("\n")
  private def hasParams(tpe: Type): Boolean = tpe.known match
    case Type.Unknown | _: Type.Param | _: Type.Open => true
    case Type.Data(_, args)                          => args.exists(hasParams)
    case _                                           => false

  /** What `jez sql check` has to look at in a call of the library, if it is one with a query. */
  def queryIn(function: Signature, typeArgs: List[Type], args: List[Argument], span: Span): Option[DatabaseQuery] =
    def owned(names: String*) = function.owner.exists(owner => names.contains(owner.name) && owner.origin == path.mkString("."))
    def ofTable(row: Type, table: Type) = table.known match
      case Type.Data(definition, _) if !definition.isLibrary => Some(rowsOf(row, definition))
      case _                                                 => None // This is an error elsewhere.
    def rowsOf(row: Type, table: DataType) =
      val shape = shapeOf(row)
      val names = shape.fields.map(field => s"\"${field.name}\"").mkString(", ")
      DatabaseQuery(Some(s"select $names from ${tableOf(table)}"), linesOf(row), Nil, span)
    if typeArgs.exists(tpe => problem(tpe, isRow = true).isDefined) then None
    else if owned("Database") && Set("from", "insert", "insertAll")(function.name) then
      typeArgs.headOption.filterNot(hasParams).flatMap(tpe => ofTable(tpe, tpe))
    else if owned("Into") && Set("insert", "insertAll")(function.name) && !typeArgs.exists(hasParams) then
      ofTable(typeArgs.last, typeArgs.head)
    else if owned("Database") && Set("first", "all", "one", "run", "stream")(function.name) then
      args.find(_.parameter.name == "query").map(_.value).map {
        case Expr.Call(made, _, None, List(Argument(_, Expr.Text(text)), Argument(_, values)), _) if made.name == "_sqlWith" =>
          val types = values match
            case Expr.MakeArray(_, all) => all.collect { case Expr.Builtin(Operation.SqlValue(tpe), _, _) => tpe }
            case _                      => Nil
          val fields = typeArgs.headOption.filterNot(hasParams).fold("")(linesOf)
          var count = 0
          val numbered = text.flatMap(c => if c == '\u0001' then { count += 1; s"$$$count" } else c.toString)
          if types.exists(tpe => hasParams(tpe) || problem(tpe, isRow = false).isDefined) then DatabaseQuery(None, "", Nil, span) else DatabaseQuery(Some(numbered), fields, types.map(tpe => shapeOf(tpe) match
            case Shape.Leaf(field) => field.line
            case _                 => s"j - ${tpe.show.replace(" ", "_")} "), span)
        case _ => DatabaseQuery(None, "", Nil, span)
      }
    else None
  def isOwn(tpe: Type, name: String): Boolean = tpe.known match
    case data: Type.Data => data.definition.isLibrary && data.definition.name == name && data.definition.origin == path.mkString(".")
    case _               => false

  /** A query of its parts: texts, values, and other queries in between. */
  def query(pieces: List[PrintPiece]): Expr =
    def one(part: List[PrintPiece]): Expr =
      val text = part.map {
        case PrintPiece.Characters(text) => text
        case _                           => "\u0001"
      }
      val values = part.collect { case PrintPiece.Value(value) => Expr.Builtin(Operation.SqlValue(value.tpe), List(value), call("_emptyValue").tpe) }
      call("_sqlWith", Expr.Text(text.mkString), if values.isEmpty then call("_roomForValues") else Expr.MakeArray(call("_emptyValue").tpe, values))
    val parts = mutable.ListBuffer.empty[Expr]
    val open = mutable.ListBuffer.empty[PrintPiece]
    def close(): Unit =
      if open.nonEmpty then parts += one(open.toList)
      open.clear()
    for piece <- pieces do
      piece match
        case PrintPiece.Value(value) if isSql(value.tpe) =>
          close()
          parts += value
        case other => open += other
    if parts.isEmpty then one(open.toList)
    else
      close()
      call("_sqlOf", Expr.MakeArray(parts.head.tpe, parts.toList))

  /** Which of the values would be in quotes or in a comment, where the database doesn't look for them. The texts are those
    * around the values.
    */
  def hidden(texts: List[String]): List[Int] =
    var inside = "" // what ends the place where nothing counts
    val found = mutable.ListBuffer.empty[Int]
    for (text, index) <- texts.zipWithIndex do
      var at = 0
      while at < text.length do
        if inside.nonEmpty then
          if text.startsWith(inside, at) then
            at += inside.length
            inside = ""
          else at += 1
        else if text(at) == '\'' || text(at) == '"' then
          inside = text(at).toString
          at += 1
        else if text.startsWith("--", at) then
          inside = "\n"
          at += 2
        else if text.startsWith("/*", at) then
          inside = "*/"
          at += 2
        else at += 1
      if inside.nonEmpty && index < texts.length - 1 then found += index
    found.toList

  /** `createdAt` is `created_at`, and `userID` is `user_id`. */
  def nameOf(name: String): String =
    val made = StringBuilder()
    for (c, index) <- name.zipWithIndex do
      val starts = c.isUpper && index > 0 && name(index - 1) != '_' && (!name(index - 1).isUpper || name.lift(index + 1).exists(_.isLower))
      if starts then made += '_'
      made += c.toLower
    made.toString

  def columnOf(parameter: Parameter): String =
    if parameter.naming.isGiven then parameter.naming.name else nameOf(parameter.name)

  /** The kind of a type, and whether a column has several of it. */
  def kindOf(tpe: Type): Option[(Char, Boolean)] = tpe.known match
    case Type.String            => Some('s' -> false)
    case Type.Bool              => Some('b' -> false)
    case Type.ULong             => None
    case _: Type.Whole          => Some('w' -> false)
    case Type.Double            => Some('r' -> false)
    case Type.Float             => Some('f' -> false)
    case known if known.isExact => Some('x' -> false)
    case data: Type.Data if data == Type.bytes => Some('y' -> false)
    case data: Type.Data if data.definition.isImported && times.contains(data.definition.name) && data.definition.isLibrary => Some(times(data.definition.name) -> false)
    case data: Type.Data if JsonCode.isJson(data) => Some('j' -> false)
    case data: Type.Data if JsonCode.hasOnlyNames(data.definition) => Some('e' -> false)
    case data: Type.Data if JsonCode.isCollection(data) && JsonCode.entryOf(data).isEmpty =>
      val element = JsonCode.elementOf(data)
      val inner = element.known match
        case Type.Data(DataType.Option, List(inner)) => inner
        case other                                   => other
      kindOf(inner) match
        case Some((kind, false)) if kind != 'j' => Some(kind -> true)
        case _                                  => Some('j' -> false)
    case data: Type.Data if !(data.definition eq DataType.Option) => Some('j' -> false)
    case _ => None

  private val times = Map("Date" -> 'd', "Time" -> 't', "DateTime" -> 'u', "Instant" -> 'z', "Duration" -> 'p', "Period" -> 'p')

  /** A record of the program, which has a column for each of its fields. */
  private def recordOf(tpe: Type): Option[Type.Data] = tpe.known match
    case Type.Data(DataType.Option, List(inner)) if !isNested(inner) => recordOf(inner)
    case data: Type.Data if data.definition.isRecord && !data.definition.isTuple && !data.definition.isLibrary && !JsonCode.isCollection(data) => Some(data)
    case _ => None
  private def isNested(tpe: Type) = JsonCode.isOption(tpe)

  def shapeOf(tpe: Type): Shape = tpe.known match
    case data: Type.Data if data.definition.isTuple => tupleOf(data, isOptional = false)
    case Type.Data(DataType.Option, List(inner)) if isTuple(inner) => tupleOf(inner.known.asInstanceOf[Type.Data], isOptional = true)
    case _ => recordOf(tpe) match
      case Some(data) => Shape.Group(data, isOption(tpe), fieldsOf(data).map((parameter, tpe) => parameter -> Shape.Leaf(fieldOf(columnOf(parameter), tpe, Some(parameter)))))
      case None       => Shape.Leaf(fieldOf("", tpe, None))

  private def isTuple(tpe: Type) = tpe.known match
    case data: Type.Data => data.definition.isTuple
    case _               => false
  private def isOption(tpe: Type) = JsonCode.isOption(tpe)
  private def tupleOf(data: Type.Data, isOptional: Boolean) = Shape.Group(data, isOptional, data.definition.cases.head.parameters.zip(data.args.map(shapeOf)))

  /** What the table for a record is called, in quotes. */
  def tableOf(data: DataType): String =
    data.table.fold(List(nameOf(data.name)))(_.split('.').toList).map(name => s"\"${name.replace("\"", "\"\"")}\"").mkString(".")

  /** The type of a value, as PostgreSQL calls it. */
  def typeName(tpe: Type): Option[String] = tpe.known match
    case Type.Data(DataType.Option, List(inner)) => typeName(inner)
    case known => kindOf(known).map { (kind, isArray) =>
        val one = kind match
          case 'w' =>
            val element = if isArray then JsonCode.elementOf(known.asInstanceOf[Type.Data]).known else known
            val whole = (element match
              case Type.Data(DataType.Option, List(inner)) => inner.known
              case other                                   => other
            ).asInstanceOf[Type.Whole]
            if whole.signedBits > 32 || whole == Type.UInt then "int8" else if whole.signedBits > 16 || whole == Type.UShort then "int4" else "int2"
          case 'r' => "float8"
          case 'f' => "float4"
          case 'b' => "bool"
          case 'y' => "bytea"
          case 'x' => "numeric"
          case 'd' => "date"
          case 't' => "time"
          case 'u' => "timestamp"
          case 'z' => "timestamptz"
          case 'p' => "interval"
          case 'j' => "jsonb"
          case _   => "text"
        if isArray then s"$one[]" else one
      }

  def fieldsOf(data: Type.Data): List[(Parameter, Type)] =
    val dataCase = data.definition.cases.head
    dataCase.parameters.zip(dataCase.fieldTypes(data.args)).filterNot(_._1.naming.isSkipped)

  private def fieldOf(name: String, tpe: Type, parameter: Option[Parameter]): Field =
    val inner = tpe.known match
      case Type.Data(DataType.Option, List(inner)) => inner
      case other                                   => other
    val (kind, isArray) = kindOf(inner).orElse(Option.when(inner.known == Type.Unknown)('s' -> false)).getOrElse(throw IllegalArgumentException(s"$tpe has no form in SQL"))
    Field(name, kind, isArray, tpe, parameter)

  /** What a type parameter requires, if it is for rows (true) or for values of a query. */
  def needs(requirement: DataType): Option[Boolean] =
    if isTable(requirement) then Some(true)
    else if !requirement.isLibrary || requirement.origin != path.mkString(".") then None
    else if requirement.name == "_SqlValue" then Some(false)
    else Option.when(requirement.name == "_SqlRow")(true)

  /** Whether it is for records with a table of their own. */
  private def isTable(requirement: DataType) = requirement.isLibrary && requirement.origin == path.mkString(".") && requirement.name == "_SqlTable"

  def message(requirement: DataType, tpe: Type): Option[String] = tpe.known match
    case Type.Unknown | _: Type.Param | _: Type.Open => None
    case known if isTable(requirement) && (isOption(known) || recordOf(known).isEmpty) => Some(s"${tpe.show} has no table. Use a record with a field for each column")
    case _ => needs(requirement).flatMap(isRow => problem(tpe, isRow))

  /** Says why a type can't be a row, or a value of a query. */
  def problem(tpe: Type, isRow: Boolean): Option[String] =
    def ofValue(tpe: Type, what: String): Option[String] = tpe.known match
      case Type.Unknown | _: Type.Param | _: Type.Open => None
      case Type.Data(DataType.Option, List(inner)) =>
        if isNested(inner) then Some(s"$what can't be ${tpe.show}, because a database has only one kind of null") else ofValue(inner, what)
      case Type.ULong | Type.Half | Type.Char => Some(s"$what can't be ${article(tpe)}, because databases have no type for it. ${instead(tpe.known)}")
      case data: Type.Data if data.definition.isLibrary && data.definition.name == "Zoned" => Some(s"$what can't be a Zoned, because databases don't keep the zone. Use '.instant'")
      case data: Type.Data if isSql(data) => Some(s"$what can't be a Sql")
      case known =>
        kindOf(known) match
          case None => Some(s"$what can't be ${article(tpe)}")
          case Some(('j', _)) if JsonCode.problem(known, isRow).isDefined => JsonCode.problem(known, isRow).map(reason => s"$what is JSON in a database, but $reason")
          case _ => None
    def ofPart(tpe: Type): Option[String] = recordOf(tpe) match
      case Some(data) => fieldsOf(data).flatMap((field, tpe) => ofValue(tpe, s"the field '${field.name}' of ${data.definition.name}")).headOption
      case None       => ofValue(tpe, "a column")
    def ofRow(tpe: Type): Option[String] = tpe.known match
      case data: Type.Data if data.definition.isTuple => data.args.flatMap(ofRow).headOption
      case Type.Data(DataType.Option, List(inner)) if isTuple(inner) => ofRow(inner)
      case other => ofPart(other)
    if isRow then ofRow(tpe) else ofValue(tpe, "a value of a query")

  private def instead(tpe: Type): String = tpe match
    case Type.ULong => "Use a Long or a Decimal"
    case Type.Half  => "Use a Float"
    case _          => "Use a String"

  private def article(tpe: Type): String = JsonCode.article(tpe)
