package jez.typed

import java.nio.charset.StandardCharsets.UTF_8

import scala.collection.mutable

import jez.syntax.Span

/** Makes the code that turns values into JSON and back. Records, enums and tuples get functions of their own, like those
  * that print them. The rest is in `convert.jez`. All types here are complete, without type parameters.
  *
  * What reads a value gives an optional, which is `None` after a mistake in the text. The reader remembers the mistake.
  */
final class JsonCode(keyOf: Type => String):
  import JsonCode.*

  private val writers = mutable.Map.empty[String, Signature]
  private val readers = mutable.Map.empty[String, Signature]
  private val checkers = mutable.Map.empty[String, Signature]
  private val namers = mutable.Map.empty[String, Signature]

  // Writing

  /** Writes a value. If `nulls` is true, fields that are `None` are not left out. */
  def write(tpe: Type, value: Expr, nulls: Expr): Expr = write(tpe, value, nulls, "")

  /** `place` says which field this is, for a decimal number that JSON can't hold. */
  private def write(tpe: Type, value: Expr, nulls: Expr, place: String): Expr = tpe.known match
    case Type.String                                    => call("_json_put_text", value)
    case Type.Char                                      => call("_json_put_text", textOf(value))
    case Type.Bool                                   => call("_json_put_raw", Expr.If(value, Expr.Text("true"), Expr.Text("false")))
    case Type.ULong                                     => call("_json_put_raw", textOf(value))
    case _: Type.Whole                                  => call("_json_put_whole", Expr.Convert(value, Type.Long)(nowhere))
    case Type.Double                                    => call("_writeDecimal", value, Expr.Text(place))
    case Type.Float                                     => call("_writeSingle", value, Expr.Text(place))
    case Type.Half                                      => call("_writeHalf", value, Expr.Text(place))
    case Type.Data(DataType.Option, List(inner)) =>
      ifPresent(value, inner)(found => write(inner, found, nulls, place))(raw("null"))
    case tpe if tpe == Type.bytes                       => call("_writeBytes", value)
    case exact if exact.isExact                         => call("_json_put_raw", textOf(value))
    case data: Type.Data if isJson(data)                => call("_writeJsonValue", value)
    case data: Type.Data if hasOwnText(data)            => call("_json_put_text", textOf(value))
    case data: Type.Data                                => callOwn(writer(data), value, nulls)
    case Type.Unknown                                   => Expr.Invalid // An error is known already.
    case other                                          => throw IllegalArgumentException(s"$other has no form in JSON")

  /** Writes the key of an object, with its quotes. */
  private def writeKey(tpe: Type, value: Expr, nulls: Expr): Expr =
    if tpe.holdsWhole then call("_json_put_raw", Expr.Format(List(PrintPiece.Characters("\""), PrintPiece.Value(value), PrintPiece.Characters("\""))))
    else write(tpe, value, nulls)

  private def writer(data: Type.Data): Signature = writers.getOrElseUpdate(keyOf(data), {
    val value = Variable("value", data, mutable = false)
    val nulls = Variable("nulls", Type.Bool, mutable = false)
    function(s"${keyOf(data)} to JSON", List(value, nulls), Type.Unit)(writerOf(data, Expr.Read(value), Expr.Read(nulls)))
  })

  private def writerOf(data: Type.Data, value: Expr, nulls: Expr): Expr =
    val definition = data.definition
    if definition.isTuple then
      val parts = data.args.zipWithIndex.map((tpe, index) => write(tpe, Expr.Field(value, definition.cases.head, index, tpe), nulls))
      inOrder((raw("[") :: parts.flatMap(List(raw(","), _)).drop(1)) :+ raw("]"))
    else if definition.isRecord && !isCollection(data) then
      inOrder(List(raw("{"), writeFields(definition.cases.head, data, isFirst = true, nulls)(index => tpe => Expr.Field(value, definition.cases.head, index, tpe)), raw("}")))
    else if definition.isEnum && !isCollection(data) then
      val isPlain = hasOnlyNames(definition)
      Expr.Match(value, definition.cases.map { one =>
        val fields = one.fieldTypes(data.args).map(tpe => Variable("field", tpe, mutable = false))
        val body =
          if isPlain then raw(quoted(one.naming.name))
          else
            val start = raw(s"{${quoted(definition.tag)}:${quoted(one.naming.name)}")
            inOrder(List(start, writeFields(one, data, isFirst = false, nulls)(index => _ => Expr.Read(fields(index))), raw("}")))
        Branch(Pattern.Fits(one, fields.map(Pattern.Bind(_, Pattern.Anything))), None, body)
      })
    else
      val element = elementOf(data)
      val item = Variable("item", element, mutable = false)
      val (opening, closing, body) = entryOf(data) match
        case Some((key, tpe)) =>
          val pair = element.known.asInstanceOf[Type.Data].definition.cases.head
          ("{", "}", List(writeKey(key, Expr.Field(Expr.Read(item), pair, 0, key), nulls), raw(":"), write(tpe, Expr.Field(Expr.Read(item), pair, 1, tpe), nulls)))
        case None => ("[", "]", List(write(element, Expr.Read(item), nulls)))
      inOrder(List(raw(opening), Expr.ForEach(item, value, inOrder(call("_json_put_comma") :: body))(), raw(closing)))

  /** Writes the fields of a record or a case. `isFirst` tells whether nothing stands before them. */
  private def writeFields(dataCase: DataCase, data: Type.Data, isFirst: Boolean, nulls: Expr)(read: Int => Type => Expr): Expr =
    var needsComma: Option[Boolean] = Some(!isFirst) // empty if only the running program knows
    val fields = for ((field, tpe), index) <- dataCase.parameters.zip(dataCase.fieldTypes(data.args)).zipWithIndex if !field.naming.isSkipped yield
      val key = s"${quoted(field.naming.name)}:"
      val start = needsComma match
        case Some(true)  => raw(s",$key")
        case Some(false) => raw(key)
        case None        => inOrder(List(call("_json_put_comma"), raw(key)))
      val place = s"the field '${field.name}' of ${dataCase.name}"
      val written = inOrder(List(start, write(tpe, read(index)(tpe), nulls, place)))
      tpe.known match
        case Type.Data(DataType.Option, List(inner)) =>
          if needsComma.contains(false) then needsComma = None
          // Without the field, reading would give the default value.
          val absent = if field.hasDefault then written else Expr.If(nulls, written, Expr.UnitValue)
          ifPresent(read(index)(tpe), inner)(_ => written)(absent)
        case _ =>
          needsComma = Some(true)
          written
    inOrder(fields)

  // Between a `Json` and other types

  def make(tpe: Type, value: Expr): Expr = tpe.known match
    case Type.String                                   => call("_jsonText", value)
    case Type.Bool                                  => call("_jsonBool", value)
    case Type.ULong                                    => call("_jsonUnsigned", value)
    case _: Type.Whole                                 => call("_jsonWhole", Expr.Convert(value, Type.Long)(nowhere))
    case data: Type.Data if isJson(data)               => call("_jsonItself", value)
    case other                                         => callOf("_throughText", List(other), value)

  /** Turns a `Long` that is known to fit into another type. For `ULong`, it holds the bits. */
  private def fromLong(value: Expr, whole: Type.Whole): Expr =
    if whole == Type.ULong then call("_withoutSign", value) else Expr.Convert(value, whole)(nowhere)

  /** `None` if there is no short way, or if the value doesn't fit. */
  def take(tpe: Type, json: Expr): Expr = tpe.known match
    case Type.String                                   => call("_takeText", json)
    case Type.Bool                                  => call("_takeBool", json)
    case Type.Double                                   => call("_takeDouble", json)
    case whole: Type.Whole =>
      ifPresent(call("_takeWhole", json, number(whole.signedBits)), Type.Long)(found => some(fromLong(found, whole)))(none(whole))
    case data: Type.Data if isJson(data)               => some(json)
    case Type.Data(DataType.Option, List(inner)) if !isOption(inner) =>
      Expr.If(call("_isNull", json), some(none(inner)), ifPresent(take(inner, json), inner)(found => some(some(found)))(none(tpe)))
    case other => none(other)

  def absent(tpe: Type): Expr = tpe.known match
    case Type.Data(DataType.Option, List(inner)) => some(none(inner))
    case other                                   => none(other)

  // Reading

  /** Reads a value. `reader` is a variable. */
  def read(tpe: Type, reader: Expr): Expr = tpe.known match
    case Type.String  => call("_readText", reader)
    case Type.Char    => call("_readCharacter", reader)
    case Type.Bool => call("_readBool", reader)
    case whole: Type.Whole => call(s"_read${whole.name}", reader)
    case Type.Double  => call("_readDouble", reader)
    case Type.Float   => call("_readFloat", reader)
    case Type.Half    => call("_readHalf", reader)
    case Type.Data(DataType.Option, List(inner)) =>
      val present = ifPresent(read(inner, reader), inner)(found => some(some(found)))(none(tpe))
      // With 'String++', only a missing field is None, and 'null' is Some(None).
      if isOption(inner) then present else Expr.If(call("_json_null", reader), some(none(inner)), present)
    case tpe if tpe == Type.bytes            => call("_readBytes", reader)
    case exact if exact.isExact              => call("_readExact", reader)
    case data: Type.Data if isJson(data)     => call("_readJsonValue", reader)
    case data: Type.Data if hasOwnText(data) => ifPresent(call("_readText", reader), Type.String)(parsed(data, _, reader))(none(data))
    case data: Type.Data if hasOnlyNames(data.definition) => ifPresent(call("_readText", reader), Type.String)(text => callOwn(namer(data), reader, text))(none(data))
    case Type.Data(DataType.Array, List(element)) => callOf("_readItems", List(element), reader)
    case data: Type.Data if isCollection(data) => entryOf(data) match
        case Some((key, value)) =>
          val map = Type.Data(DataType.Map, List(key, value))
          ifPresent(callOf("_readMap", List(key, value), reader), map) { found =>
            some(if data.definition eq DataType.Map then found else madeFrom(data, callOf("_entriesOf", List(key, value), found)))
          }(none(data))
        case None =>
          val element = elementOf(data)
          ifPresent(callOf("_readItems", List(element), reader), Type.array(element))(found => some(madeFrom(data, found)))(none(data))
    case data: Type.Data => callOwn(readerFor(data), reader)
    case Type.Unknown    => Expr.Invalid // An error is known already.
    case other           => throw IllegalArgumentException(s"$other can't be read from JSON")

  /** Reads the key of an object. */
  def readKey(tpe: Type, reader: Expr): Expr = tpe.known match
    case Type.String  => call("_readKeyText", reader)
    case Type.Char    => call("_readKeyCharacter", reader)
    case whole: Type.Whole =>
      ifPresent(call("_readKeyWhole", reader, number(whole.signedBits)), Type.Long)(found => some(fromLong(found, whole)))(none(whole))
    case data: Type.Data =>
      ifPresent(call("_readKeyText", reader), Type.String)(text => if hasOwnText(data) then parsed(data, text, reader) else callOwn(namer(data), reader, text))(none(data))
    case Type.Unknown => Expr.Invalid // An error is known already.
    case other => throw IllegalArgumentException(s"$other can't be a key in JSON")

  private[typed] def madeFrom(data: Type.Data, array: Expr): Expr =
    if !data.definition.isImported then Expr.FromArray(array, data)
    else
      val from = data.definition.companion("from")
      val items = Expr.FromArray(array, Type.Data(DataType.Items, List(elementOf(data))))
      Expr.Call(from, data.args, None, List(Argument(from.parameters.head, items)), isExact = false)(nowhere)

  /** Reads a type of the library that has a text of its own, such as `Date`. */
  private def parsed(data: Type.Data, text: Expr, reader: Expr): Expr =
    val parse = parserOf(data)
    val name = data.definition.name
    val input = if name == "Duration" || name == "Period" then call("_lengthText", reader, text, Expr.Bool(name == "Period")) else text
    val result = Expr.Call(parse, Nil, None, List(Argument(parse.parameters.head, input)), isExact = false)(nowhere)
    val value = Variable("value", data, mutable = false)
    val List(ok, err) = DataType.Result.cases: @unchecked
    val failed = Expr.Block(List(Statement.Run(call("_json_fail", reader, Expr.Format(List(PrintPiece.Characters(s"this is not a ${data.definition.name}: "), PrintPiece.Value(text)))))), none(data))
    Expr.Match(result, List(
      Branch(Pattern.Fits(ok, List(Pattern.Bind(value, Pattern.Anything))), None, some(Expr.Read(value))),
      Branch(Pattern.Fits(err, List(Pattern.Anything)), None, failed)
    ))

  /** Finds the case with a name, in an enum whose cases have no fields. */
  private def namer(data: Type.Data): Signature = namers.getOrElseUpdate(keyOf(data), {
    val reader = Variable("reader", stateType, mutable = false)
    val text = Variable("text", Type.String, mutable = false)
    function(s"${keyOf(data)} with a name in JSON", List(reader, text), Type.option(data)) {
      byName(data, Expr.Read(text), Expr.Read(reader), none(data))(one => some(Expr.Create(one, data.args, Nil)))
    }
  })

  private def byName(data: Type.Data, text: Expr, reader: Expr, unknownName: Expr)(body: DataCase => Expr): Expr =
    val cases = data.definition.cases
    val expected = expectedNames(data)
    val unknown = Expr.Format(List(PrintPiece.Characters(s"expected $expected, found \""), PrintPiece.Value(text), PrintPiece.Characters("\"")))
    Expr.Match(text, cases.map { one =>
      Branch(oneOf((one.naming.name :: one.naming.aliases).map(name => Pattern.Is(Expr.Text(name)))), None, body(one))
    } :+ Branch(Pattern.Anything, None, Expr.Block(List(Statement.Run(call("_json_fail", reader, unknown))), unknownName)))

  private def readerFor(data: Type.Data): Signature = readers.getOrElseUpdate(keyOf(data), {
    val definition = data.definition
    val variable = Variable("reader", stateType, mutable = false)
    val reader = Expr.Read(variable)
    function(s"${keyOf(data)} from JSON", List(variable), Type.option(data)) {
      if definition.isTuple then readTuple(data, reader)
      else if definition.isRecord then readFields(data, definition.cases.head, Nil, reader)
      else
        // The key that tells the cases apart doesn't have to come first.
        ifPresent(call("_readTag", reader, Expr.Text(definition.tag)), Type.String) { tag =>
          byName(data, tag, reader, none(data))(one => readFields(data, one, List(definition.tag), reader))
        }(none(data))
    }
  })

  private def readTuple(data: Type.Data, reader: Expr): Expr =
    val fields = data.args.map(tpe => Variable("field", Type.option(tpe), mutable = false))
    val size = number(fields.length)
    val reads = fields.zip(data.args).map { (field, tpe) =>
      Statement.Define(field, Expr.If(call("_hasItem", reader, size), read(tpe, reader), none(tpe)))
    }
    val made = create(data, data.definition.cases.head, data.definition.cases.head.parameters.zip(fields).zip(data.args).map { case ((parameter, field), tpe) => (parameter, field, tpe) }, reader)
    Expr.Block((Statement.Run(call("_json_begin", reader, number('['))) :: reads) :+ Statement.Run(call("_endItems", reader, size)), made)

  /** Reads an object with the fields of a record or a case. `others` are keys that are expected but not needed. */
  private def readFields(data: Type.Data, dataCase: DataCase, others: List[String], reader: Expr): Expr =
    val fields = fieldsOf(data, dataCase).map((parameter, tpe) => (parameter, Variable(parameter.name, Type.option(tpe), mutable = true), tpe))
    val object_ = eachField(fields.map(_._1), others, reader, call("_json_unknown", reader)) { index =>
      val (_, variable, tpe) = fields(index)
      List(ifPresent(Expr.Read(variable), tpe)(_ => call("_json_twice", reader))(Expr.UnitValue), Expr.Assign(variable, read(tpe, reader)))
    }
    val defined = fields.map((_, variable, tpe) => Statement.Define(variable, none(tpe)))
    Expr.Block(defined :+ Statement.Run(object_), create(data, dataCase, fields, reader))

  private def fieldsOf(data: Type.Data, dataCase: DataCase): List[(Parameter, Type)] =
    dataCase.parameters.zip(dataCase.fieldTypes(data.args)).filterNot(_._1.naming.isSkipped)

  /** Goes through the keys of an object. `body` is what happens at the value of the field with this index. */
  private def eachField(fields: List[Parameter], others: List[String], reader: Expr, unknown: Expr)(body: Int => List[Expr]): Expr =
    // One text has all names, each on a line of its own. `json.c` says how the number for a name is made.
    val names = fields.map(parameter => parameter.naming.name :: parameter.naming.aliases) ++ others.map(List(_))
    val sizes = names.flatten.map(_.getBytes(UTF_8).length)
    val codes = names.flatten.zip(sizes).zip(sizes.scanLeft(0)(_ + _ + 1)).map { case ((name, size), start) =>
      start * 256 + (if size >= 255 || name.exists(c => c == '"' || c == '\\') then 255 else size)
    }
    val text = Expr.Text(names.flatten.map(_ + "\n").mkString)
    val codesOf = names.zip(names.scanLeft(0)(_ + _.length)).map((own, before) => codes.slice(before, before + own.length))

    val key = Variable("key", Type.Int, mutable = true)
    val next = Variable("next", Type.Int, mutable = true)
    def branch(index: Int, body: List[Expr]): Branch =
      val follows = Expr.Assign(next, number(codesOf((index + 1) % codesOf.length).head))
      Branch(oneOf(codesOf(index).map(code => Pattern.Is(number(code)))), None, inOrder(body :+ follows))
    val branches = fields.indices.toList.map(index => branch(index, body(index))) ++ others.indices.map(index => branch(fields.length + index, List(call("_json_skip", reader))))
    val chosen = Expr.Match(Expr.Read(key), branches :+ Branch(Pattern.Anything, None, unknown))

    def nextKey = call("_json_field", reader, text, Expr.Read(next))
    val loop = Expr.While(Expr.Compare(CompareOp.NotEqual, Expr.Read(key), number(-1)), inOrder(List(chosen, Expr.Assign(key, nextKey))))()
    Expr.If(call("_json_begin", reader, number('{')), Expr.Block(List(Statement.Define(next, number(codesOf.headOption.fold(255)(_.head))), Statement.Define(key, nextKey)), loop), Expr.UnitValue)

  /** Creates the data if nothing failed and all fields that it needs are there. */
  private def create(data: Type.Data, dataCase: DataCase, fields: List[(Parameter, Variable, Type)], reader: Expr): Expr =
    def complete(rest: List[(Parameter, Variable, Type)], args: List[Argument]): Expr = rest match
      case Nil => some(Expr.Create(dataCase, data.args, args.reverse))
      case (parameter, variable, tpe) :: others =>
        val absent =
          if parameter.hasDefault then Some(Expr.Default(parameter, dataCase, data.args))
          else tpe.known match
            case Type.Data(DataType.Option, List(inner)) => Some(none(inner))
            case _                                       => None
        absent match
          case Some(value) =>
            val field = Variable(parameter.name, tpe, mutable = false)
            val chosen = ifPresent(Expr.Read(variable), tpe)(identity)(value)
            Expr.Block(List(Statement.Define(field, chosen)), complete(others, Argument(parameter, Expr.Read(field)) :: args))
          case None =>
            val missing = Expr.Block(List(Statement.Run(call("_json_missing", reader, Expr.Text(parameter.naming.name)))), none(data))
            ifPresent(Expr.Read(variable), tpe)(found => complete(others, Argument(parameter, found) :: args))(missing)
    Expr.If(call("_json_failed", reader), none(data), complete(fields, Nil))

  // Checking

  /** Goes through a value and adds all mistakes to `errors`. After one, it goes on behind the value that is wrong. */
  def check(tpe: Type, reader: Expr, errors: Expr): Expr = tpe.known match
    case Type.Data(DataType.Option, List(inner)) => Expr.If(call("_json_null", reader), Expr.UnitValue, check(inner, reader, errors))
    case other => goingOn(reader, errors)(other match
      case data: Type.Data if data != Type.bytes && !data.isExact && !isJson(data) && !hasOwnText(data) && !hasOnlyNames(data.definition) =>
        if !isCollection(data) then callOwn(checkerFor(data), reader, errors)
        else entryOf(data) match
          case Some((key, value)) => callOf("_checkMap", List(key, value), reader, errors)
          case None               => callOf("_checkItems", List(elementOf(data)), reader, errors)
      case _ => read(other, reader)
    )

  /** What goes through a value, and behind it after a mistake. */
  private def goingOn(reader: Expr, errors: Expr)(body: Expr): Expr =
    val mark = Variable("mark", Type.Long, mutable = false)
    Expr.Block(List(Statement.Define(mark, call("_json_mark", reader)), Statement.Run(body)), call("_collectAt", reader, errors, Expr.Read(mark)))

  private def checkerFor(data: Type.Data): Signature = checkers.getOrElseUpdate(keyOf(data), {
    val definition = data.definition
    val variable = Variable("reader", stateType, mutable = false)
    val list = Variable("errors", Library.standard.function(path, "_collect").parameters(1).variable.tpe, mutable = false)
    val (reader, errors) = (Expr.Read(variable), Expr.Read(list))
    function(s"${keyOf(data)} checked in JSON", List(variable, list), Type.Unit) {
      if definition.isTuple then
        val size = number(data.args.length)
        val parts = data.args.map(tpe => Expr.If(call("_hasItem", reader, size), check(tpe, reader, errors), Expr.UnitValue))
        inOrder((call("_json_begin", reader, number('[')) :: parts) :+ call("_endItems", reader, size))
      else if definition.isRecord then checkFields(data, definition.cases.head, Nil, reader, errors)
      else
        ifPresent(call("_readTag", reader, Expr.Text(definition.tag)), Type.String) { tag =>
          byName(data, tag, reader, Expr.UnitValue)(one => checkFields(data, one, List(definition.tag), reader, errors))
        }(Expr.UnitValue)
    }
  })

  private def checkFields(data: Type.Data, dataCase: DataCase, others: List[String], reader: Expr, errors: Expr): Expr =
    val fields = fieldsOf(data, dataCase).map((parameter, tpe) => (parameter, Variable(parameter.name, Type.Bool, mutable = true), tpe))
    val object_ = eachField(fields.map(_._1), others, reader, goingOn(reader, errors)(call("_json_unknown", reader))) { index =>
      val (_, isThere, tpe) = fields(index)
      List(Expr.If(Expr.Read(isThere), call("_collectTwice", reader, errors), Expr.UnitValue), Expr.Assign(isThere, Expr.Bool(true)), check(tpe, reader, errors))
    }
    val missing = for (parameter, isThere, tpe) <- fields if !parameter.hasDefault && !isOption(tpe) yield
      Expr.If(Expr.Read(isThere), Expr.UnitValue, call("_collectMissing", reader, errors, Expr.Text(parameter.naming.name)))
    val defined = fields.map((_, isThere, _) => Statement.Define(isThere, Expr.Bool(false)))
    Expr.Block(defined :+ Statement.Run(object_), Expr.If(call("_json_failed", reader), Expr.UnitValue, inOrder(missing)))

  // Small parts of code

  private def function(name: String, params: List[Variable], result: Type)(body: => Expr): Signature =
    val made = Signature(name, Place.File, Nil, Some(params.map(Parameter(_, writesDefault = false))), result, isPrivate = false, isInfix = false, isOverride = false, isFinished = true, isLibrary = true)
    made.checkBodyLater(() => body)
    made

  private def callOwn(function: Signature, args: Expr*): Expr =
    Expr.Call(function, Nil, None, function.parameters.zip(args).map(Argument(_, _)), isExact = false)(nowhere)

private[jez] object JsonCode:
  private val nowhere = Span(0, 0)
  private val stateType = Type.array(Type.Byte)
  val path: List[String] = List("jez", "json")

  def callOf(name: String, typeArgs: List[Type], args: Expr*): Expr =
    val function = Library.standard.function(path, name)
    Expr.Call(function, typeArgs, None, function.parameters.zip(args).map(Argument(_, _)), isExact = false)(nowhere)

  def call(name: String, args: Expr*): Expr = callOf(name, Nil, args*)
  private[typed] def raw(text: String): Expr = call("_json_put_raw", Expr.Text(text))
  private def number(value: Int): Expr = Expr.WholeNumber(value, Type.Int)
  private[typed] def textOf(value: Expr): Expr = Expr.Format(List(PrintPiece.Value(value)))

  private[typed] def inOrder(parts: List[Expr]): Expr = parts match
    case Nil       => Expr.UnitValue
    case List(one) => one
    case several   => Expr.Block(several.init.map(Statement.Run(_)), several.last)

  private[typed] def oneOf(patterns: List[Pattern]): Pattern = patterns match
    case List(one) => one
    case several   => Pattern.OneOf(several)

  private[typed] def some(value: Expr): Expr =
    val present = DataType.Option.cases.head
    Expr.Create(present, List(value.tpe), List(Argument(present.parameters.head, value)))

  /** `None` for an optional of this type. */
  private[typed] def none(tpe: Type): Expr = Expr.Create(DataType.Option.cases.last, List(tpe), Nil)

  private[typed] def ifPresent(value: Expr, tpe: Type)(present: Expr => Expr)(absent: Expr): Expr =
    val found = Variable("found", tpe, mutable = false)
    Expr.Match(value, List(
      Branch(Pattern.Fits(DataType.Option.cases.head, List(Pattern.Bind(found, Pattern.Anything))), None, present(Expr.Read(found))),
      Branch(Pattern.Anything, None, absent)
    ))

  private[typed] def isOption(tpe: Type): Boolean = tpe.known match
    case Type.Data(DataType.Option, _) => true
    case _                             => false

  /** The names of an enum's cases, for a message. */
  private[typed] def expectedNames(data: Type.Data): String =
    data.definition.cases.map(one => s"\"${one.naming.name}\"") match
      case List(one)                       => one
      case several if several.length <= 12 => s"${several.init.mkString(", ")} or ${several.last}"
      case _                               => s"a name of ${data.definition.name}"

  /** A text in JSON. */
  private[jez] def quoted(text: String): String =
    val escaped = text.map {
      case '"'          => "\\\""
      case '\\'         => "\\\\"
      case c if c < ' ' => f"\\u${c.toInt}%04x"
      case c            => c.toString
    }
    escaped.mkString("\"", "", "\"")

  def isJson(data: Type.Data): Boolean = isOwn(data, "Json")

  /** Whether it is the type of this package with this name. */
  def isOwn(tpe: Type, name: String): Boolean = tpe.known match
    case data: Type.Data => data.definition.isLibrary && data.definition.name == name && data.definition.origin == path.mkString(".")
    case _               => false

  /** Whether it is a type of the library that is written as a text, such as `Date`. */
  private[typed] def hasOwnText(data: Type.Data): Boolean =
    data.definition.isLibrary && (data.definition.isImported || data.isExact) && data.definition.isRecord && data.args.isEmpty
      && data.definition.companion.get("parse").exists(_.parameters.headOption.exists(_.variable.tpe.known == Type.String))

  /** The function that makes a value of its text. */
  private[typed] def parserOf(data: Type.Data): Signature = data.definition.companion.getOrElse("_parse", data.definition.companion("parse"))

  private[typed] def hasOnlyNames(definition: DataType): Boolean =
    definition.isEnum && !(definition eq DataType.Option) && definition.cases.forall(_.params.isEmpty)

  private[typed] def isCollection(data: Type.Data): Boolean = (data.definition eq DataType.Array) || data.definition.isCollection

  private[typed] def elementOf(data: Type.Data): Type = data match
    case Type.Data(DataType.Array, List(element)) => element
    case _                                        => Members.as(data, DataType.Collection).get.args.head

  /** The types of the keys and the values, for a collection that is an object in JSON. */
  private[typed] def entryOf(data: Type.Data): Option[(Type, Type)] =
    val isMap = List(DataType.Map, DataType.MtMap, DataType.SortedMap).exists(_ eq data.definition)
      || data.definition.isImported && Set("OrderedMap", "BiMap", "Counter")(data.definition.name)
    if !isMap then None
    else elementOf(data).known match
      case Type.Data(_, List(key, value)) => Some((key, value))
      case _                              => None

  /** What a type parameter requires if values of the type are turned into JSON or read from it. */
  def needs(requirement: DataType): Option[Boolean] =
    if isForAvro(requirement) then Some(requirement.name == "_AvroReadable")
    else if SqlCode.needs(requirement).isDefined then SqlCode.needs(requirement)
    else if !requirement.isLibrary || requirement.origin != path.mkString(".") then None
    else if requirement.name == "_Written" then Some(false)
    else Option.when(requirement.name == "_Readable")(true)

  private def isForAvro(requirement: DataType): Boolean =
    requirement.isLibrary && requirement.origin == AvroSchemas.path.mkString(".") && Set("_AvroWritten", "_AvroReadable")(requirement.name)

  /** The message for a type that can't be what `requirement` says, if there is a problem. */
  def message(requirement: DataType, tpe: Type): Option[String] =
    if isForAvro(requirement) then AvroSchemas.message(tpe, needs(requirement).get)
    else if SqlCode.needs(requirement).isDefined then SqlCode.message(requirement, tpe)
    else for reads <- needs(requirement); reason <- problem(tpe, reads) yield
      s"${tpe.show} can't be ${if reads then "read from" else "turned into"} JSON, because $reason"

  /** Says why a type has no form in JSON, or can't be read from it. Types that aren't known yet have no problem. */
  private[typed] def problem(tpe: Type, reads: Boolean, format: String = "JSON", place: String = ""): Option[String] =
    val seen = mutable.Set.empty[Type]

    def within(what: String, path: String): String = if path.isEmpty then what else s"$what of $path"

    def at(path: String, tpe: Type, why: String): Option[String] =
      Some(if path.isEmpty then s"it $why" else s"$path is ${article(tpe)}, which $why")

    def key(tpe: Type, path: String): Option[String] = tpe.known match
      case Type.String | Type.Char | Type.Unknown | _: Type.Param | _: Type.Open => None
      case _: Type.Whole                                                        => None
      case data: Type.Data if hasOwnText(data) || hasOnlyNames(data.definition) => None
      case other => Some(s"${if path.isEmpty then "it" else path} has keys of the type ${other.show}, which can't be the keys of an object")

    def look(tpe: Type, path: String): Option[String] = tpe.known match
      case Type.Unit             => at(path, tpe, "holds nothing")
      case _: Type.Function      => at(path, tpe, "is a function")
      case data: Type.Data if !seen.add(data) => None
      case data: Type.Data =>
        val definition = data.definition
        if isJson(data) || hasOwnText(data) || data == Type.bytes then None
        else if definition eq DataType.Option then look(data.args.head, path)
        else if isCollection(data) then
          val canRead = !definition.isImported || definition.companion.get("from").exists(_.parameters.length == 1)
          val isUnfit = Set("Dataset", "ChunkedDataset", "MtPriorityQueue", "Range", "LongRange", "BiMap", "Counter")(definition.name) || !canRead
          if definition.isTrait then at(path, tpe, "is a trait")
          else if reads && definition.isLibrary && isUnfit then at(path, tpe, s"isn't made from $format directly. Read a Vector or a Map first")
          else entryOf(data) match
            case Some((keyType, value)) => key(keyType, path).orElse(look(value, within("a value", path)))
            case None                   => look(elementOf(data), within("an element", path))
        else if definition.isTuple then data.args.map(look(_, within("a value", path))).collectFirst { case Some(found) => found }
        else if definition.isLibrary && !hasOnlyNames(definition) && !(definition eq DataType.Result) then at(path, tpe, s"has no form in $format")
        else if definition.isRecord || definition.isEnum then
          val problems =
            for one <- definition.cases.iterator; (field, tpe) <- one.parameters.zip(one.fieldTypes(data.args)) if !field.naming.isSkipped yield
              look(tpe, s"the field '${field.name}' of ${one.name}")
          problems.collectFirst { case Some(found) => found }
        else at(path, tpe, if definition.isTrait then "is a trait. Use an enum for several kinds of data" else "is a class. Use a record for data")
      case _ => None

    look(tpe, place)

  private[typed] def article(tpe: Type): String =
    val name = tpe.show
    if "AEIO".contains(name.head) then s"an $name" else s"a $name"
