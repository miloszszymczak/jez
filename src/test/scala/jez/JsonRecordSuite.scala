package jez

import jez.lower.BuildMode

/** Values of the program as JSON and back: records, enums, collections, times and optionals. */
class JsonRecordSuite extends ProgramChecks:

  testProgram(
    "records, enums and recursive data",
    """import jez.json.*
      |import jez.time.*
      |record Item(name: String, price: Double, tags: Vector[String] = Vector())
      |enum Shape {
      |  case Circle(r: Double)
      |  case Square(side: Int, at: (Int, Int)+)
      |  case Empty
      |}
      |enum Color { case Red, Green }
      |@names(snakeCase)
      |record Order(orderId: Long, items: List[Item], note: String+, when: DateTime, color: Color, shapes: Vector[Shape], prices: Map[String, Float], @skip secret: Int = 5, limit: Int+ = Some(3))
      |record Tree(value: Int, children: Vector[Tree])
      |fn main(): Unit = {
      |  vl order = Order(7L, List(Item("a\"b", 1.5), Item("ż", 0.1, Vector("x", "y"))), None, DateTime(Date(2026, 12, 24), Time(18, 0)), Color.Green, Vector(Shape.Circle(1), Shape.Empty, Shape.Square(2, Some((1, 2))), Shape.Square(3, None)), Map("a" -> 0.1), 9, None)
      |  vl text = order.toJson()
      |  print(text)
      |  print(Json.read[Order](text) == Ok(order.copy(secret = 5)))
      |  print(Json.read[Order](text))
      |  print(Json.read[Order]("{\"order_id\": 1}"))
      |  print(Json.read[Order]("{\"order_id\": 1, \"items\": [{\"name\":\"x\",\"price\":\"1\"}]}").mapErr(_.message))
      |  print(Json.read[Shape]("{\"r\":2,\"type\":\"Circle\"}"))
      |  print(Json.read[Shape]("{\"r\":2,\"type\":\"Cirle\"}").mapErr(_.message))
      |  vl tree = Tree(1, Vector(Tree(2, Vector()), Tree(3, Vector(Tree(4, Vector())))))
      |  print(Json.read[Tree](tree.toJson()) == Ok(tree))
      |  print(tree.toJsonValue.as[Tree]())
      |  print(Json.parse("{\"value\": 1, \"children\": [{\"value\": true}]}").map(_.as[Tree]().mapErr(_.message)))
      |  print(5.toJson())
      |  print(List(Some(1), None).toJson())
      |}""".stripMargin
  )(
    "{\"order_id\":7,\"items\":[{\"name\":\"a\\\"b\",\"price\":1.5,\"tags\":[]},{\"name\":\"ż\",\"price\":0.1,\"tags\":[\"x\",\"y\"]}],\"when\":\"2026-12-24T18:00\",\"color\":\"Green\",\"shapes\":[{\"type\":\"Circle\",\"r\":1.0},{\"type\":\"Empty\"},{\"type\":\"Square\",\"side\":2,\"at\":[1,2]},{\"type\":\"Square\",\"side\":3}],\"prices\":{\"a\":0.1},\"limit\":null}",
    "true",
    "Ok(Order(7, List(Item(a\"b, 1.5, Vector()), Item(ż, 0.1, Vector(x, y))), None, 2026-12-24T18:00, Green, Vector(Circle(1.0), Empty, Square(2, Some((1, 2))), Square(3, None)), Map(a -> 0.1), 5, None))",
    "Err(JsonError(the key 'items' is missing, , 1, 15))",
    "Err(items[0].price: expected a number, found \"1\" (line 1, column 47))",
    "Ok(Circle(2.0))",
    "Err(type: expected \"Circle\", \"Square\" or \"Empty\", found \"Cirle\" (line 1, column 15))",
    "true",
    "Ok(Tree(1, Vector(Tree(2, Vector()), Tree(3, Vector(Tree(4, Vector()))))))",
    "Ok(Err(children[0].value: expected a whole number, found true))",
    "5",
    "[1,null]"
  )

  testProgram(
    "all mistakes of a text",
    """import jez.json.*
      |import jez.time.*
      |enum Shape {
      |  case Circle(r: Double)
      |  case Square(side: Int, at: (Int, Int)+)
      |}
      |enum Color { case Red, Green }
      |record Item(name: String, price: Double, tags: Vector[String] = Vector())
      |record Order(id: Int, @name("Items") items: List[Item], note: String+, day: Date, color: Color, shapes: Vector[Shape], prices: Map[Int, Float], pair: (Int, String), body: Bytes, any: Json)
      |record Tree(value: Byte, children: Vector[Tree])
      |fn show[T](result: Result[T, Vector[JsonError]]): Unit = result match {
      |  case Ok(value)   => print(value)
      |  case Err(errors) => for (error : errors) print(error.message)
      |}
      |fn main(): Unit = {
      |  show(Json.validate[Order]("{\"id\": \"1\", \"Items\": [{\"name\": 2, \"price\": [1, {\"a\": 2}]}, 5, {\"name\": \"x\"}, {\"name\": \"y\", \"price\": 1, \"tags\": [\"a\", 1, null]}], \"note\": 7,\n\"day\": \"2026-02-30\", \"color\": \"Blue\", \"shapes\": [{\"type\": \"Circle\", \"r\": \"x\"}, {\"type\": \"Line\", \"x\": 1}, {}, {\"type\": 3}, {\"type\": \"Square\", \"side\": 1.5, \"at\": [1]}],\n\"prices\": {\"1\": 1, \"x\": 1, \"1\": true}, \"pair\": [1, 2, 3], \"body\": \"?\", \"id\": 1}"))
      |  show(Json.validate[Order]("{\"id\": 1}"))
      |  show(Json.validate[Order]("7"))
      |  show(Json.validate[Item]("{\"name\": 1, \"price\": }"))
      |  show(Json.validate[Item]("{\"name\": \"a\", \"price\": 1.5, \"x\": 1}"))
      |  show(Json.validate[Item]("{\"name\": \"a\", \"x\": {\"y\": [1]}, \"price\": \"\", \"z\": 1}", strict = true))
      |  show(Json.validate[Item]("{\"name\": 1, \"name\": \"b\", \"price\": 2}", lastWins = true))
      |  show(Json.validate[Tree]("{\"value\": 300, \"children\": [{\"value\": true, \"children\": [{\"value\": -1, \"children\": []}, {}]}]}"))
      |  show(Json.validate[Vector[Vector[Int]]]("[[1, [2]], [\"a\"], {}, [3]]", limits = JsonLimits(depth = 3)))
      |  show(Json.validate[Vector[Vector[Int]]]("[[1, [2]], [\"a\"], {}, [3]]", limits = JsonLimits(depth = 2)))
      |  show(Json.validate[Vector[Int]]("[1]", limits = JsonLimits(bytes = 2)))
      |  print(Json.validate[Vector[Int]]((0 until 1000).map(_ => "a").toVector.toJson).mapErr(_.size))
      |  print(Json.validate[(Int, Int)]("[1, \"a\", 2]").mapErr(_.map(_.message)))
      |  print(Json.validate[(Int, Int, Int)]("[\"a\"]").mapErr(_.map(_.message)))
      |}""".stripMargin
  )(
    "id: expected a whole number, found \"1\" (line 1, column 8)",
    "Items[0].name: expected a text, found 2 (line 1, column 32)",
    "Items[0].price: expected a number, found a list (line 1, column 44)",
    "Items[1]: expected an object, found 5 (line 1, column 60)",
    "Items[2]: the key 'price' is missing (line 1, column 75)",
    "Items[3].tags[1]: expected a text, found 1 (line 1, column 118)",
    "Items[3].tags[2]: expected a text, found null (line 1, column 121)",
    "note: expected a text, found 7 (line 1, column 138)",
    "day: this is not a Date: 2026-02-30 (line 2, column 8)",
    "color: expected \"Red\" or \"Green\", found \"Blue\" (line 2, column 31)",
    "shapes[0].r: expected a number, found \"x\" (line 2, column 74)",
    "shapes[1].type: expected \"Circle\" or \"Square\", found \"Line\" (line 2, column 89)",
    "shapes[2]: the key 'type' is missing (line 2, column 107)",
    "shapes[3].type: expected a text, found 3 (line 2, column 119)",
    "shapes[4].side: expected a whole number, found 1.5 (line 2, column 150)",
    "shapes[4].at: expected a list with 2 values, but it has fewer (line 2, column 163)",
    "prices.x: expected a whole number of 32 bits as the key, found \"x\" (line 3, column 20)",
    "prices[\"1\"]: the key '1' is there twice (line 3, column 28)",
    "prices[\"1\"]: expected a number, found true (line 3, column 33)",
    "pair[1]: expected a text, found 2 (line 3, column 52)",
    "pair[1]: expected a list with 2 values, but it has more (line 3, column 52)",
    "body: expected bytes as a text in Base64 (line 3, column 67)",
    "id: the key 'id' is there twice (line 3, column 72)",
    "the key 'any' is missing (line 3, column 79)",
    "the key 'Items' is missing (line 1, column 9)",
    "the key 'day' is missing (line 1, column 9)",
    "the key 'color' is missing (line 1, column 9)",
    "the key 'shapes' is missing (line 1, column 9)",
    "the key 'prices' is missing (line 1, column 9)",
    "the key 'pair' is missing (line 1, column 9)",
    "the key 'body' is missing (line 1, column 9)",
    "the key 'any' is missing (line 1, column 9)",
    "expected an object, found 7 (line 1, column 1)",
    "price: expected a number, found '}' (line 1, column 22)",
    "Item(a, 1.5, Vector())",
    "x: the key 'x' isn't expected here (line 1, column 15)",
    "price: expected a number, found \"\" (line 1, column 41)",
    "z: the key 'z' isn't expected here (line 1, column 45)",
    "name: expected a text, found 1 (line 1, column 10)",
    "value: 300 doesn't fit in 8 bits without a sign (line 1, column 11)",
    "children[0].value: expected a whole number, found true (line 1, column 39)",
    "children[0].children[0].value: -1 doesn't fit in 8 bits without a sign (line 1, column 68)",
    "children[0].children[1]: the key 'value' is missing (line 1, column 90)",
    "children[0].children[1]: the key 'children' is missing (line 1, column 90)",
    "[0][1]: expected a whole number, found a list (line 1, column 6)",
    "[1][0]: expected a whole number, found \"a\" (line 1, column 13)",
    "[2]: expected a list, found an object (line 1, column 19)",
    "[0][1]: nested more than 2 deep (line 1, column 6)",
    "the text has 3 bytes, and 2 are allowed (line 1, column 1)",
    "Err(100)",
    "Err(Vector([1]: expected a whole number, found \"a\" (line 1, column 5), [1]: expected a list with 2 values, but it has more (line 1, column 5)))",
    "Err(Vector([0]: expected a whole number, found \"a\" (line 1, column 2), expected a list with 3 values, but it has fewer (line 1, column 5)))"
  )

  testProgram(
    "bytes instead of texts",
    """import jez.json.*
      |record User(name: String, age: Int+, scores: Vector[Double])
      |fn main(): Unit = {
      |  vl user = User("Zoë \"x\"", None, Vector(1.5, 2))
      |  vl bytes = user.toJsonBytes
      |  print("${bytes == user.toJson.toBytes} ${bytes.size}")
      |  print(user.toJsonBytes(nulls = true).toText)
      |  print(Json.readBytes[User](bytes) == Ok(user))
      |  print(Json.load[User]("no such file").mapErr(_.message))
      |  print(Json.parseBytes(bytes).map(_.name))
      |  print(Json.readBytes[User](bytes.drop(1)).mapErr(_.message))
      |  print(Json.readBytes[User](bytes.take(12)).mapErr(_.message))
      |  print(Json.readBytes[User](Vector()).mapErr(_.message))
      |  print(Json.readBytes[Int](Vector(0xEF, 0xBB, 0xBF, 0x31)).mapErr(_.message))
      |  print(Json.readBytes[String]("\"abcdef\"".toBytes, limits = JsonLimits(bytes = 5)).mapErr(_.message))
      |  print(Json.readBytes[Vector[Int]]("[1, true]".toBytes).mapErr(_.message))
      |  print(Json.readBytes[User]("{\"name\":\"a\",\"scores\":[],\"x\":1}".toBytes, strict = true).mapErr(_.message))
      |  // A text that is put together while another one is written.
      |  vl inner = "b".toJsonBytes.size
      |  print("${"a $inner".toJsonBytes.toText} ${Json.Null.toJsonBytes}")
      |}""".stripMargin
  )(
    "true 40",
    "Ok({\"name\":\"Zoë \\\"x\\\"\",\"age\":null,\"scores\":[1.5,2.0]})",
    "true",
    "Err(can't read 'no such file': No such file or directory)",
    "Ok(\"Zoë \\\"x\\\"\")",
    "Err(expected an object, found a text (line 1, column 1))",
    "Err(these bytes are not text in UTF-8 (line 1, column 1))",
    "Err(the text ends in the middle of a value (line 1, column 1))",
    "Err(JSON can't start with a byte order mark (line 1, column 1))",
    "Err(the text has 8 bytes, and 5 are allowed (line 1, column 1))",
    "Err([1]: expected a whole number, found true (line 1, column 5))",
    "Err(x: the key 'x' isn't expected here (line 1, column 25))",
    "Ok(\"a 3\") Vector(110, 117, 108, 108)"
  )

  testProgram(
    "every type that converts, and mistakes in the text",
    """import jez.json.*
      |import jez.time.*
      |import jez.collections.*
      |enum Level { case Low, High }
      |record All(
      |  a: Byte, b: Short, c: Int, d: Long, e: Float, f: Double, g: Bool, h: Char, i: String,
      |  j: Array[Int], k: MtVector[Int], l: MtList[Int], m: Set[Int], n: MtSet[Int], o: SortedSet[Int],
      |  p: MtMap[Int, String], q: SortedMap[Char, Int], r: OrderedMap[Level, Int], s: OrderedSet[String],
      |  t: Date, u: Time, v: Duration, w: Period, x: Instant, y: Zoned, z: Bytes, aa: Json, ab: (Int, String, Bool+),
      |  ac: Map[Date, Vector[Level]], ad: Int++, ae: MtDeque[Int]
      |)
      |record Box[T](value: T)
      |fn round[T](text: Result[T, JsonError]): String = text match { case Ok(v) => "ok $v"  case Err(e) => e.message }
      |fn main(): Unit = {
      |  vl all = All(255, 300, 5, 9223372036854775807L, 0.1, 1e300, true, 'ż', "x\ny",
      |    Array(1, 2), MtVector(1), MtList(2), Set(3), MtSet(4), SortedSet(6, 5), MtMap(1 -> "a"), SortedMap('b' -> 1, 'a' -> 2),
      |    OrderedMap.from(Vector(Level.High -> 1, Level.Low -> 2)), OrderedSet.from(Vector("b", "a")), Date(2026, 1, 2), Time(1, 2, 3), 90.minutes, 3.days, Instant.parse("2026-01-01T00:00:00Z").getOrElse(Instant.now()),
      |    Zoned.parse("2026-01-01T00:00+01:00[Europe/Warsaw]").getOrElse(Zoned.now()), Bytes(1, 2, 3), Json.List(Vector(Json.Null, Json.Bool(true))), (1, "b", None),
      |    Map(Date(2026, 1, 1) -> Vector(Level.Low)), Some(None), MtDeque.from(Vector(1, 2)))
      |  vl text = all.toJson()
      |  print(text)
      |  Json.read[All](text) match {
      |    case Ok(again) => print(again.toJson() == text)
      |    case Err(e) => print(e.message)
      |  }
      |  print(Box(Some(3)).toJson())
      |  print(Json.read[Box[Int+]]("{}"))
      |  print(Json.read[Box[Int++]]("{\"value\":null}"))
      |  print(Json.read[Box[Int++]]("{}"))
      |  print(Json.read[Map[String, Int]]("{\"a\":1,\"a\":2}").mapErr(_.message))
      |  print(Json.read[Map[String, Int]]("{\"a\":1,\"a\":2}", lastWins = true))
      |  print(Json.read[Map[Int, Int]]("{\"x\":1}").mapErr(_.message))
      |  print(Json.read[Map[Byte, Int]]("{\"300\":1}").mapErr(_.message))
      |  print(Json.read[Box[Int]]("{\"value\":1,\"other\":[1,{}]}"))
      |  print(Json.read[Box[Int]]("{\"value\":1,\"other\":[1,{}]}", strict = true).mapErr(_.message))
      |  print(Json.read[Box[Int]]("{\"value\":1,\"value\":2}").mapErr(_.message))
      |  print(Json.read[Box[SByte]]("{\"value\":200}").mapErr(_.message))
      |  print(Json.read[Box[Date]]("{\"value\":\"2026-02-30\"}").mapErr(_.message))
      |  print(Json.read[Box[(Int, Int)]]("{\"value\":[1]}").mapErr(_.message))
      |  print(Json.read[Box[(Int, Int)]]("{\"value\":[1,2,3]}").mapErr(_.message))
      |  print(Json.read[Box[Char]]("{\"value\":\"ab\"}").mapErr(_.message))
      |  print(Json.read[Box[Bytes]]("{\"value\":\"a!\"}").mapErr(_.message))
      |  print(Json.read[Box[Level]]("{\"value\":\"Mid\"}").mapErr(_.message))
      |  print(Json.read[Vector[Int]]("[1,2").mapErr(_.message))
      |  print(Json.read[Vector[Int]]("{}").mapErr(_.message))
      |  print(Json.read[Int]("5 6").mapErr(_.message))
      |  print(Json.read[(Json, Json)]("[1.50, {\"a\":null}]"))
      |  print(Counter.from(Vector("a", "b", "a")).toJson())
      |  print((0 until 3).toJson())
      |  print("a\tb".toJson())
      |  vl result: Result[Int, String] = Ok(1)
      |  print(result.toJson())
      |  print(Json.parse("[1,{\"a\":\"b\"}]"))
      |}""".stripMargin
  )(
    "{\"a\":255,\"b\":300,\"c\":5,\"d\":9223372036854775807,\"e\":0.1,\"f\":1.0E300,\"g\":true,\"h\":\"ż\",\"i\":\"x\\ny\",\"j\":[1,2],\"k\":[1],\"l\":[2],\"m\":[3],\"n\":[4],\"o\":[5,6],\"p\":{\"1\":\"a\"},\"q\":{\"a\":2,\"b\":1},\"r\":{\"High\":1,\"Low\":2},\"s\":[\"b\",\"a\"],\"t\":\"2026-01-02\",\"u\":\"01:02:03\",\"v\":\"PT1H30M\",\"w\":\"P3D\",\"x\":\"2026-01-01T00:00:00Z\",\"y\":\"2026-01-01T00:00+01:00[Europe/Warsaw]\",\"z\":\"AQID\",\"aa\":[null,true],\"ab\":[1,\"b\",null],\"ac\":{\"2026-01-01\":[\"Low\"]},\"ad\":null,\"ae\":[1,2]}",
    "true",
    "{\"value\":3}",
    "Ok(Box(None))",
    "Ok(Box(Some(None)))",
    "Ok(Box(None))",
    "Err(a: the key 'a' is there twice (line 1, column 8))",
    "Ok(Map(a -> 2))",
    "Err(x: expected a whole number of 32 bits as the key, found \"x\" (line 1, column 2))",
    "Err([\"300\"]: expected a whole number of 8 bits without a sign as the key, found \"300\" (line 1, column 2))",
    "Ok(Box(1))",
    "Err(other: the key 'other' isn't expected here (line 1, column 12))",
    "Err(value: the key 'value' is there twice (line 1, column 12))",
    "Err(value: 200 doesn't fit in 8 bits (line 1, column 10))",
    "Err(value: this is not a Date: 2026-02-30 (line 1, column 10))",
    "Err(value: expected a list with 2 values, but it has fewer (line 1, column 12))",
    "Err(value[1]: expected a list with 2 values, but it has more (line 1, column 13))",
    "Err(value: expected one character, found 2 (line 1, column 10))",
    "Err(value: expected bytes as a text in Base64 (line 1, column 10))",
    "Err(value: expected \"Low\" or \"High\", found \"Mid\" (line 1, column 10))",
    "Err(the text ends in the middle of a value (line 1, column 5))",
    "Err(expected a list, found an object (line 1, column 1))",
    "Err(expected the end, found 6 (line 1, column 3))",
    "Ok((1.5, {\"a\":null}))",
    "{\"a\":2,\"b\":1}",
    "[0,1,2]",
    "\"a\\tb\"",
    "{\"type\":\"Ok\",\"value\":1}",
    "Ok([1,{\"a\":\"b\"}])"
  )

  testProgram(
    "missing fields, defaults, null and annotations",
    """import jez.json.*
      |record Settings(name: String, size: Int = 3, limit: Int+, mode: String+ = Some("fast"), @skip secret: String = "none")
      |record Patch(name: String++, age: Int++)
      |record Holder[T](value: T, more: Map[String, T])
      |@tag("kind")
      |enum Event {
      |  @name("user-added") @alias("added")
      |  case Added(@name("user-id") id: Int, @skip note: String = "x")
      |  case Removed(id: Int, reason: String+)
      |}
      |fn round[T](value: Vector[T]): Result[Vector[T], JsonError] = Json.read[Vector[T]](value.toJson())
      |fn main(): Unit = {
      |  print(Json.read[Settings]("{\"name\":\"a\"}"))
      |  print(Json.read[Settings]("{\"name\":\"a\",\"size\":null}").mapErr(_.message))
      |  print(Json.read[Settings]("{\"name\":\"a\",\"mode\":null,\"secret\":\"s\"}"))
      |  print(Settings("a", 1, None, None, "s").toJson())
      |  print(Settings("a", 1, None).toJson(nulls = true))
      |  print(Json.read[Patch]("{\"name\":null}"))
      |  print(Patch(Some(None), None).toJson())
      |  print(Holder(Event.Added(1), Map("a" -> Event.Removed(2, None))).toJson())
      |  print(Json.read[Vector[Event]]("[{\"kind\":\"added\",\"user-id\":4},{\"id\":5,\"extra\":{\"kind\":1},\"kind\":\"Removed\"}]"))
      |  print(Json.read[Event]("{\"user-id\":4}").mapErr(_.message))
      |  print(Json.read[Event]("{\"kind\":4}").mapErr(_.message))
      |  print(Json.read[Event]("[]").mapErr(_.message))
      |  print(Json.read[Holder[Event]]("{\"more\":{\"x y\":{\"kind\":\"user-added\",\n\"user-id\":4.5}},\"value\":1}").mapErr(_.message))
      |  print(Json.read[Event]("{\"kind\":\"added\",\"user-id\":4,\"other\":0}", strict = true).mapErr(_.message))
      |  print(Json.read[Event]("{\"kind\":\"added\",\"user-id\":4}", strict = true))
      |  print(Json.read[Event]("{\"kind\":\"added\",\"user-id\":[[[1]]]}", limits = JsonLimits(depth = 2)).mapErr(_.message))
      |  print(Json.read[Event]("{}", limits = JsonLimits(bytes = 1)).mapErr(_.message))
      |  print(round(Vector(Some(1), None)))
      |  print(round(Vector((1, 'a'))))
      |  print(Json.read[Settings]("{\"name\":\"a\"").mapErr(_.message))
      |  print("${Json.parse("[null]")} and ${Vector(Json.Whole(1), Json.Text("a"))}")
      |}""".stripMargin
  )(
    "Ok(Settings(a, 3, None, Some(fast), none))",
    "Err(size: expected a whole number, found null (line 1, column 20))",
    "Ok(Settings(a, 3, None, None, none))",
    "{\"name\":\"a\",\"size\":1,\"mode\":null}",
    "{\"name\":\"a\",\"size\":1,\"limit\":null,\"mode\":\"fast\"}",
    "Ok(Patch(Some(None), None))",
    "{\"name\":null}",
    "{\"value\":{\"kind\":\"user-added\",\"user-id\":1},\"more\":{\"a\":{\"kind\":\"Removed\",\"id\":2}}}",
    "Ok(Vector(Added(4, x), Removed(5, None)))",
    "Err(the key 'kind' is missing (line 1, column 13))",
    "Err(kind: expected a text, found 4 (line 1, column 9))",
    "Err(expected an object, found a list (line 1, column 1))",
    "Err(more[\"x y\"][\"user-id\"]: expected a whole number, found 4.5 (line 2, column 11))",
    "Err(other: the key 'other' isn't expected here (line 1, column 29))",
    "Ok(Added(4, x))",
    "Err([\"user-id\"]: expected a whole number, found a list (line 1, column 27))",
    "Err(the text has 2 bytes, and 1 are allowed (line 1, column 1))",
    "Ok(Vector(Some(1), None))",
    "Ok(Vector((1, a)))",
    "Err(the text ends in the middle of a value (line 1, column 12))",
    "Ok([null]) and Vector(1, \"a\")"
  )

  testProgram(
    "field names that need an escape",
    """import jez.json.*
      |record Empty()
      |record Odd(@name("a\"b") x: Int, @name("ż\\ó") y: Int, @alias("zet") @alias("Z") z: Int = 7)
      |fn main(): Unit = {
      |  print(Odd(1, 2, 3).toJson())
      |  print(Json.read[Odd](Odd(1, 2, 3).toJson()))
      |  print(Json.read[Odd]("{\"\\u007a\":5,\"a\\\"b\":1,\"\\u017c\\\\ó\":2}"))
      |  print(Json.read[Odd]("{ \"Z\" : 5 , \"a\\\"b\" : 1, \"ż\\\\ó\":2}"))
      |  print(Json.read[Odd]("{\"z\":5,\"zet\":1}").mapErr(_.message))
      |  print(Json.read[Empty]("{\"x\":[{}]}"))
      |  print(Json.read[Empty]("{}", strict = true))
      |  print(Json.read[Empty]("{\"\":1}", strict = true).mapErr(_.message))
      |  print(Empty().toJson())
      |}""".stripMargin
  )(
    "{\"a\\\"b\":1,\"ż\\\\ó\":2,\"z\":3}",
    "Ok(Odd(1, 2, 3))",
    "Ok(Odd(1, 2, 5))",
    "Ok(Odd(1, 2, 5))",
    "Err(zet: the key 'zet' is there twice (line 1, column 8))",
    "Ok(Empty())",
    "Ok(Empty())",
    "Err([\"\"]: the key '' isn't expected here (line 1, column 2))",
    "{}"
  )

  testProgram(
    "random records survive all ways there and back",
    """import jez.json.*
      |import jez.random.*
      |import jez.time.*
      |
      |enum Shape {
      |  case Circle(r: Double)
      |  case Group(name: String, parts: Vector[Shape])
      |  case Empty
      |}
      |enum Color { case Red, Green }
      |record Item(id: Long, small: Byte, size: Float, name: String+, letter: Char, shape: Shape, color: Color, counts: Map[Int, Double], day: Date, more: Vector[(Int, Bool+)], next: Vector[Item])
      |
      |fn text(r: Random): String = {
      |  mt result = ""
      |  for (_ : 0 until r.int(0 until 12)) result += r.pick(Vector("a", "\"", "\\", "\n", "ż", "🐢", "\u0001", "/", "plain text of some length"))
      |  result
      |}
      |fn shape(r: Random, depth: Int): Shape =
      |  if (depth > 0 && r.bool()) Shape.Group(text(r), (0 until r.int(0 until 4)).toVector.map(_ => shape(r, depth - 1)))
      |  else if (r.bool()) Shape.Circle(r.normal() * r.pick(Vector(1e-200, 1.0, 1e25)))
      |  else Shape.Empty
      |fn item(r: Random, depth: Int): Item = Item(
      |  r.long(), r.int(0 to 255).toByte, r.normal().toFloat, if (r.bool()) Some(text(r)) else None, r.pick(Vector('a', '"', '🐢')), shape(r, 3),
      |  r.pick(Vector(Color.Red, Color.Green)), (0 until r.int(0 until 5)).toVector.map(_ => (r.int(-1000 to 1000), r.double())).toMap,
      |  Date(r.int(1 to 9999), r.int(1 to 12), r.int(1 to 28)), (0 until r.int(0 until 3)).toVector.map(i => (i, if (r.bool()) Some(r.bool()) else None)),
      |  if (depth == 0) Vector() else (0 until r.int(0 until 3)).toVector.map(_ => item(r, depth - 1))
      |)
      |fn main(): Unit = {
      |  vl r = Random(5)
      |  mt same = 0
      |  for (_ : 0 until 500) {
      |    vl value = item(r, 2)
      |    vl text = value.toJson()
      |    vl wanted: Result[Item, JsonError] = Ok(value)
      |    if (Json.read[Item](text) == wanted && Json.read[Item](value.toJson(pretty = true, nulls = true), strict = true) == wanted
      |      && value.toJsonValue.as[Item]() == wanted && Json.parse(text).map(_.toJson()) == Ok(text)) same += 1
      |  }
      |  print(same)
      |}""".stripMargin
  )(
    "500"
  )

  private def errorsOf(source: String): List[String] =
    val executable = java.nio.file.Files.createTempFile("jez-test", "")
    val errors =
      try Compiler().compile("test.jez", s"import jez.json.*\n$source", BuildMode.Development, executable).left.getOrElse("")
      finally java.nio.file.Files.deleteIfExists(executable): Unit
    errors.linesIterator.filter(_.startsWith("test.jez")).toList

  test("types without a form in JSON") {
    val source =
      """class Person(name: String)
        |record Team(lead: Person, size: Int)
        |record Job(run: Int => Int)
        |trait Pet
        |record Dog(name: String) extends Pet
        |record Home(pet: Vector[Pet])
        |fn main(): Unit = {
        |  print(Person("a").toJson())
        |  print(Team(Person("a"), 1).toJson())
        |  print(Job(x => x).toJson())
        |  print(Home(Vector(Dog("a"))).toJson())
        |  print(().toJson())
        |  print(Map((1, 2) -> 3).toJson())
        |  print(Json.read[Team]("{}"))
        |  print(Json.read[Dataset[Int]]("[]"))
        |  print(Json.read("1"))
        |}""".stripMargin
    assertEquals(errorsOf(source), List(
      "test.jez:9:9: Person can't be turned into JSON, because it is a class. Use a record for data",
      "test.jez:10:9: Team can't be turned into JSON, because the field 'lead' of Team is a Person, which is a class. Use a record for data",
      "test.jez:11:9: Job can't be turned into JSON, because the field 'run' of Job is an Int => Int, which is a function",
      "test.jez:12:9: Home can't be turned into JSON, because an element of the field 'pet' of Home is a Pet, which is a trait. Use an enum for several kinds of data",
      "test.jez:13:9: Unit can't be turned into JSON, because it holds nothing",
      "test.jez:14:9: Map[(Int, Int), Int] can't be turned into JSON, because it has keys of the type (Int, Int), which can't be the keys of an object",
      "test.jez:15:9: Team can't be read from JSON, because the field 'lead' of Team is a Person, which is a class. Use a record for data",
      "test.jez:16:9: Dataset[Int] can't be read from JSON, because it isn't made from JSON directly. Read a Vector or a Map first",
      "test.jez:17:9: can't tell which type 'T' stands for here. Write the type of the value"
    ))
  }

  test("a type that is only known when the function is called") {
    val source = "class Person(name: String)\nfn save[T](value: Vector[T]): String = value.toJson()\nfn main(): Unit = {\n  print(save(Vector(1)))\n  print(save(Vector(Person(\"a\"))))\n}"
    assertEquals(errorsOf(source), List("test.jez:3:40: Vector[Person] can't be turned into JSON, because an element is a Person, which is a class. Use a record for data"))
  }

  testProgram(
    "no parentheses without arguments",
    """import jez.json.*
      |record User(name: String)
      |fn twice(json: Json): Result[Vector[User], JsonError] = {
      |  vl one = json.as[User]?
      |  Ok(Vector(one, json.as[User](strict = true)?))
      |}
      |fn main(): Unit = {
      |  print(User("a").toJson.size)
      |  print(Vector(User("a")).map(_.toJson))
      |  print(twice(User("z").toJsonValue))
      |}""".stripMargin
  )("12", "Vector({\"name\":\"a\"})", "Ok(Vector(User(z), User(z)))")

  test("a number that JSON can't hold stops the program") {
    val source = "import jez.json.*\nrecord Box(value: Double)\nfn main(): Unit = print(Vector(Box(1), Box(1.0 / 0.0)).toJson())"
    for mode <- BuildMode.values do
      val outcome = run(source, mode)
      assertEquals(outcome.status, 1)
      assert(outcome.errors.contains("the field 'value' of Box is Infinity, which can't be written in JSON"), outcome.errors)
  }
