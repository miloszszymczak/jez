package jez

import java.nio.file.Files

import jez.lower.BuildMode

/** Places in a `Json`, such as `json.user.tags[0]`, and changes to them. */
class JsonPathSuite extends ProgramChecks:

  testProgram(
    "reaching in, missing places and several places",
    """import jez.json.*
      |record User(name: String, age: Int)
      |fn show[T](x: Result[T, JsonError]): Unit = x match {
      |  case Ok(value)  => print("ok $value")
      |  case Err(error) => print(error.message)
      |}
      |fn main(): Unit = {
      |  vl json = Json.parse("{\"user\":{\"name\":\"Ann\",\"age\":7,\"address\":{\"zip\":null},\"size\":3},\"orders\":[{\"price\":1.5,\"id\":1},{\"price\":3,\"id\":2},{\"id\":3}],\"a b\":[[1,2],[3]]}").getOrElse(Json.Null)
      |  print(json.user.name)
      |  print(json.user.address)
      |  print(json.orders[1].price)
      |  print(json["a b"][0][1])
      |  show(json.user.name.as[String])
      |  show(json.user.as[User])
      |  show(json.user.address.city.as[String])
      |  show(json.user.address.city.as[String+])
      |  show(json.user.address.zip.as[Int+])
      |  show(json.user.adress.city.street.as[String])
      |  show(json.user.age.as[String])
      |  show(json.user.age.as[Byte])
      |  show(json.orders.as[Vector[User]])
      |  vl i = 5
      |  show(json.orders[i].price.as[Double])
      |  vl key = "x y"
      |  show(json.user[key].as[Double])
      |  show(json.user.as[User](strict = true))
      |  show(json.orders.each.id.as[Int])
      |  show(json.orders.each.price.as[Double])
      |  show(json.orders.each.price.as[Double+])
      |  print(json.orders.each.price)
      |  print(json.orders.each.price.toVector.size)
      |  print(json.orders.where(_.id.as[Int].getOrElse(0) > 1).id)
      |  print(json.orders.where((o: User) => true).id)
      |  print(json.orders[1:3].id)
      |  print(json["a b"].each.each)
      |  show(json.user.name.each.as[Int])
      |  show(json["a b"].each[0].as[Bool])
      |  print(json.find("id"))
      |  vl user = json.user
      |  show(user.nick.as[String])
      |  print(user["size"])
      |  json.user.nothing match {
      |    case Json.Missing(path) => print("no $path")
      |    case other              => print(other)
      |  }
      |  vl all = json.orders.each
      |  print(all.id)
      |  print(Json("id" -> 1, "tags" -> List("a", "b"), "user" -> User("x", 2), "none" -> json.none, "deep" -> Json("k" -> Json.Null)))
      |}""".stripMargin
  )(
    "\"Ann\"",
    "{\"zip\":null}",
    "3",
    "2",
    "ok Ann",
    "ok User(Ann, 7)",
    "user.address.city: this is missing",
    "ok None",
    "ok None",
    "user.adress: this is missing",
    "user.age: expected a text, found 7",
    "ok 7",
    "orders[0]: the key 'name' is missing",
    "orders[5]: this is missing",
    "user[\"x y\"]: this is missing",
    "user.address: the key 'address' isn't expected here",
    "ok Vector(1, 2, 3)",
    "orders[2].price: this is missing",
    "ok Vector(Some(1.5), Some(3.0), None)",
    "[1.5,3]",
    "2",
    "[2,3]",
    "[]",
    "[2,3]",
    "[1,2,3]",
    "user.name: expected a list, found a text",
    "[\"a b\"][0][0]: expected true or false, found 1",
    "Vector(1, 2, 3)",
    "nick: this is missing",
    "3",
    "no user.nothing",
    "[1,2,3]",
    "{\"id\":1,\"tags\":[\"a\",\"b\"],\"user\":{\"name\":\"x\",\"age\":2},\"none\":null,\"deep\":{\"k\":null}}"
  )

  testProgram(
    "changes, which leave the old value alone",
    """import jez.json.*
      |class Box(mt json: Json)
      |fn main(): Unit = {
      |  mt json = Json("user" -> Json("name" -> "Ann", "age" -> 7), "tags" -> List("a", "b", "c"), "orders" -> List(Json("p" -> 1), Json("p" -> 2)))
      |  vl old = json
      |  print(json.set(_.user.name, "Bob"))
      |  print(json.set(_.user.address.city, "Gdynia").user)
      |  print(json.set(_.tags[1], 5).tags)
      |  print(json.update(_.user.age, (n: Int) => n + 1).user.age)
      |  print(json.update(_.user.nothing.x, (n: Int) => n + 1) == json)
      |  print(json.update(_.orders.each.p, (n: Int) => n * 10).orders)
      |  print(json.set(_.orders.where(_.p == Json.Whole(2)).done, true).orders)
      |  print(json.set(_.tags[:2], "z").tags)
      |  print(json.remove(_.user.name).user)
      |  print(json.remove(_.tags[0]).tags)
      |  print(json.remove(_.tags.where(_ != Json.Text("b"))).tags)
      |  print(json.remove(_.orders.each.p).orders)
      |  print(json.remove(_.nothing["at"].all) == json)
      |  print(json.insert(_.tags[1], "x").tags)
      |  print(json.insert(_.tags[3], "x").tags)
      |  print(json.append(_.tags, 9).tags)
      |  print(json.append(_.new.list, 9)["new"])
      |  print(json.merge(Json("user" -> Json("name" -> Json.Null, "x" -> 1), "tags" -> 3)))
      |  json.user.age = 5
      |  json.tags[0] = "first"
      |  vl key = "some key"
      |  json.user[key] = List(1, 2)
      |  print(json)
      |  print(old)
      |  vl box = Box(old)
      |  box.json.user.age = 8
      |  print(box.json.user)
      |  vl path: JsonPath = _.user.age
      |  print(json.set(path, 1).user.age)
      |  json.orders.each.p = 0
      |  print(json.orders)
      |}""".stripMargin
  )(
    "{\"user\":{\"name\":\"Bob\",\"age\":7},\"tags\":[\"a\",\"b\",\"c\"],\"orders\":[{\"p\":1},{\"p\":2}]}",
    "{\"name\":\"Ann\",\"age\":7,\"address\":{\"city\":\"Gdynia\"}}",
    "[\"a\",5,\"c\"]",
    "8",
    "true",
    "[{\"p\":10},{\"p\":20}]",
    "[{\"p\":1},{\"p\":2,\"done\":true}]",
    "[\"z\",\"z\",\"c\"]",
    "{\"age\":7}",
    "[\"b\",\"c\"]",
    "[\"b\"]",
    "[{},{}]",
    "true",
    "[\"a\",\"x\",\"b\",\"c\"]",
    "[\"a\",\"b\",\"c\",\"x\"]",
    "[\"a\",\"b\",\"c\",9]",
    "{\"list\":[9]}",
    "{\"user\":{\"age\":7,\"x\":1},\"tags\":3,\"orders\":[{\"p\":1},{\"p\":2}]}",
    "{\"user\":{\"name\":\"Ann\",\"age\":5,\"some key\":[1,2]},\"tags\":[\"first\",\"b\",\"c\"],\"orders\":[{\"p\":1},{\"p\":2}]}",
    "{\"user\":{\"name\":\"Ann\",\"age\":7},\"tags\":[\"a\",\"b\",\"c\"],\"orders\":[{\"p\":1},{\"p\":2}]}",
    "{\"name\":\"Ann\",\"age\":8}",
    "1",
    "[{\"p\":0},{\"p\":0}]"
  )

  test("wrong uses") {
    val source =
      """import jez.json.*
        |class A()
        |fn main(): Unit = {
        |  vl json = Json("a" -> 1)
        |  json.a = 2
        |  print(json[true])
        |  print(json.foo(1))
        |  print(json.set(_.a.as[Int], 2))
        |  print(json.set(_ => json.a, 2))
        |  print(Json(1))
        |  print(Json("a" -> A()))
        |  print(json.set(_.a, A()))
        |  print(json._x)
        |  print(json.set(5, 2))
        |}""".stripMargin
    val executable = Files.createTempFile("jez-test", "")
    val errors =
      try Compiler().compile("test.jez", source, BuildMode.Development, executable).left.getOrElse("")
      finally Files.deleteIfExists(executable): Unit
    assertEquals(errors.linesIterator.filter(_.startsWith("test.jez")).toList, List(
      "test.jez:5:3: 'json' can't be changed. Only an 'mt' can",
      "test.jez:6:14: the index of a Json is a String or an Int, not Bool",
      "test.jez:7:9: Json has no method 'foo'",
      "test.jez:8:18: a path has only keys, '[...]', 'each' and 'where', as in '_.user.tags[0]'",
      "test.jez:9:18: a path has only keys, '[...]', 'each' and 'where', as in '_.user.tags[0]'",
      "test.jez:10:14: 'Json' takes pairs, as in 'Json(\"id\" -> 1)'. Other values have 'toJsonValue'",
      "test.jez:11:21: A can't be turned into JSON, because it is a class. Use a record for data",
      "test.jez:12:9: A can't be turned into JSON, because it is a class. Use a record for data",
      "test.jez:13:9: Json has no member '_x'",
      "test.jez:14:18: expected JsonPath, found Int"
    ))
  }

  // Each of these changes stops the program.
  for (change, message) <- List(
      "set(_.a.b, 1)" -> "'a' is a number, so it has no key 'b'",
      "set(_.l.key, 1)" -> "'l' is a list, so it has no key 'key'",
      "set(_.l[5], 1)" -> "'l' has 2 elements, so there is no [5]",
      "append(_.a, 1)" -> "'append' needs a list, but this is a number",
      "insert(_.a, 1)" -> "'a' is a key, but 'insert' needs the index of an element",
      "insert(_.no[0], 1)" -> "'no' is missing, so nothing can be inserted",
      "update(_.s, (n: Int) => n + 1)" -> "'update' of 's': expected a whole number, found \"t\"",
      "remove(x => x)" -> "a path to a key or an element is needed here"
    )
  do
    test(s"a change that can't be: $change") {
      val outcome = run(s"import jez.json.*\nfn main(): Unit = print(Json(\"a\" -> 1, \"l\" -> List(1, 2), \"s\" -> \"t\").$change)", BuildMode.Development)
      assertEquals(outcome.status, 1)
      assert(outcome.errors.contains(message), outcome.errors)
    }

  test("a change happens in place if nothing else uses the value") {
    val source =
      """import jez.json.*
        |import jez.time.Stopwatch
        |fn time(size: Int): Long = {
        |  mt json = Json("a" -> (0 until size).toVector)
        |  vl watch = Stopwatch()
        |  for (i : 0 until 1000) json.a[i] = -i
        |  for (i : 0 until 1000) json = json.update(_.a[i], (n: Int) => n + 1)
        |  watch.elapsed.toNanoseconds
        |}
        |fn main(): Unit = {
        |  vl small = time(1000)
        |  // Copies would take about a thousand times as long.
        |  print(time(1000000) < small * 100L + 1000000L)
        |}""".stripMargin
    assertEquals(run(source, BuildMode.Release).output, "true\n")
  }
