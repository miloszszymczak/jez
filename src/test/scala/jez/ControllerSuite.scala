package jez

import jez.lower.BuildMode

/** Routes whose functions have parameters and results of their own, and controllers with annotations. */
class ControllerSuite extends WorkerChecks:

  testProgram(
    "arguments and results",
    """|import jez.http.*
       |import jez.json.*
       |import jez.time.*
       |
       |record User(id: Int, name: String)
       |record NewUser(name: String)
       |enum Order { case Up, Down }
       |enum ShopError extends Error {
       |  case Closed
       |  case Unknown(what: String)
       |  fn status: Int = this match { case Closed => 503; case Unknown(_) => 404 }
       |  fn message: String = this match { case Closed => "closed"; case Unknown(w) => "no $w" }
       |}
       |class Store {
       |  mt users = Map(1 -> User(1, "Anna"))
       |}
       |
       |@path("/users")
       |class Users(store: Shared[Store]) extends Controller {
       |  @get("/{id}")
       |  fn find(id: Int): User+ = store.use { s => s.users.get(id) }
       |
       |  @get
       |  fn search(name: String+, limit: Int = 20, order: Order = Order.Up, @name("since-day") since: Date+): Vector[User] = {
       |    print("$name $limit $order $since")
       |    store.use { s => s.users.values.toVector }.filter(u => name.isEmpty || name == Some(u.name)).take(limit)
       |  }
       |
       |  @post
       |  fn create(user: NewUser): Created[User] = {
       |    vl made = store.use { s =>
       |      vl one = User(s.users.size + 1, user.name)
       |      s.users = s.users.updated(one.id, one)
       |      one
       |    }
       |    Created(made, Some("/users/${made.id}"))
       |  }
       |
       |  @delete("/{id}")
       |  fn remove(id: Int, @header("X-Reason") reason: String+, @cookie("who") who: String = "nobody"): Unit = {
       |    print("$reason $who")
       |    store.use { s => s.users = s.users.removed(id) }
       |  }
       |
       |  @put("/{id}/photo")
       |  fn photo(id: Int, bytes: Bytes): String = "$id has ${bytes.size}"
       |}
       |
       |fn buy(what: String, count: Int = 1): Result[Vector[Int], ShopError] =
       |  if (what == "x") Ok(Vector(count)) else if (what == "y") Err(ShopError.Closed) else Err(ShopError.Unknown(what))
       |
       |fn main(): Unit = {
       |  vl server = Server(port = 0)
       |  server.add(Users(Shared(Store())))
       |  server.add(Users(Shared(Store())), under = "/api/v1/")
       |  server.get("/health") { () => "ok" }
       |  server.get("/twice/{n}") { (n: Long) => n * 2 }
       |  server.get("/buy/{what}", buy)
       |  server.get("/raw") { r => r.queries }
       |  server.get("/both/{x}") { (r: Request, x: String) => "${r.target} $x" }
       |  server.get("/even/{n}") { (n: Int) =>
       |    if (n % 2 == 1) Err(HttpError(409, "odd")) else Ok(n)
       |  }
       |  fn show(method: String, target: String, body: String = "", headers: Headers = Headers()): Unit = {
       |    vl r = server.answer(Request(method, target, headers.add("Content-Type", "application/json"), body.toBytes))
       |    print("$method $target: ${r.status} ${r.headers.get("Location").getOrElse("")} ${r.text.getOrElse("?")}")
       |  }
       |  show("GET", "/health")
       |  show("GET", "/users/1")
       |  show("GET", "/users/7")
       |  show("GET", "/users/x1")
       |  show("GET", "/users")
       |  show("GET", "/users?name=Bo&limit=1&order=Down&since-day=2026-12-25")
       |  show("GET", "/users?name=Bo&limit=1x&order=Left&since-day=2026-13-25")
       |  show("GET", "/users?limit=")
       |  show("POST", "/users", "{\"name\":\"Bo\"}")
       |  show("POST", "/users", "{\"nam\":\"Bo\"}")
       |  show("POST", "/users")
       |  show("DELETE", "/users/1", headers = Headers("X-Reason" -> "old", "Cookie" -> "a=b; who=me"))
       |  show("DELETE", "/users/2")
       |  show("PUT", "/users/2/photo", "abc")
       |  show("GET", "/api/v1/users/1")
       |  show("GET", "/twice/21")
       |  show("GET", "/buy/x?count=3")
       |  show("GET", "/buy/y")
       |  show("GET", "/buy/z")
       |  show("GET", "/raw?a=b")
       |  show("GET", "/both/q?z")
       |  show("GET", "/even/1")
       |  show("GET", "/even/2")
       |}
       |""".stripMargin
  )(
    """GET /health: 200  ok""",
    """GET /users/1: 200  {"id":1,"name":"Anna"}""",
    """GET /users/7: 404  {"title":"Not Found","status":404,"detail":"there is nothing at this address"}""",
    """GET /users/x1: 400  {"title":"Bad Request","status":400,"detail":"id: expected a whole number, found \"x1\""}""",
    """None 20 Up None""",
    """GET /users: 200  [{"id":1,"name":"Anna"}]""",
    """Some(Bo) 1 Down Some(2026-12-25)""",
    """GET /users?name=Bo&limit=1&order=Down&since-day=2026-12-25: 200  []""",
    """GET /users?name=Bo&limit=1x&order=Left&since-day=2026-13-25: 400  {"title":"Bad Request","status":400,"detail":"limit: expected a whole number, found \"1x\"\norder: expected \"Up\" or \"Down\", found \"Left\"\nsince-day: this is not a Date: 2026-13-25"}""",
    """GET /users?limit=: 400  {"title":"Bad Request","status":400,"detail":"limit: this needs a value"}""",
    """POST /users: 201 /users/2 {"id":2,"name":"Bo"}""",
    """POST /users: 400  {"title":"Bad Request","status":400,"detail":"the key 'name' is missing (line 1, column 12)"}""",
    """POST /users: 400  {"title":"Bad Request","status":400,"detail":"the body is missing"}""",
    """Some(old) me""",
    """DELETE /users/1: 204  """,
    """None nobody""",
    """DELETE /users/2: 204  """,
    """PUT /users/2/photo: 200  2 has 3""",
    """GET /api/v1/users/1: 200  {"id":1,"name":"Anna"}""",
    """GET /twice/21: 200  42""",
    """GET /buy/x?count=3: 200  [3]""",
    """GET /buy/y: 503  {"title":"Service Unavailable","status":503,"detail":"closed"}""",
    """GET /buy/z: 404  {"title":"Not Found","status":404,"detail":"no z"}""",
    """GET /raw?a=b: 200  [["a","b"]]""",
    """GET /both/q?z: 200  /both/q?z q""",
    """GET /even/1: 409  {"title":"Conflict","status":409,"detail":"odd"}""",
    """GET /even/2: 200  2"""
  )

  private val shop =
    """|import jez.http.*
       |record Tea(id: Int, name: String)
       |@path("/teas")
       |class Teas(names: Vector[String]) extends Controller {
       |  @get("/{id}")
       |  fn find(id: Int): Tea+ = if (id < names.size) Some(Tea(id, names[id])) else None
       |  @post
       |  fn create(tea: Tea, isHot: Bool = true): Created[Tea] = Created(tea)
       |}
       |class Items[T](all: Vector[T]) extends Controller {
       |  @get("/first")
       |  fn first(): T = all[0]
       |  @get("/all")
       |  fn every(): Vector[T] = all
       |}
       |trait Named extends Controller { fn name: String }
       |class Health(vl name: String) extends Named {
       |  @get("/health")
       |  fn health(): String = "$name is fine"
       |}
       |""".stripMargin

  testProgram(
    "a controller whose class isn't known",
    shop +
      """|fn chosen(n: Int): Controller = if (n > 5) Health("chosen") else Items(Vector(n))
         |fn made[T](x: T): Controller = Items(Vector(x))
         |fn main(): Unit = {
         |  vl server = Server(port = 0)
         |  vl named: Named = Health("named")
         |  server.add(named)
         |  server.add(chosen(3), "/a")
         |  server.add(chosen(7), under = "/a")
         |  server.add(made("text"), under = "/b")
         |  server.add(made(Tea(1, "Mint")), under = "/c")
         |  server.add(if (server.port == 0) Health("zero") else Teas(Vector()), "/d")
         |  server.add(server.port match { case 0 => Teas(Vector("Rooibos")); case _ => Health("other") }, "/e")
         |  for (p : Vector("/health", "/a/first", "/a/health", "/b/first", "/b/all", "/c/first", "/d/health", "/e/teas/0"))
         |    print("$p ${server.answer(Request("GET", p)).text.getOrElse("?")}")
         |}
         |""".stripMargin
  )(
    "/health named is fine",
    "/a/first 3",
    "/a/health chosen is fine",
    "/b/first text",
    """/b/all ["text"]""",
    """/c/first {"id":1,"name":"Mint"}""",
    "/d/health zero is fine",
    """/e/teas/0 {"id":0,"name":"Rooibos"}"""
  )

  testProgram(
    "a list of controllers is the same as one after the other",
    shop +
      """|fn main(): Unit = {
         |  vl (one, other) = (Server(port = 0), Server(port = 0))
         |  one.add(Teas(Vector("Mint")))
         |  one.add(Items(Vector(1, 2)))
         |  one.add(Health("shop"))
         |  one.add(Health("shop"), under = "/api")
         |  vl all: List[Controller] = List(Health("shop"))
         |  other.add(List(Teas(Vector("Mint")), Items(Vector(1, 2)), Health("shop")))
         |  other.add(all, under = "/api")
         |  other.add(List[Controller]())
         |  for (s : Vector(one, other)) s.openApi("Shop")
         |  fn answers(s: Server): Vector[String] =
         |    Vector("/teas/0", "/teas/1", "/teas/x", "/first", "/all", "/health", "/api/health", "/api/first", "/openapi.json").map { p =>
         |      vl r = s.answer(Request("GET", p))
         |      "${r.status} ${r.text}"
         |    }
         |  print(answers(one) == answers(other))
         |  answers(other).take(8).foreach(a => print(a))
         |  vl api = answers(other)[8]
         |  print(Vector("\"/teas/{id}\"", "\"/api/health\"", "\"Items\"", "\"isHot\"").map(part => api.contains(part)))
         |}
         |""".stripMargin
  )(
    "true",
    """200 Ok({"id":0,"name":"Mint"})""",
    """404 Ok({"title":"Not Found","status":404,"detail":"there is nothing at this address"})""",
    """400 Ok({"title":"Bad Request","status":400,"detail":"id: expected a whole number, found \"x\""})""",
    "200 Ok(1)",
    "200 Ok([1,2])",
    "200 Ok(shop is fine)",
    "200 Ok(shop is fine)",
    """404 Ok({"title":"Not Found","status":404,"detail":"there is nothing at this address"})""",
    "Vector(true, true, true, true)"
  )

  test("the same route in two controllers of a list") {
    val source = shop + "fn main(): Unit = Server(port = 0).add(List(Health(\"a\"), Teas(Vector()), Health(\"b\")))"
    for mode <- BuildMode.values; outcome <- runWith(source, mode, List(1)) do
      assertEquals((outcome.status, outcome.errors.linesIterator.next()), (1, "test.jez:18:3: GET /health is there twice"))
  }

  private def wrong(name: String)(program: String)(messages: String*)(using munit.Location): Unit =
    test(s"error: $name") {
      val start = "import jez.http.*\nrecord User(id: Int)\n"
      val source = start + program.stripMargin + (if program.contains("fn main") then "" else "\nfn main(): Unit = ()")
      val error = inFolder(folder => Compiler().compile("a.jez", source, BuildMode.Development, folder.resolve("program"))).swap.toOption.getOrElse("")
      assertEquals(error.split("\n\n").toList.map(_.linesIterator.nextOption().getOrElse("").stripPrefix("a.jez:")), messages.toList)
    }

  private def controller(methods: String): String = s"@path(\"/users\")\nclass Users extends Controller {\n$methods\n}"
  private def route(call: String): String = s"fn main(): Unit = {\n  vl server = Server()\n  $call\n}"

  wrong("a path that doesn't fit the parameters")(controller("""  @get("/{id}/{x}")\n  fn a(id: Int): Int = id\n  @get("/{who}")\n  fn b(who: User): Int = 1""".replace("\\n", "\n")))(
    "5:3: the path has '{x}', but the function has no parameter with this name",
    "7:3: 'who' can't be a User, because it comes from the path"
  )

  wrong("wrong bodies")(controller("  @get\n  fn a(user: User): Int = 1\n  @post\n  fn b(a: User, b: Vector[Int]): Int = 1\n  @put\n  fn c(f: Int => Int): Int = 1"))(
    "5:3: 'user' would be the body, because it is a User, but a GET request has none",
    "7:3: 'a' and 'b' would both be the body, and a request has only one",
    "9:3: 'f' can't be read from the body, because it is a function"
  )

  wrong("results that can't be sent")(controller("  @get\n  fn a(): Int => Int = x => x\n  @post\n  fn b(): Result[Int, Error] = Ok(1)"))(
    "5:3: Int => Int can't be the answer of a route, because it is a function",
    "7:3: the error Error needs 'fn status: Int', which is the status of the answer"
  )

  wrong("the same route twice")(controller("  @get(\"/{a}\")\n  fn a(a: Int): Int = 1\n  @get(\"/{b}\")\n  fn b(b: Int): Int = 1\n  @post(\"/{b}\")\n  fn c(b: Int): Int = 1"))(
    "7:3: 'b' has the same route as 'a'"
  )

  wrong("methods that can't be routes")(controller("  @get(\"/a\")\n  private fn a(): Int = 1\n  @get(\"/b\")\n  fn b[T](): Int = 1\n  @get(\"c\")\n  fn c(): Int = 1\n  @get(\"/d\")\n  @post(\"/d\")\n  fn d(): Int = 1"))(
    "5:3: 'a' can't be private, because the server calls it",
    "7:3: 'b' can't have type parameters, because a request doesn't say what they are",
    "9:3: the path 'c' has to start with '/'",
    "12:3: a function can't have both '@get' and '@post'"
  )

  wrong("a class that isn't a controller")("class A {\n  @get(\"/a\")\n  fn a(): Int = 1\n}\n@get(\"/b\")\nfn b(): Int = 1")(
    "4:3: a route needs a class that extends Controller, from 'jez.http'",
    "7:1: a route needs a class that extends Controller, from 'jez.http'"
  )

  wrong("wrong functions for a server")(route("""server.get("/{id}") { () => 1 }
                                               |  server.get("/a") { (x, y) => 1 }
                                               |  server.get("/a", 5)
                                               |  server.add(User(1))
                                               |  vl path = "/{a}"
                                               |  server.get(path) { (a: Int) => a }""".stripMargin))(
    "5:23: the path has '{id}', but the function has no parameter with this name",
    "6:23: can't tell the type of 'x'. Write it, as in '(x: Int) => ...'",
    "6:26: can't tell the type of 'y'. Write it, as in '(y: Int) => ...'",
    "7:20: a route needs a function, not an Int",
    "8:3: 'add' needs a class that extends Controller, not a User",
    "10:20: the path has to be written here, so that it is clear where 'a' comes from"
  )

  wrong("types that can't be controllers")(
    "class Empty extends Controller\nrecord Tea(id: Int) extends Controller\nobject All extends Controller\ntrait Fine extends Controller"
  )(
    "3:1: 'Empty' has no routes. They need an annotation, such as '@get(\"/users\")'",
    "4:1: only a class can be a controller, and 'Tea' is none",
    "5:1: only a class can be a controller, and 'All' is none"
  )

  wrong("wrong lists of controllers")(
    controller("  @get\n  fn a(): Int = 1") + "\n" + route("server.add(Vector(Users()))\n  server.add(List(1))\n  server.add(List(1).map(n => n))")
  )(
    "10:3: 'add' needs a controller or a List of them, not a Vector[Users]",
    "11:19: expected Controller, found Int",
    "12:3: 'add' needs a controller or a List of them, not a List[Int]"
  )

  wrong("a route that doesn't fit what a type parameter stands for")(
    "class Items[T](all: Vector[T]) extends Controller {\n  @get(\"/one\")\n  fn one(): T = all[0]\n}\n" + route("server.add(Items(Vector((x: Int) => x)))")
  )("4:3: Int => Int can't be the answer of a route, because it is a function, in Items[Int => Int]")

  wrong("a controller with changeable data")(
    controller("  mt count = 0\n  @get\n  fn next(): Int = {\n    count += 1\n    count\n  }") + "\n" + route("server.add(Users())")
  )("6:3: a route of a Server can't use 'Users', because 'count' of Users can change")

  test("a controller and a client, also without races") {
    val source =
      """|import jez.http.*
         |
         |record Count(name: String, value: Int)
         |class Counts {
         |  mt all = Map[String, Int]()
         |}
         |
         |@path("/counts/{name}")
         |class Counting(counts: Shared[Counts]) extends Controller {
         |  @get
         |  fn read(name: String): Count+ = counts.use { c => c.all.get(name) }.map(n => Count(name, n))
         |  @post
         |  fn add(name: String, by: Int = 1): Count = {
         |    vl now = counts.use { c =>
         |      c.all = c.all.updated(name, c.all.get(name).getOrElse(0) + by)
         |      c.all[name]
         |    }
         |    Count(name, now)
         |  }
         |}
         |
         |fn made(): () => String = {
         |  print("made once")
         |  () => "fine"
         |}
         |
         |fn work(client: Client, n: Int): Result[Int, HttpError] = {
         |  for (i : 0 until 20) client.post("/counts/a%20b?by=$n", 0)?
         |  Ok(client.get("/counts/x").mapErr(e => e.status) match { case Err(status) => status; case Ok(_) => 0 })
         |}
         |
         |fn main(): Result[Unit, Error] = {
         |  vl server = Server(port = 0)
         |  server.add(Counting(Shared(Counts())))
         |  server.get("/fine", made())
         |  vl client = Client("http://${server.open()?}")
         |  vl running = Future { server.run() }
         |  vl all = (1 to 6).map(n => Future { work(client, n) })
         |  print(all.map(f => f.await()).distinct)
         |  print(client.get("/counts/a%20b").json[Count]())
         |  print("${client.get("/fine")?.text} ${client.get("/fine")?.text}")
         |  server.stop()
         |  running.await()?
         |  Ok(())
         |}
         |""".stripMargin
    val expected = Outcome(0, "made once\nVector(Ok(404))\nOk(Count(a b, 420))\nOk(fine) Ok(fine)\n", "")
    for mode <- BuildMode.values; outcome <- runWith(source, mode, List(1, 4)) do assertEquals(outcome, expected)
    for outcome <- runWith(source, BuildMode.Release, List(4), List("-fsanitize=thread")) do assertEquals(outcome, expected)
  }
