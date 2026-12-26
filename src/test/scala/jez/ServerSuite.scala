package jez

import java.net.{InetAddress, ServerSocket}
import java.nio.charset.StandardCharsets.ISO_8859_1
import java.util.concurrent.ConcurrentLinkedQueue

import scala.jdk.CollectionConverters.*
import scala.util.Using

import jez.lower.BuildMode

/** Servers with routes, and clients that keep connections. */
class ServerSuite extends WorkerChecks:

  testProgram(
    "routes",
    """|import jez.http.*
       |
       |fn named(name: String): Request => Response = r => Response.ofText("$name ${r.params}")
       |
       |fn main(): Unit = {
       |  vl server = Server()
       |  server.get("/{rest*}", named("all"))
       |  server.get("/a/{x}/c", named("x"))
       |  server.get("/a/b/{y}", named("y"))
       |  server.get("/a/b/d", named("d"))
       |  server.get("/a/{other}", named("other"))
       |  server.put("/a/b/d", named("put"))
       |  server.get("/files/{path*}", named("files"))
       |  server.post("/only", named("only"))
       |  server.route("PURGE", "/only", named("purge"))
       |  fn show(method: String, target: String): Unit = {
       |    vl r = server.answer(Request(method, target))
       |    print("$method $target: ${r.status} ${r.headers.get("Allow").getOrElse("")} ${r.text.getOrElse("?")}")
       |  }
       |  for (path : "/ /a /a/b /a/b/ /a/b/c /a/b/d /a/b/e /a/q/c /a/q/d /files/x/y%20z?q http://host/a/1?b http://host".split(" ")) show("GET", path)
       |  for (path : "/a/b/d /a/q/c /only".split(" ")) show("PUT", path)
       |  show("HEAD", "/a/b/d")
       |  show("PURGE", "/only")
       |  show("OPTIONS", "/a/b/d")
       |  show("OPTIONS", "*")
       |  for (path : "/a/%2 /a/%zz /a/%00 /a/%0a /a/%ff /a/.. /a/%2E%2e/c /./a /files/a%2Fb /a/1%2F2 /%61/b/%64 a".split(" ")) show("GET", path)
       |}
       |""".stripMargin
  )(
    "GET /: 200  all Map(rest -> )",
    "GET /a: 200  all Map(rest -> a)",
    "GET /a/b: 200  other Map(other -> b)",
    "GET /a/b/: 200  all Map(rest -> a/b/)",
    "GET /a/b/c: 200  y Map(y -> c)",
    "GET /a/b/d: 200  d Map()",
    "GET /a/b/e: 200  y Map(y -> e)",
    "GET /a/q/c: 200  x Map(x -> q)",
    "GET /a/q/d: 200  all Map(rest -> a/q/d)",
    "GET /files/x/y%20z?q: 200  files Map(path -> x/y z)",
    "GET http://host/a/1?b: 200  other Map(other -> 1)",
    "GET http://host: 200  all Map(rest -> )",
    "PUT /a/b/d: 200  put Map()",
    """PUT /a/q/c: 405 GET, HEAD, OPTIONS {"title":"Method Not Allowed","status":405,"detail":"this address only knows GET, HEAD, OPTIONS"}""",
    """PUT /only: 405 GET, HEAD, OPTIONS, POST, PURGE {"title":"Method Not Allowed","status":405,"detail":"this address only knows GET, HEAD, OPTIONS, POST, PURGE"}""",
    "HEAD /a/b/d: 200  d Map()",
    "PURGE /only: 200  purge Map()",
    "OPTIONS /a/b/d: 204 GET, HEAD, OPTIONS, PUT ",
    "OPTIONS *: 204  ",
    wrong("/a/%2"),
    wrong("/a/%zz"),
    wrong("/a/%00"),
    wrong("/a/%0a"),
    wrong("/a/%ff"),
    wrong("/a/.."),
    wrong("/a/%2E%2e/c"),
    wrong("/./a"),
    wrong("/files/a%2Fb"),
    "GET /a/1%2F2: 200  other Map(other -> 1/2)",
    "GET /%61/b/%64: 200  d Map()",
    wrong("a")
  )

  private def wrong(path: String): String = s"""GET $path: 400  {"title":"Bad Request","status":400,"detail":"the path is wrong"}"""

  test("wrong routes") {
    val wrong = List(
      """server.get("a", ok)""" -> "the path 'a' has to start with '/'",
      """server.get("/{a}/{a}", ok)""" -> "the path '/{a}/{a}' has 'a' twice",
      """server.get("/{a*}/b", ok)""" -> "'{a*}' can only be the last part of the path '/{a*}/b'",
      """server.get("/{}", ok)""" -> "'{}' in the path '/{}' needs a name",
      """server.get("/x{a}", ok)""" -> "'x{a}' in the path '/x{a}' can only be a name in '{}' or a text, not both",
      """server.get("/a?b", ok)""" -> "the path '/a?b' can't have '?', '#' or '%'",
      """server.route("A B", "/", ok)""" -> "'A B' is not a method of HTTP"
    )
    // The compiler sees what is written in the call, and the running program anything else.
    for (call, message) <- wrong do
      def program(call: String) = s"import jez.http.*\n\nfn ok(r: Request): Response = Response(200)\nfn main(): Unit = {\n  vl server = Server()\n  $call\n}\n"
      if !call.contains("A B") then
        val error = inFolder(folder => Compiler().compile("a.jez", program(call), BuildMode.Development, folder.resolve("program"))).swap.toOption.get
        assert(error.contains(message), error)
      val outcome = run(program(call.replace("\", ok", "\".trim, ok")), BuildMode.Development)
      assertEquals(outcome.status != 0, true)
      assert(outcome.errors.contains(message), outcome.errors)
    val twice = run("import jez.http.*\n\nfn ok(r: Request): Response = Response(200)\nfn main(): Unit = {\n  vl server = Server()\n  server.get(\"/{a}\", ok)\n  server.get(\"/{b}\", ok)\n}\n", BuildMode.Development)
    assert(twice.errors.contains("GET /{b} is there twice, also as /{a}"), twice.errors)
  }

  test("a route can't use changeable data") {
    val source = "import jez.http.*\n\nfn main(): Unit = {\n  vl seen = MtMap[String, Int]()\n  vl server = Server()\n  server.get(\"/\") { r =>\n    seen[\"a\"] = 1\n    Response(200)\n  }\n  server.run()\n}\n"
    val error = inFolder(folder => Compiler().compile("a.jez", source, BuildMode.Development, folder.resolve("program"))).swap.toOption.get
    assert(error.contains(":6:3: a route of a Server can't use 'seen', because the content of MtMap[String, Int] can change"), error)
  }

  testProgram(
    "parts of requests",
    """|import jez.http.*
       |
       |record New(name: String, age: Int)
       |
       |fn main(): Unit = {
       |  vl r = Request("GET", "/a?x=1+2&%C3%A4=%26&&flag&x=3&bad=%zz%ff")
       |  print(r.queries)
       |  print("${r.query("x")} ${r.query("ä")} ${r.query("flag")} ${r.query("y")} ${r.queryText}")
       |  print("${Url.encode("a b/ä&=+~")} ${Url.decode("a%20b+%2f")} ${Url.query("a b" -> "1&2", "c" -> "")}")
       |  fn read(kind: String, body: String): Unit = print(Request("POST", "/", Headers("Content-Type" -> kind), body.toBytes).json[New]())
       |  read("application/json", "{\"name\":\"Bo\",\"age\":3}")
       |  read("Application/JSON; charset=utf-8", "{\"name\":\"Bo\",\"age\":3}")
       |  read("application/merge-patch+json", "{\"name\":\"Bo\",\"age\":3}")
       |  read("text/plain", "{\"name\":\"Bo\",\"age\":3}")
       |  read("application/json", "{\"name\":1,\"age\":\"x\"}")
       |  read("application/json", "")
       |  vl answer = Response.ofJson(New("Bo", 3), 201)
       |  print("${answer.status} ${answer.headers} ${answer.text} ${answer.json[New]()}")
       |  print(HttpError(0, "gone").toResponse.status)
       |}
       |""".stripMargin
  )(
    "Vector((x, 1 2), (ä, &), (flag, ), (x, 3), (bad, %zz%ff))",
    "Some(1 2) Some(&) Some() None x=1+2&%C3%A4=%26&&flag&x=3&bad=%zz%ff",
    "a%20b%2F%C3%A4%26%3D%2B~ a b+/ a%20b=1%262&c=",
    "Ok(New(Bo, 3))",
    "Ok(New(Bo, 3))",
    "Ok(New(Bo, 3))",
    "Err(HttpError(415, the body needs the 'Content-Type' application/json))",
    "Err(HttpError(400, name: expected a text, found 1 (line 1, column 9)",
    "age: expected a whole number, found \"x\" (line 1, column 17)))",
    "Err(HttpError(400, the text ends in the middle of a value (line 1, column 1)))",
    """201 Headers(Content-Type: application/json) Ok({"name":"Bo","age":3}) Ok(New(Bo, 3))""",
    "500"
  )

  /** A server that gives fixed answers. For each connection, `answers` has those to
    * its requests, and then it closes. It gives back what it was asked: 'connection request'.
    */
  private def withAnswers(answers: List[List[String]])(use: Int => Unit): List[String] =
    val asked = ConcurrentLinkedQueue[String]()
    Using.resource(ServerSocket(0, 50, InetAddress.getByName("127.0.0.1"))) { listener =>
      val thread = Thread(() =>
        for (forOne, index) <- answers.zipWithIndex do
          Using.resource(listener.accept()) { socket =>
            socket.setSoTimeout(5000)
            for answer <- forOne do
              val text = StringBuilder()
              while !text.endsWith("\r\n\r\n") && { val c = socket.getInputStream.read(); if c >= 0 then text += c.toChar; c >= 0 } do ()
              val length = "Content-Length: (\\d+)".r.findFirstMatchIn(text).fold(0)(_.group(1).toInt)
              text ++= String(socket.getInputStream.readNBytes(length), ISO_8859_1)
              asked.add(s"$index ${text.toString.replace(s":${listener.getLocalPort}", "").replace("\r\n", "|")}")
              if answer == "wait" then Thread.sleep(1500)
              else
                socket.getOutputStream.write(answer.replace("PORT", listener.getLocalPort.toString).getBytes(ISO_8859_1))
                socket.getOutputStream.flush()
          }
      )
      thread.setDaemon(true)
      thread.start()
      use(listener.getLocalPort)
      thread.join(10000)
    }
    asked.asScala.toList

  private def ok(body: String, headers: String = ""): String = s"HTTP/1.1 200 OK\r\n${headers}Content-Length: ${body.length}\r\n\r\n$body"
  private def moved(status: Int, to: String): String = s"HTTP/1.1 $status Moved\r\nLocation: $to\r\nContent-Length: 0\r\n\r\n"

  /** Runs these lines with a `Client` with the name 'c'. */
  private def client(port: Int, lines: String, options: String): String =
    s"""|import jez.http.*
        |import jez.time.*
        |
        |fn show(r: Result[Response, HttpError]): Unit = r match {
        |  case Ok(a)  => print("$${a.status} $${a.text.getOrElse("?")}")
        |  case Err(e) => print("$${e.status} $${e.response.map(a => a.text.getOrElse("?"))}")
        |}
        |fn main(): Unit = {
        |  vl c = Client("http://127.0.0.1:$port/base/"$options)
        |  $lines
        |}
        |""".stripMargin

  private def checkClient(answers: List[List[String]], lines: String, options: String = "")(output: String*)(requests: String*)(using munit.Location): Unit =
    for mode <- BuildMode.values do
      val asked = withAnswers(answers)(port => assertEquals(run(client(port, lines, options), mode), Outcome(0, output.map(_ + "\n").mkString, "")))
      assertEquals(asked, requests.toList)

  private val base = "Host: 127.0.0.1|User-Agent: jez|Accept-Encoding: gzip"

  test("a client uses connections again") {
    checkClient(List(List(ok("a"), ok("b"), "HTTP/1.1 404 Not Found\r\nContent-Length: 4\r\n\r\nnone")), """show(c.get("x")); show(c.get("/y", Vector("q" -> "ä 1"))); show(c.delete("z"))""")(
      "200 a",
      "200 b",
      "404 Some(none)"
    )(s"0 GET /base/x HTTP/1.1|$base||", s"0 GET /base/y?q=%C3%A4%201 HTTP/1.1|$base||", s"0 DELETE /base/z HTTP/1.1|$base||")
  }

  test("a connection that the server has closed isn't used again") {
    // Whether the client sees the end before or after it has sent something, only a request that can be repeated is.
    checkClient(List(List(ok("a")), List(ok("b"))), """show(c.get("x")); sleep(50.milliseconds); show(c.post("y", Vector(1)))""")("200 a", "200 b")(
      s"0 GET /base/x HTTP/1.1|$base||",
      s"1 POST /base/y HTTP/1.1|Content-Length: 3|Content-Type: application/json|$base||[1]"
    )
    checkClient(List(List(ok("a"), ""), List(ok("b"))), """show(c.get("x")); show(c.get("y"))""")("200 a", "200 b")(
      s"0 GET /base/x HTTP/1.1|$base||",
      s"0 GET /base/y HTTP/1.1|$base||",
      s"1 GET /base/y HTTP/1.1|$base||"
    )
    checkClient(List(List(ok("a"), "")), """show(c.get("x")); show(c.post("y", 1))""")("200 a", "0 None")(
      s"0 GET /base/x HTTP/1.1|$base||",
      s"0 POST /base/y HTTP/1.1|Content-Length: 1|Content-Type: application/json|$base||1"
    )
  }

  test("redirects") {
    val headers = """, headers = Headers("Authorization" -> "secret")"""
    checkClient(List(List(moved(302, "/new?a"), ok("a"), moved(307, "other"), ok("b"))), """show(c.post("x", 1)); show(c.post("y", 2))""", headers)("200 a", "200 b")(
      s"0 POST /base/x HTTP/1.1|Content-Length: 1|Content-Type: application/json|Authorization: secret|$base||1",
      s"0 GET /new?a HTTP/1.1|Authorization: secret|$base||",
      s"0 POST /base/y HTTP/1.1|Content-Length: 1|Content-Type: application/json|Authorization: secret|$base||2",
      s"0 POST /base/other HTTP/1.1|Content-Length: 1|Content-Type: application/json|Authorization: secret|$base||2"
    )
    // 'localhost' is another server.
    checkClient(List(List(moved(301, "http://localhost:PORT/a")), List(ok("a"))), """show(c.get("x", headers = Headers("Cookie" -> "mine", "X" -> "1")))""", headers)("200 a")(
      s"0 GET /base/x HTTP/1.1|Cookie: mine|X: 1|Authorization: secret|$base||",
      "1 GET /a HTTP/1.1|X: 1|Host: localhost|User-Agent: jez|Accept-Encoding: gzip||"
    )
    checkClient(List(List(moved(302, "/a"), moved(302, "/a"))), """show(c.get("x"))""", ", redirects = 1")("502 Some()")(
      s"0 GET /base/x HTTP/1.1|$base||",
      s"0 GET /a HTTP/1.1|$base||"
    )
    checkClient(List(List(moved(302, "/a"))), """show(c.get("x"))""", ", redirects = 0")("302 ")(s"0 GET /base/x HTTP/1.1|$base||")
    checkClient(List(List(moved(302, "https://127.0.0.1/"))), """show(c.get("x"))""")("0 None")(s"0 GET /base/x HTTP/1.1|$base||")
  }

  test("where a redirect leads") {
    // The examples of RFC 3986, 5.4, for the address http://a/b/c/d;p?q
    val cases = List(
      "g" -> "/b/c/g", "./g" -> "/b/c/g", "g/" -> "/b/c/g/", "/g" -> "/g", "//127.0.0.1:PORT/g" -> "/g", "?y" -> "/b/c/d;p?y", "g?y" -> "/b/c/g?y",
      "#s" -> "/b/c/d;p?q", "g#s" -> "/b/c/g", "g?y#s" -> "/b/c/g?y", ";x" -> "/b/c/;x", "g;x" -> "/b/c/g;x", "g;x?y#s" -> "/b/c/g;x?y", "" -> "/b/c/d;p?q",
      "." -> "/b/c/", "./" -> "/b/c/", ".." -> "/b/", "../" -> "/b/", "../g" -> "/b/g", "../.." -> "/", "../../" -> "/", "../../g" -> "/g",
      "../../../g" -> "/g", "../../../../g" -> "/g", "/./g" -> "/g", "/../g" -> "/g", "g." -> "/b/c/g.", ".g" -> "/b/c/.g", "g.." -> "/b/c/g..", "..g" -> "/b/c/..g",
      "./../g" -> "/b/g", "./g/." -> "/b/c/g/", "g/./h" -> "/b/c/g/h", "g/../h" -> "/b/c/h", "g;x=1/./y" -> "/b/c/g;x=1/y", "g;x=1/../y" -> "/b/c/y",
      "g?y/./x" -> "/b/c/g?y/./x", "g?y/../x" -> "/b/c/g?y/../x", "g#s/../x" -> "/b/c/g",
      // Dots with '%', and what isn't in the RFC
      "%2e%2E/g" -> "/b/g", ".%2e/%2e/g" -> "/b/g", "g%2eh" -> "/b/c/g%2eh", "http://127.0.0.1:PORT/x/../y?z/../a#b" -> "/y?z/../a", "HTTP://127.0.0.1:PORT" -> "/", "x//y" -> "/b/c/x//y"
    )
    val answers = cases.flatMap((location, _) => List(moved(302, location), ok("a")))
    val requests = cases.flatMap((_, target) => List(s"0 GET /b/c/d;p?q HTTP/1.1|$base||", s"0 GET $target HTTP/1.1|$base||"))
    checkClient(List(answers), s"for (_ : 0 until ${cases.size}) c.get(c.base.replace(\"/base/\", \"/b/c/d;p?q\"))")()(requests*)
    // These lead nowhere.
    val nowhere = List("mailto:a@b", "http:g", "ftp://127.0.0.1/a")
    checkClient(List(nowhere.map(moved(302, _))), """for (_ : 0 until 3) show(c.get("x"))""")("0 None", "0 None", "0 None")(List.fill(3)(s"0 GET /base/x HTTP/1.1|$base||")*)
  }

  test("paths behind the base of a client") {
    val cases = List("x" -> "/base/x", "/x" -> "/base/x", "" -> "/base", "?a=1" -> "/base?a=1", "x?a/../b" -> "/base/x?a/../b", "#s" -> "/base", "x#s" -> "/base/x", "../x" -> "/x", "a/./b/../c" -> "/base/a/c")
    checkClient(List(cases.map(_ => ok("a"))), s"for (p : Vector(${cases.map(one => s"\"${one._1}\"").mkString(", ")})) c.get(p)")()(cases.map((_, target) => s"0 GET $target HTTP/1.1|$base||")*)
    val key = """vl k = Client(c.base + "?key=1"); k.get(""); k.get("x"); k.get("?b=2#s"); k.get("x#s", Vector("b" -> "3"))"""
    checkClient(List(List.fill(4)(ok("a"))), key)()(List("/base?key=1", "/base/x", "/base?b=2", "/base/x?b=3").map(target => s"0 GET $target HTTP/1.1|$base||")*)
  }

  test("methods and bodies after a redirect") {
    def sent(number: Int, method: String, target: String, body: Boolean) =
      if body then s"$number $method $target HTTP/1.1|Content-Length: 1|Content-Type: application/json|$base||1" else s"$number $method $target HTTP/1.1|$base||"
    val all = List(301, 302, 303, 307, 308)
    val answers = all.flatMap(status => List.fill(4)(List(moved(status, "/a"), ok("a"))).flatten)
    val requests = all.flatMap { status =>
      List(
        sent(0, "POST", "/base/x", true), if status > 303 then sent(0, "POST", "/a", true) else sent(0, "GET", "/a", false),
        sent(0, "PUT", "/base/x", true), if status == 303 then sent(0, "GET", "/a", false) else sent(0, "PUT", "/a", true),
        sent(0, "DELETE", "/base/x", false), sent(0, if status == 303 then "GET" else "DELETE", "/a", false),
        sent(0, "GET", "/base/x", false), sent(0, "GET", "/a", false)
      )
    }
    checkClient(List(answers), """for (_ : 0 until 5) { c.post("x", 1); c.put("x", 1); c.delete("x"); c.get("x") }""")()(requests*)
  }

  test("the time limit is for all of a request") {
    val lines = """vl w = Stopwatch(); show(c.get("x")); print(w.elapsed > 290.milliseconds && w.elapsed < 1200.milliseconds)"""
    checkClient(List(List("wait")), lines, ", timeout = 300.milliseconds")("504 None", "true")(s"0 GET /base/x HTTP/1.1|$base||")
    checkClient(List(List("HTTP/1.1 200 OK\r\nContent-Length: 5\r\n\r\nab", "wait")), lines, ", timeout = 300.milliseconds")("504 None", "true")(s"0 GET /base/x HTTP/1.1|$base||", "0 ")
  }

  testProgram(
    "wrong addresses",
    """|import jez.http.*
       |
       |fn main(): Unit =
       |  for (address : Vector("", "a", "ftp://a", "http://", "http://a:b/", "http://a:0/", "http://a:70000", "http://u:p@a/", "http://[::1", "https://a:b", "http://a b/"))
       |    print(Client().get(address))
       |""".stripMargin
  )(
    "Err(HttpError(0, '' is not an address such as http://example.com/path))",
    "Err(HttpError(0, 'a' is not an address such as http://example.com/path))",
    "Err(HttpError(0, 'ftp://a' is not an address such as http://example.com/path))",
    "Err(HttpError(0, 'http://' is not an address such as http://example.com/path))",
    "Err(HttpError(0, 'http://a:b/' is not an address such as http://example.com/path))",
    "Err(HttpError(0, 'http://a:0/' is not an address such as http://example.com/path))",
    "Err(HttpError(0, 'http://a:70000' is not an address such as http://example.com/path))",
    "Err(HttpError(0, 'http://u:p@a/' is not an address such as http://example.com/path))",
    "Err(HttpError(0, 'http://[::1' is not an address such as http://example.com/path))",
    "Err(HttpError(0, 'https://a:b' is not an address such as http://example.com/path))",
    "Err(HttpError(0, 'http://a b/' is not an address such as http://example.com/path))"
  )

  private val talk =
    """|import jez.http.*
       |import jez.time.*
       |
       |record User(id: Int, name: String)
       |class Store {
       |  mt users = Map[Int, User]()
       |}
       |fn ask(c: Client, n: Int): Result[Bool, HttpError] = {
       |  mt isRight = true
       |  for (i : 0 until 20) {
       |    vl user = User(n * 100 + i, "ä$n")
       |    c.put("/users/${user.id}", user)?
       |    if (c.get("/users/${user.id}").json[User]()? != user) isRight = false
       |    if (c.get("/users/x").mapErr(e => e.status) != Err(404)) isRight = false
       |  }
       |  Ok(isRight)
       |}
       |fn start(): Result[(Server, Client), Error] = {
       |  vl store = Shared(Store())
       |  vl server = Server(port = 0)
       |  server.put("/users/{id}") { r => r.json[User]() match {
       |    case Err(e)   => e.toResponse
       |    case Ok(user) =>
       |      store.use { s => s.users = s.users.updated(user.id, user) }
       |      Response(204)
       |  } }
       |  server.get("/users/{id}") { r =>
       |    vl id = r.params["id"].toInt.getOrElse(-1)
       |    store.use { s => s.users.get(id) } match {
       |      case Some(user) => Response.ofJson(user)
       |      case None       => HttpError(404, "no user").toResponse
       |    }
       |  }
       |  vl address = server.open()?
       |  Ok((server, Client("http://$address")))
       |}
       |""".stripMargin

  test("servers and clients together") {
    val source = talk +
      """|fn main(): Result[Unit, Error] = {
         |  vl (server, client) = start()?
         |  vl work = Future { server.run() }
         |  vl all = (1 to 8).map(n => Future { ask(client, n) })
         |  print(all.map(f => f.await()))
         |  server.stop()
         |  print(work.await())
         |  print(client.get("/users/100").isOk)
         |  Ok(())
         |}
         |""".stripMargin
    val expected = Outcome(0, s"Vector(${List.fill(8)("Ok(true)").mkString(", ")})\nOk(())\nfalse\n", "")
    for mode <- BuildMode.values; outcome <- runWith(source, mode, List(1, 4)) do assertEquals(outcome, expected)
    for outcome <- runWith(source, BuildMode.Release, List(4), List("-fsanitize=thread")) do assertEquals(outcome, expected)
  }

  test("nothing leaks, wherever the work is cancelled") {
    val source = talk.replace("until 20", "until 2") +
      """|fn main(): Result[Unit, Error] = {
         |  vl (server, client) = start()?
         |  vl work = Future { server.run().isOk }
         |  vl all = (1 to 2).map(n => Future { ask(client, n).isOk })
         |  sleep(20.milliseconds)
         |  Ok(())
         |}
         |""".stripMargin
    val outcomes = runWith(source, BuildMode.Development, List(1, 4), environments = (0 to 80).map(at => Map("JEZ_CANCEL_AT" -> at.toString)).toList)
    assertEquals(outcomes.distinct, List(Outcome(0, "", "")))
  }
