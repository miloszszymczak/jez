package jez

import java.net.Socket
import java.nio.charset.StandardCharsets.ISO_8859_1
import java.nio.file.Path
import java.util.concurrent.TimeUnit

import scala.util.Using

import jez.lower.BuildMode

/** Bodies of requests and answers as streams. */
class BodySuite extends WorkerChecks, Certificates:

  private val routes =
    """|vl limits = HttpLimits(bodySize = 1000L, idle = 1.seconds)
       |fn routes(server: Server): Unit = {
       |  server.post("/size") { (body: Stream[Bytes]) => body.foldLeft(0, (n, b) => n + b.size).map(n => "$n").mapErr(e => HttpError(400, e.message)) }
       |  server.post("/echo") { (body: Stream[Bytes]) => body }
       |  server.post("/some") { (body: Stream[Bytes]) => "${body.headOption().map(b => b.isEmpty)}" }
       |  server.post("/none") { (body: Stream[Bytes]) => "none" }
       |  server.post("/twice") { (body: Stream[Bytes]) => "${body.toVector().isOk} ${body.toVector().mapErr(e => e.message)}" }
       |  server.post("/orders") { (orders: Stream[Order]) => orders.map(o => Order(o.id * 2, o.name)) }
       |  server.post("/sum") { (orders: Stream[Order]) => orders.foldLeft(0, (n, o) => n + o.id).map(n => "$n").mapErr(e => HttpError(400, e.message)) }
       |  server.get("/numbers") { (n: Int) => Stream.iterate(1, i => i + 1).take(n).map(i => Order(i, "o")) }
       |  server.get("/events") { () => Stream.iterate(1, i => i + 1).map(i => Event("$i", id = "$i")) }
       |  server.get("/refused") { () => Response.ofStream(Stream.iterate(long(60000).toBytes, b => b), "text/plain", 403) }
       |  server.get("/broken") { () => Stream("a".toBytes) + Stream.failed[Bytes](HttpError(500, "no")) }
       |  server.post("/whole") { r => Response.ofText("${r.body.size} ${r.stream.foldLeft(0, (n, b) => n + b.size)}") }
       |}""".stripMargin

  private def source(isSecure: Boolean): String = program(
    s"""|vl server = Server(port = 0, limits = limits${if isSecure then s", certificate = Some(${certificate("good")})" else ""})
        |routes(server)
        |vl port = server.open()?.port
        |vl running = Future { server.run() }
        |vl c = Client("${if isSecure then "https" else "http"}://localhost:$$port", trust = ${if isSecure then s"Some($trust)" else "None"}, timeout = 5.seconds)
        |vl part = long(1000).toBytes
        |vl large = Stream.iterate(part, p => p).take(3000)
        |show(c.send(Request.ofStream("POST", "/size", large)))
        |show(c.send(Request("POST", "/size", Headers(), long(500000).toBytes)))
        |show(c.send(Request("POST", "/size")))
        |show(c.send(Request("POST", "/some", Headers(), long(500000).toBytes)))
        |show(c.send(Request("POST", "/none", Headers(), long(100).toBytes)))
        |print(c.send(Request("POST", "/twice", Headers(), "ab".toBytes)).map(r => r.text))
        |show(c.send(Request("POST", "/whole", Headers(), long(700).toBytes)))
        |show(c.send(Request.ofStream("POST", "/whole", large)).map(r => Response(r.status)))
        |print(c.stream(Request.ofStream("POST", "/echo", large.take(900)))?.stream.foldLeft(0, (n, b) => n + b.size))
        |vl orders = Stream(Order(1, "a"), Order(2, "b"))
        |print(c.stream(Request.ofJsonStream("POST", "/orders", orders))?.jsonStream[Order]().toVector())
        |show(c.send(Request.ofJsonStream("POST", "/sum", orders)))
        |show(c.send(Request.ofStream("POST", "/sum", orders.map(o => "{\\n".toBytes), "application/jsonl")).map(r => Response(r.status)))
        |show(c.send(Request("POST", "/sum", Headers(), "{}".toBytes)).map(r => Response(r.status)))
        |print(c.send(Request.ofStream("POST", "/size", large.take(2) + Stream.failed[Bytes](HttpError(0, "no more")))).mapErr(e => e.message).map(r => 0))
        |print(c.stream(Request("GET", "/numbers?n=20000"))?.jsonStream[Order]().foldLeft(0, (n, o) => n + o.id))
        |print(c.stream(Request("GET", "/events"))?.events.take(3).map(e => e.data + e.id).toVector())
        |print(c.stream(Request("GET", "/broken"))?.stream.toVector().isOk)
        |print(c.get("/broken").isOk)
        |print(c.stream(Request("GET", "/nothing")).mapErr(e => e.status).map(r => 0))
        |print(c.stream(Request("GET", "/refused")).mapErr(e => e.status).map(r => 0))
        |vl answer = c.stream(Request("GET", "/numbers?n=3"))?
        |print(answer.stream.toVector().isOk)
        |print(answer.stream.toVector().mapErr(e => e.message).map(r => 0))
        |vl all = (1 to 20).toVector.map(i => Future { c.send(Request("POST", "/size", Headers(), long(i * 5000).toBytes)).map(r => r.text.getOrElse("")).getOrElse("?") == "$${i * 5000}" })
        |print(all.map(f => f.await()).filter(ok => ok).size)
        |print(server.answer(Request("GET", "/numbers?n=2")).jsonStream[Order]().toVector())
        |print(server.answer(Request("POST", "/size", Headers(), "abc".toBytes)).text)
        |server.stop()
        |running.await()?""".stripMargin,
    s"record Order(id: Int, name: String)\n$routes"
  ).replace("import jez.net.*\n", "import jez.net.*\nimport jez.stream.*\n")

  private val expected = List(
    "200 3000000",
    "200 500000",
    "200 0",
    "200 Ok(false)",
    "200 none",
    "Ok(Ok(true Err(a body that comes in parts can only be read once)))",
    "200 700 Ok(700)",
    "413 ",
    "Ok(900000)",
    "Ok(Vector(Order(2, a), Order(4, b)))",
    "200 3",
    "400 ",
    "415 ",
    "Err(the body of the request has ended with an error)",
    "Ok(200010000)",
    "Ok(Vector(11, 22, 33))",
    "false",
    "false",
    "Err(404)",
    "Err(403)",
    "true",
    "Err(a body that comes in parts can only be read once)",
    "20",
    "Ok(Vector(Order(1, o), Order(2, o)))",
    "Ok(3)"
  ).map(_ + "\n").mkString

  for (name, isSecure) <- List("http" -> false, "https" -> true) do
    test(s"streams with $name") {
      for mode <- BuildMode.values; outcome <- runWith(source(isSecure), mode, List(1, 4)) do assertEquals(outcome, Outcome(0, expected, ""), mode.toString)
    }

    test(s"no races with $name") {
      for outcome <- runWith(source(isSecure), BuildMode.Release, List(4), List("-fsanitize=thread")) do assertEquals(outcome, Outcome(0, expected, ""))
    }

  test("what a client sees of a body in parts") {
    inFolder { place =>
      val text = program("vl server = Server(port = 0, limits = limits)\nroutes(server)\nprint(server.open()?.port)\nserver.run()?", s"record Order(id: Int, name: String)\n$routes").replace("import jez.net.*\n", "import jez.net.*\nimport jez.stream.*\n")
      val executable = place.resolve("program")
      Compiler().compile("test.jez", text, BuildMode.Release, executable, Packages.none).left.foreach(problems => fail(problems))
      val process = ProcessBuilder(executable.toString).start()
      try
        val port = process.inputReader.readLine().toInt
        def talk(texts: String*): String = Using.resource(Socket("localhost", port)) { socket =>
          socket.setSoTimeout(5000)
          val (in, out) = (socket.getInputStream, socket.getOutputStream)
          val answer = StringBuilder()
          def read(until: String): Unit =
            var next = 0
            while next >= 0 && (until == "" || !answer.endsWith(until)) do
              next = in.read()
              if next >= 0 then answer += next.toChar
          for text <- texts do if text.startsWith("wait for ") then read(text.drop(9)) else { out.write(text.getBytes(ISO_8859_1)); out.flush() }
          read("")
          answer.toString.replaceAll("Date: [^\r]*\r\n", "").replaceAll("\r\n", "|")
        }
        def post(path: String, more: String) = s"POST $path HTTP/1.1\r\nHost: a\r\n$more\r\n"
        val get = "GET /numbers?n=0 HTTP/1.1\r\nHost: a\r\nConnection: close\r\n\r\n"
        val empty = "HTTP/1.1 200 OK|Transfer-Encoding: chunked|Content-Type: application/jsonl|Connection: close||0||"
        def answer(text: String, more: String = "") = s"HTTP/1.1 200 OK|Content-Length: ${text.length}|Content-Type: text/plain; charset=utf-8|$more|$text"
        // Another request can follow a body that was read, also in the same packet.
        assertEquals(talk(post("/size", "Content-Length: 3\r\n") + "abc" + get), answer("3") + empty)
        assertEquals(talk(post("/size", "Transfer-Encoding: chunked\r\n") + "3\r\nabc\r\n2\r\nde\r\n0\r\n\r\n" + get), answer("5") + empty)
        // Nobody knows where the next one starts, if this body wasn't read.
        assertEquals(talk(post("/none", "Content-Length: 3\r\n") + "abc" + get), answer("none", "Connection: close|"))
        // The word to go on only comes if something reads the body, and always before the answer.
        assertEquals(talk(post("/size", "Expect: 100-continue\r\nContent-Length: 3\r\nConnection: close\r\n"), "wait for \r\n\r\n", "abc"), "HTTP/1.1 100 Continue||" + answer("3", "Connection: close|"))
        assertEquals(talk(post("/none", "Expect: 100-continue\r\nContent-Length: 3\r\n")), answer("none", "Connection: close|"))
        val echo = talk(post("/echo", "Expect: 100-continue\r\nContent-Length: 3\r\n"), "wait for \r\n\r\n", "abc")
        assertEquals(echo, "HTTP/1.1 100 Continue||HTTP/1.1 200 OK|Transfer-Encoding: chunked|Content-Type: application/octet-stream|Connection: close||3|abc|0||")
        // Damaged, cut off and too slow
        assert(talk(post("/size", "Transfer-Encoding: chunked\r\n") + "3\r\nabc\r\nx\r\n").startsWith("HTTP/1.1 400 "))
        val slow = talk(post("/size", "Content-Length: 5\r\n") + "abc")
        assert(slow.startsWith("HTTP/1.1 400 ") && slow.contains("nothing more came in time"), slow)
        assertEquals(talk(post("/size", "Content-Length: 3\r\n") + "abc" + get), answer("3") + empty)
      finally
        process.destroyForcibly()
        process.waitFor(5, TimeUnit.SECONDS): Unit
    }
  }

  test("mistakes") {
    def problem(body: String): String =
      val text = s"import jez.http.*\nimport jez.stream.*\nclass Bad(mt n: Int)\nfn main(): Unit = {\n  vl server = Server()\n  $body\n}\n"
      Compiler().compile("test.jez", text, BuildMode.Development, Path.of("unused"), Packages.none).left.map(_.linesIterator.next()).swap.getOrElse("none").replaceAll("^[^ ]* ", "")
    assertEquals(problem("""server.get("/a") { (body: Stream[Bytes]) => "x" }"""), "'body' would be the body, but a GET request has none")
    assertEquals(problem("""server.post("/a") { (a: Stream[Bytes], b: Bytes) => "x" }"""), "'a' and 'b' would both be the body, and a request has only one")
    assert(problem("""server.post("/a") { (a: Stream[Int => Int]) => "x" }""").startsWith("'a' can't be read from the lines of the body, because "))
    assert(problem("""server.get("/a") { () => Stream((n: Int) => n) }""").startsWith("Stream[Int => Int] can't be the answer of a route, because "))
  }
