package jez

import jez.lower.BuildMode

/** WebSockets of 'jez.http', with both sides in jez. */
class SocketSuite extends WorkerChecks, Certificates:

  private def source(isSecure: Boolean): String = program(
    s"""|vl server = Server(port = 0, limits = HttpLimits(bodySize = 300000L)${if isSecure then s", certificate = Some(${certificate("good")})" else ""})
        |vl room = Topic[String]()
        |server.around(basicAuth((n, p) => p == "x"), under = "/secret")
        |server.socket("/echo", echo)
        |server.socket("/moves", s => { s.jsonMessages[Move]().foreach(m => { s.sendJson(Move(m.y, m.x)); () }) })
        |server.socket("/secret/{name}", s => { s.send("hello $${s.request.params("name")} $${s.protocol}"); () }, protocols = Vector("b", "a"))
        |server.socket("/chat/{name}") { s =>
        |  vl out = Future { room.stream.foreach(t => { s.send(t); () }) }
        |  vl name = s.request.params("name")
        |  s.texts.foreach(t => if (t == "readers") { s.send("$${room.readers}"); () } else room.send("$$name: $$t"))
        |}
        |vl port = server.open()?.port
        |vl running = Future { server.run(Some(5.seconds)) }
        |vl c = Client("${if isSecure then "wss" else "ws"}://localhost:$$port", trust = ${if isSecure then s"Some($trust)" else "None"})
        |vl s = c.socket("/echo")?
        |print(s.send("zażółć"))
        |s.sendBytes("ab".toBytes)
        |s.send("")
        |print(s.messages.take(3).toVector())
        |for (n : Vector(125, 126, 65535, 65536, 300000)) {
        |  vl text = long(n)
        |  s.send(text)
        |  print(s.texts.headOption().map(t => t == Some(text)))
        |}
        |vl sender = Future { for (i : 1 to 3000) s.send("$$i") }
        |print(s.texts.take(3000).zipWithIndex.filter(p => p[0] == "$${p[1] + 1}").foldLeft(0, (n, p) => n + 1))
        |s.close(3001, "bye")
        |print("$${s.closing} $${s.isOpen} $${s.send("x")} $${s.messages.toVector()}")
        |vl m = c.socket("/moves")?
        |m.sendJson(Move(1, 2))
        |print(m.jsonMessages[Move]().headOption())
        |m.send("{")
        |print("$${m.messages.headOption()} $${m.closing}")
        |vl p = c.socket("/secret/me", headers = Headers("Authorization" -> "Basic YTp4"), protocols = Vector("a", "b", "c"))?
        |print("$${p.texts.toVector()} $${p.closing}")
        |print(c.socket("/secret/me").mapErr(e => e.message).map(s => 0))
        |print(c.socket("/nothing").mapErr(e => e.message).map(s => 0))
        |vl members = Vector("anna", "ben", "eva").map(n => c.socket("/chat/$$n").getOrElse(s))
        |vl anna = members[0]
        |anna.send("readers")
        |while (anna.texts.headOption() != Ok(Some("3"))) anna.send("readers")
        |anna.send("hi")
        |print(members.map(m => m.texts.headOption()))
        |vl large = c.socket("/echo")?
        |large.sendBytes(long(300001).toBytes)
        |print("$${large.messages.headOption()} $${large.closing}")
        |print(c.socket("/echo")?.send("and gone"))
        |vl watch = Stopwatch()
        |server.stop(5.seconds)
        |print("$${anna.messages.toVector()} $${anna.closing}")
        |print(running.await())
        |print(watch.elapsed < 4.seconds)""".stripMargin,
    """|import jez.stream.*
       |record Move(x: Int, y: Int)
       |fn echo(s: WebSocket): Unit = {
       |  s.messages.foreach(m => m match {
       |    case Text(t)   => { s.send(t); () }
       |    case Binary(b) => { s.sendBytes(b); () }
       |  })
       |  ()
       |}""".stripMargin
  ).replace("import jez.stream.*\n", "").replace("import jez.net.*\n", "import jez.net.*\nimport jez.stream.*\n").replace("""params("name")""", """params["name"]""")

  private val expected = List(
    "true",
    "Ok(Vector(Text(zażółć), Binary(Vector(97, 98)), Text()))",
    "Ok(true)",
    "Ok(true)",
    "Ok(true)",
    "Ok(true)",
    "Ok(true)",
    "Ok(3000)",
    "Some(Closing(3001, )) false false Ok(Vector())",
    "Ok(Some(Move(2, 1)))",
    "Ok(None) Some(Closing(1000, ))",
    "Ok(Vector(hello me b)) Some(Closing(1000, ))",
    "Err(GET /secret/me: 401 Unauthorized)",
    "Err(GET /nothing: 404 Not Found)",
    "Vector(Ok(Some(anna: hi)), Ok(Some(anna: hi)), Ok(Some(anna: hi)))",
    "Ok(None) Some(Closing(1009, a message can have at most 300000 bytes))",
    "true",
    "Ok(Vector()) Some(Closing(1001, the server ends))",
    "Ok(())",
    "true"
  ).map(_ + "\n").mkString

  for (name, isSecure) <- List("ws" -> false, "wss" -> true) do
    test(s"both sides with $name") {
      for mode <- BuildMode.values; outcome <- runWith(source(isSecure), mode, List(1, 4)) do assertEquals(outcome, Outcome(0, expected, ""), mode.toString)
    }

    test(s"no races with $name") {
      for outcome <- runWith(source(isSecure), BuildMode.Release, List(4), List("-fsanitize=thread")) do assertEquals(outcome, Outcome(0, expected, ""))
    }

  test("mistakes") {
    def problem(body: String): String =
      Compiler().compile("test.jez", program(body), BuildMode.Development, java.nio.file.Path.of("unused"), Packages.none).left.map(_.linesIterator.next()).swap.getOrElse("none")
    assertEquals(
      problem("vl server = Server()\nvl seen = MtVector[String]()\nserver.socket(\"/a\") { s => s.texts.foreach(t => { seen.add(t); () }) }"),
      "test.jez:18:3: a route of a Server can't use 'seen', because the content of MtVector[String] can change"
    )
  }
