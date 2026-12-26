package jez

import java.io.InputStream
import java.net.http.{HttpClient, WebSocket}
import java.net.{InetAddress, ServerSocket, Socket, URI}
import java.nio.ByteBuffer
import java.nio.charset.StandardCharsets.{ISO_8859_1, UTF_8}
import java.util.concurrent.{CompletableFuture, CompletionStage, TimeUnit}

import scala.util.Using

import jez.lower.BuildMode

/** WebSockets of 'jez.http' with other peers, also with some that break the rules. */
class SocketRulesSuite extends WorkerChecks, Certificates:

  private val key = "dGhlIHNhbXBsZSBub25jZQ=="
  private val accept = "s3pPLMBiTxaQ9kYGzzhZRbK+xOo=" // The RFC has both as its example.

  private def bytes(numbers: Int*): Array[Byte] = numbers.map(_.toByte).toArray
  private val mask = bytes(1, 2, 3, 250)
  private def masked(content: Array[Byte]): Array[Byte] = content.zipWithIndex.map((b, i) => (b ^ mask(i % 4)).toByte)
  private def sized(size: Int): Array[Byte] = if size < 126 then bytes(size) else bytes(126, size >> 8, size & 255)

  /** A frame of a client. `first` has the kind, and 0x80 for the last one of its message. */
  private def frame(first: Int, content: Array[Byte]): Array[Byte] =
    val size = sized(content.length)
    bytes(first) ++ bytes(size(0) | 0x80) ++ size.drop(1) ++ mask ++ masked(content)
  private def text(content: String, first: Int = 0x81) = frame(first, content.getBytes(UTF_8))
  private def goodbye(code: Int, reason: String = "") = frame(0x88, bytes(code >> 8, code & 255) ++ reason.getBytes(UTF_8))

  private def handshake(more: String = "", start: String = "GET /echo HTTP/1.1", version: String = "13", key: String = key): String =
    s"$start\r\nHost: a.com\r\nUpgrade: WebSocket\r\nConnection: keep-alive, Upgrade\r\nSec-WebSocket-Version: $version\r\nSec-WebSocket-Key: $key\r\n$more\r\n"

  private def readHead(in: InputStream): String =
    val head = StringBuilder()
    var next = 0
    while next >= 0 && !head.endsWith("\r\n\r\n") do
      next = in.read()
      if next >= 0 then head += next.toChar
    head.toString

  /** The frames that a server sends, as texts. */
  private def described(all: Array[Byte]): List[String] =
    if all.isEmpty then Nil
    else
      val short = all(1) & 255
      val (size, start) = if short < 126 then (short, 2) else (((all(2) & 255) << 8) + (all(3) & 255), 4)
      val content = all.slice(start, start + size)
      val shown = all(0) & 255 match
        case 0x81                 => s"text ${String(content, UTF_8)}"
        case 0x82                 => s"bytes $size"
        case 0x88 if content.isEmpty => "close"
        case 0x88                 => s"close ${((content(0) & 255) << 8) + (content(1) & 255)}"
        case 0x89                 => "ping"
        case 0x8a                 => s"pong ${String(content, UTF_8)}"
        case other                => s"kind $other"
      shown :: described(all.drop(start + size))

  /** Runs a server with `routes`, and gives its port to `use`. */
  private def withProgram(routes: String)(use: Int => Unit): Unit = inFolder { place =>
    val source = program(s"vl server = Server(port = 0, limits = HttpLimits(bodySize = 1000L, idle = 1.seconds))\nvl active = Shared(MtVector(0))\n$routes\nprint(server.open()?.port)\nserver.run()?")
    val executable = place.resolve("program")
    Compiler().compile("test.jez", source, BuildMode.Release, executable, Packages.none).left.foreach(problems => fail(problems))
    val process = ProcessBuilder(executable.toString).start()
    try use(process.inputReader.readLine().toInt)
    finally
      process.destroyForcibly()
      process.waitFor(5, TimeUnit.SECONDS): Unit
  }

  private val echo =
    """|server.get("/active") { () => "${active.use { a => a[0] }}" }
       |server.socket("/echo") { s =>
       |  active.use { a => a[0] += 1 }
       |  s.messages.foreach(m => m match {
       |    case Text(t)   => { s.send(t); () }
       |    case Binary(b) => { s.sendBytes(b); () }
       |  })
       |  active.use { a => a[0] -= 1 }
       |}
       |server.socket("/open", s => { s.send("hi"); () }, origins = Vector("https://b.com"))
       |server.socket("/all", s => (), origins = Vector("*"))""".stripMargin

  private def connected[T](port: Int)(use: Socket => T): T = Using.resource(Socket("localhost", port)) { socket =>
    socket.setSoTimeout(5000)
    use(socket)
  }

  test("frames that break the rules") {
    withProgram(echo) { port =>
      def talk(parts: Array[Byte]*): List[String] = connected(port) { socket =>
        val (in, out) = (socket.getInputStream, socket.getOutputStream)
        // The first frames come together with the handshake.
        out.write(handshake().getBytes(ISO_8859_1) ++ parts.headOption.getOrElse(Array.empty[Byte]))
        assertEquals(readHead(in), s"HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nSec-WebSocket-Accept: $accept\r\nConnection: Upgrade\r\n\r\n")
        for part <- parts.drop(1) do
          Thread.sleep(1)
          out.write(part)
        described(in.readAllBytes())
      }
      def expect(name: String, answer: List[String], parts: Array[Byte]*): Unit = assertEquals(talk(parts*), answer, name)
      val ends = goodbye(1000)
      def x(count: Int) = "x" * count
      expect("one", List("text hi", "close 1000"), text("hi") ++ ends)
      expect("fragments with a ping between them", List("pong p", "text Hello", "close 1000"), text("Hel", 1), text("p", 0x89), text("", 0), text("lo", 0x80), ends)
      expect("single bytes", List("text zażółć", "bytes 200", "close 1000"), (text("zażółć") ++ frame(0x82, bytes(Seq.fill(200)(7)*)) ++ ends).map(b => Array(b))*)
      val letter = "ż".getBytes(UTF_8)
      expect("a letter in two fragments", List("text ż", "close 1000"), frame(1, letter.take(1)), frame(0x80, letter.drop(1)), ends)
      expect("a pong that nobody asked for", List("close 1000"), text("x", 0x8a), ends)
      expect("as large as allowed", List(s"text ${x(1000)}", "close 1000"), text(x(1000)), ends)
      expect("nothing after the goodbye", List("close 1000"), ends ++ text("late") ++ ends)
      expect("no code", List("close"), frame(0x88, Array.empty))
      for code <- List(1001, 1003, 1007, 1011, 3000, 4999) do expect(s"code $code", List(s"close $code"), goodbye(code, "why"))
      for code <- List(0, 999, 1004, 1005, 1006, 1015, 2999, 5000, 65535) do expect(s"code $code", List("close 1002"), goodbye(code))
      expect("half a code", List("close 1002"), frame(0x88, bytes(3)))
      expect("a reason that is no text", List("close 1007"), frame(0x88, bytes(3, 232, 255)))
      expect("no mask", List("close 1002"), bytes(0x81, 1, 'a'))
      for first <- List(0xc1, 0xa1, 0x91, 0x83, 0x87, 0x8b, 0x8f) do expect(s"first byte $first", List("close 1002"), text("a", first))
      expect("a ping in fragments", List("close 1002"), text("a", 9))
      expect("a large ping", List("close 1002"), text(x(126), 0x89))
      expect("a fragment without a start", List("close 1002"), text("a", 0x80))
      expect("a new message inside another", List("close 1002"), text("a", 1), text("b"))
      expect("a long size for a short frame", List("close 1002"), bytes(0x81, 0xfe, 0, 5) ++ mask)
      expect("a very long size for a short frame", List("close 1002"), bytes(0x81, 0xff, 0, 0, 0, 0, 0, 0, 255, 255) ++ mask)
      expect("a negative size", List("close 1002"), bytes(0x81, 0xff, 128, 0, 0, 0, 0, 1, 0, 0) ++ mask)
      expect("a huge size", List("close 1009"), bytes(0x81, 0xff, 127, 255, 255, 255, 255, 255, 255, 255) ++ mask)
      expect("too large", List("close 1009"), text(x(1001)))
      expect("too large in fragments", List("close 1009"), text(x(600), 1), text(x(401), 0x80))
      for wrong <- List(bytes(255), bytes(0xc0, 0x80), bytes(0xed, 0xa0, 0x80), bytes(0xf4, 0x90, 0x80, 0x80), bytes(0xe2, 0x82)) do
        expect("not in UTF-8", List("close 1007"), frame(0x81, wrong))
      // Only the last ping needs an answer.
      val flood = talk(Array.fill(20000)(text("p", 0x89)).flatten ++ text("q", 0x89) ++ ends)
      assertEquals(flood.takeRight(2), List("pong q", "close 1000"))
      // Someone who only listens is asked once, and then given up.
      val started = System.nanoTime()
      assertEquals(talk(), List("ping"))
      assert(System.nanoTime() - started < 4e9)
      // Those who are gone without a goodbye don't hold anything.
      for _ <- 1 to 50 do connected(port) { socket =>
        socket.getOutputStream.write(handshake().getBytes(ISO_8859_1) ++ text("a"))
        readHead(socket.getInputStream)
      }
      def active(): String = connected(port) { socket =>
        socket.getOutputStream.write("GET /active HTTP/1.1\r\nHost: a\r\nConnection: close\r\n\r\n".getBytes)
        String(socket.getInputStream.readAllBytes()).split("\r\n\r\n")(1)
      }
      var tries = 0
      while active() != "0" && tries < 100 do
        tries += 1
        Thread.sleep(30)
      assertEquals(active(), "0")
    }
  }

  test("handshakes") {
    withProgram(echo) { port =>
      def ask(request: String): String = connected(port) { socket =>
        socket.getOutputStream.write(request.getBytes(ISO_8859_1))
        readHead(socket.getInputStream)
      }
      def status(request: String): Int = ask(request).split(" ")(1).toInt
      assertEquals(status(handshake()), 101)
      val old = ask(handshake(version = "8"))
      assert(old.startsWith("HTTP/1.1 426 ") && old.contains("Sec-WebSocket-Version: 13\r\n") && old.contains("Upgrade: websocket\r\n"), old)
      assertEquals(status("GET /echo HTTP/1.1\r\nHost: a\r\n\r\n"), 426)
      assertEquals(status(handshake(start = "HEAD /echo HTTP/1.1")), 426)
      assertEquals(status(handshake(start = "GET /echo HTTP/1.0")), 426)
      assertEquals(status(handshake(start = "POST /echo HTTP/1.1")), 405)
      for wrong <- List("", "abc", "dGhlIHNhbXBsZSBub25jZQ=a", "dGhlIHNhbXBsZSBub25jZWFh") do assertEquals(status(handshake(key = wrong)), 400, wrong)
      assertEquals(status(handshake(s"Sec-WebSocket-Key: $key\r\n")), 400)
      // Pages of others can't connect, unless the route knows them.
      for origin <- List("http://a.com", "https://A.com") do assertEquals(status(handshake(s"Origin: $origin\r\n")), 101, origin)
      for origin <- List("https://b.com", "http://a.com.b.com", "http://a.com:81", "null", "") do assertEquals(status(handshake(s"Origin: $origin\r\n")), 403, origin)
      assertEquals(status(handshake("Origin: https://b.com\r\n", "GET /open HTTP/1.1")), 101)
      assertEquals(status(handshake("Origin: https://c.com\r\n", "GET /open HTTP/1.1")), 403)
      assertEquals(status(handshake("Origin: null\r\n", "GET /all HTTP/1.1")), 101)
    }
  }

  test("servers that break the rules") {
    val right = s"HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Accept: ACCEPT\r\n"
    def sent(content: String, first: Int = 0x81) = bytes(first) ++ sized(content.length) ++ content.getBytes(ISO_8859_1)
    val goodbye = bytes(0x88, 2, 3, 232)
    val refused = "the server has answered the handshake of the WebSocket in a wrong way"
    val cases = List[(String, Array[Byte], String)](
      (right + "\r\n", sent("hi") ++ goodbye, "Ok(Vector(Text(hi))) Some(Closing(1000, ))"),
      (right + "\r\n", sent("h", 1) ++ sent("i", 0x80) ++ goodbye, "Ok(Vector(Text(hi))) Some(Closing(1000, ))"),
      (right + "\r\n", sent("hi"), "Err(the connection ended without a goodbye) None"),
      (right + "\r\n", text("hi"), "Err(a frame of the WebSocket is damaged) None"),
      (right + "\r\n", sent("\u00ff"), "Err(a text is not in UTF-8) None"),
      (right + "Sec-WebSocket-Protocol: x\r\n\r\n", Array.empty, refused),
      (right + "Sec-WebSocket-Extensions: permessage-deflate\r\n\r\n", Array.empty, refused),
      (right.replace("ACCEPT", accept) + "\r\n", Array.empty, refused),
      (right.replace("Connection: Upgrade\r\n", "") + "\r\n", Array.empty, refused),
      ("HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nhi", Array.empty, "GET /a: 200 OK"),
      ("HTTP/1.1 302 Found\r\nLocation: /b\r\nContent-Length: 0\r\n\r\n", Array.empty, "GET /a: 302 Found")
    )
    Using.resource(ServerSocket(0, 50, InetAddress.getByName("127.0.0.1"))) { listener =>
      val thread = Thread { () =>
        for (head, frames, _) <- cases do
          Using.resource(listener.accept()) { socket =>
            val asked = readHead(socket.getInputStream)
            val own = asked.linesIterator.find(_.startsWith("Sec-WebSocket-Key: ")).get.drop(19)
            val digest = java.security.MessageDigest.getInstance("SHA-1").digest((own + "258EAFA5-E914-47DA-95CA-C5AB0DC85B11").getBytes)
            socket.getOutputStream.write(head.replace("ACCEPT", java.util.Base64.getEncoder.encodeToString(digest)).getBytes(ISO_8859_1) ++ frames)
            socket.shutdownOutput()
            socket.getInputStream.readAllBytes(): Unit
          }
      }
      thread.start()
      val source = program(
        s"""|vl c = Client("ws://127.0.0.1:${listener.getLocalPort}")
            |for (i : 1 to ${cases.length}) c.socket("/a") match {
            |  case Ok(s) =>
            |    vl all = s.messages.toVector().mapErr(e => e.message)
            |    print("$${all} $${s.closing}")
            |    s.close()
            |  case Err(e) => print(e.message)
            |}""".stripMargin
      )
      for outcome <- runWith(source, BuildMode.Development, List(4)) do assertEquals(outcome, Outcome(0, cases.map(_._3 + "\n").mkString, ""))
      thread.join()
    }
  }

  test("Java as the client") {
    withProgram(echo) { port =>
      val found = StringBuilder()
      val closed = CompletableFuture[String]()
      val listener = new WebSocket.Listener:
        override def onText(socket: WebSocket, data: CharSequence, last: Boolean): CompletionStage[?] =
          found.append(data)
          if last then found.append('|')
          socket.request(1)
          null
        override def onPong(socket: WebSocket, message: ByteBuffer): CompletionStage[?] =
          found.append(s"pong ${message.remaining}|")
          socket.request(1)
          null
        override def onClose(socket: WebSocket, code: Int, reason: String): CompletionStage[?] =
          closed.complete(s"$code"): Unit
          null
        override def onError(socket: WebSocket, error: Throwable): Unit = closed.completeExceptionally(error): Unit
      Using.resource(HttpClient.newHttpClient()) { client =>
        val socket = client.newWebSocketBuilder().buildAsync(URI(s"ws://localhost:$port/echo"), listener).get(5, TimeUnit.SECONDS)
        def wait(future: CompletableFuture[WebSocket]): Unit = future.get(5, TimeUnit.SECONDS): Unit
        wait(socket.sendText("zażółć ", false))
        wait(socket.sendPing(ByteBuffer.wrap(bytes(1, 2, 3))))
        wait(socket.sendText("gęślą", true))
        wait(socket.sendText("x" * 1000, true))
        wait(socket.sendClose(3001, "bye"))
        assertEquals(closed.get(5, TimeUnit.SECONDS), "3001")
      }
      assertEquals(found.toString, s"pong 3|zażółć gęślą|${"x" * 1000}|")
    }
  }
