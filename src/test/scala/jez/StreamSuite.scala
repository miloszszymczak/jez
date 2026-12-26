package jez

import jez.lower.BuildMode

/** Streams from 'jez.stream'. */
class StreamSuite extends WorkerChecks:

  private def program(body: String): String =
    s"""|import jez.stream.*
        |import jez.time.*
        |record Late(message: String) extends Error
        |fn divide(n: Int): Result[Int, Error] = if (n == 0) Err(Late("zero")) else Ok(10 / n)
        |fn main(): Result[Unit, Error] = {
        |${body.linesIterator.map("  " + _).mkString("\n")}
        |  Ok(())
        |}
        |""".stripMargin

  /** The same on one and on several threads, and nothing stays in memory. */
  private def check(source: String, output: String*)(using munit.Location): Unit =
    for mode <- BuildMode.values; outcome <- runWith(source, mode, List(1, 4)) do assertEquals(outcome, Outcome(0, output.map(_ + "\n").mkString, ""), mode.toString)

  test("steps") {
    check(
      program(
        """|vl ns = Stream.iterate(1, n => n + 1)
           |print(ns.map(n => n * n).filter(n => n % 2 == 1).take(5).toVector())
           |print(ns.take(3).flatMap(n => Stream.iterate(n, k => k * 10).take(n)).toVector())
           |print(ns.drop(2).takeWhile(n => n < 9).dropWhile(n => n < 5).zipWithIndex.toVector())
           |print((Stream(1, 2) + Stream(3)).zip(Stream("a", "b", "c", "d")).toVector())
           |print(ns.take(4).scan(0, (a, b) => a + b).toVector())
           |print(ns.take(7).grouped(3).toVector())
           |print(Stream(3, 4).tap(n => print("sees $n")).headOption())
           |print(ns.take(0).headOption())
           |print(Vector("a", "b").toStream.foldLeft("", (a, b) => a + b))
           |vl seen = MtVector[Int]()
           |ns.take(3).foreach(n => seen.add(n))?
           |print(seen)""".stripMargin
      ),
      "Ok(Vector(1, 9, 25, 49, 81))",
      "Ok(Vector(1, 2, 20, 3, 30, 300))",
      "Ok(Vector((5, 0), (6, 1), (7, 2), (8, 3)))",
      "Ok(Vector((1, a), (2, b), (3, c)))",
      "Ok(Vector(1, 3, 6, 10))",
      "Ok(Vector(Vector(1, 2, 3), Vector(4, 5, 6), Vector(7)))",
      "sees 3",
      "Ok(Some(3))",
      "Ok(None)",
      "Ok(ab)",
      "MtVector(1, 2, 3)"
    )
  }

  test("errors") {
    check(
      program(
        """|vl wrong = Stream(1, 0, 2).tryMap(n => divide(n))
           |print(wrong.toVector())
           |print(wrong.foreach(n => print(n)))
           |print(wrong.map(n => n + 1).ahead(2).grouped(5).toVector())
           |print(wrong.recover(e => Stream(-1, -2)).toVector())
           |print(wrong.tap(n => print("got $n")).retry(2).foldLeft(0, (a, b) => a + b))
           |print((wrong + Stream(5)).headOption())
           |print(Stream(1).merge(Stream.failed[Int](Late("other"))).map(n => 1).take(5).foldLeft(0, (a, b) => a).mapErr(e => e.message))
           |print(wrong.mapParallel(4, n => n * 2).toVector())""".stripMargin
      ),
      "Err(Late(zero))",
      "10",
      "Err(Late(zero))",
      "Err(Late(zero))",
      "Ok(Vector(10, -1, -2))",
      "got 10",
      "got 10",
      "got 10",
      "Err(Late(zero))",
      "Ok(Some(10))",
      "Err(other)",
      "Err(Late(zero))"
    )
  }

  private val together = program(
    """|vl ns = Stream.iterate(1, n => n + 1)
       |print(ns.take(2000).ahead(4).foldLeft(0, (a, b) => a + b))
       |vl running = Shared(MtVector(0, 0))
       |vl results = ns.take(60).mapParallel(5, n => {
       |  running.use { r => { r[0] += 1; if (r[0] > r[1]) r[1] = r[0] } }
       |  // The first ones wait for each other, so that a slow computer has five at once too.
       |  mt tries = 0
       |  while (n <= 5 && running.use { r => r[1] } < 5 && tries < 10000) {
       |    sleep(1.milliseconds)
       |    tries += 1
       |  }
       |  sleep((n % 4).milliseconds)
       |  running.use { r => r[0] -= 1 }
       |  n * 2
       |}).toVector().getOrElse(Vector())
       |print(results == (1 to 60).toVector.map(n => n * 2))
       |print(running.use { r => r[1] })
       |print(ns.take(300).merge(ns.take(200), ns.take(100)).foldLeft(0, (a, b) => a + b))
       |vl made = Stream.from[Int](out => for (i : 1 to 1000000) out.send(i), room = 10)
       |print(made.take(3).toVector())
       |print(made.ahead(3).mapParallel(3, n => n + 1).merge(made).headOption().isOk)
       |print(Stream.from[Int](out => { out.send(1); out.fail(Late("over")) }).recover(e => Stream(2)).toVector())
       |vl channel = Channel[Int](5)
       |vl parts = (1 to 3).toVector.map(i => Future { channel.toStream.foldLeft(0, (a, b) => a + b).getOrElse(0) })
       |for (i : 1 to 500) channel.send(i)
       |channel.close()
       |print(parts.map(p => p.await()).sum)""".stripMargin
  )
  private val atOnce = List("Ok(2001000)", "true", "5", "Ok(70300)", "Ok(Vector(1, 2, 3))", "true", "Ok(Vector(1, 2))", "125250")

  test("several things at once")(check(together, atOnce*))

  test("time") {
    check(
      program(
        """|vl watch = Stopwatch()
           |print(Stream.ticks(20.milliseconds).take(4).toVector())
           |print(watch.elapsed >= 60.milliseconds)
           |print(Stream.ticks(1.minutes).timeout(50.milliseconds).toVector())
           |print(Stream.ticks(1.minutes).ahead(1).headOption())
           |print(Stream(3, 4).throttle(1.minutes).headOption())
           |vl again = Stopwatch()
           |print(Stream(1, 2, 3).throttle(20.milliseconds).toVector())
           |print(again.elapsed >= 40.milliseconds)
           |vl slow = Stream(1, 2) + Stream.ticks(1.minutes).drop(1).map(n => 3)
           |print(slow.groupedWithin(5, 50.milliseconds).headOption())
           |print(Stream(1, 2, 3).groupedWithin(2, 1.minutes).toVector())
           |print(watch.elapsed < 10.seconds)""".stripMargin
      ),
      "Ok(Vector(0, 1, 2, 3))",
      "true",
      "Err(StreamError(nothing came for PT0.05S))",
      "Ok(Some(0))",
      "Ok(Some(3))",
      "Ok(Vector(1, 2, 3))",
      "true",
      "Ok(Some(Vector(1, 2)))",
      "Ok(Vector(Vector(1, 2), Vector(3)))",
      "true"
    )
  }

  test("lines") {
    check(
      program(
        """|fn show(parts: String*): Unit = print(parts.map(p => p.toBytes).toStream.lines(8).toVector())
           |show("ab\r\nc", "d\n\nlast")
           |show("a\n")
           |show()
           |show("ż".toBytes.toBase64())
           |show("1234", "5678")
           |show("1234", "56789")
           |print(Stream(Vector(200.toByte, 10.toByte)).lines().toVector())""".stripMargin
      ),
      "Ok(Vector(ab, cd, , last))",
      "Ok(Vector(a))",
      "Ok(Vector())",
      "Ok(Vector(xbw=))",
      "Ok(Vector(12345678))",
      "Err(StreamError(a line is longer than 8 bytes))",
      "Err(StreamError(a line is not a text in UTF-8))"
    )
  }

  private val shared = program(
    """|vl topic = Topic[Int](3000)
       |vl readers = (1 to 4).toVector.map(i => Future { topic.stream.foldLeft(0, (a, b) => a + b) })
       |vl short = Future { topic.stream.take(2).toVector() }
       |while (topic.readers < 5) sleep(1.milliseconds)
       |vl senders = (1 to 2).toVector.map(i => Future { for (n : 1 to 1000) topic.send(n) })
       |for (s : senders) s.await()
       |topic.close()
       |print(readers.map(r => r.await()))
       |print(short.await().map(v => v.size))
       |print(topic.stream.toVector())
       |vl small = Topic[Int](2)
       |vl late = Future { small.stream.tap(n => sleep(50.milliseconds)).toVector() }
       |while (small.readers < 1) sleep(1.milliseconds)
       |for (i : 1 to 9) small.send(i)
       |print(small.readers)
       |print(late.await())""".stripMargin
  )
  private val sharedBy = List("Vector(Ok(1001000), Ok(1001000), Ok(1001000), Ok(1001000))", "Ok(2)", "Ok(Vector())", "0", "Err(StreamError(this reader was too slow for its Topic))")

  test("a topic with many readers")(check(shared, sharedBy*))

  private val leaving = program(
    """|vl topic = Topic[String](100000)
       |fn one(read: Stream[String] => Result[Unit, Error]): Int = {
       |  vl reader = Future { read(topic.stream) }
       |  while (topic.readers < 1) sleep(1.milliseconds)
       |  // Those behind the first one are never read.
       |  for (i : 0 until 3) topic.send("text $i")
       |  reader.await() match { case Ok(_) => (); case Err(_) => () }
       |  // A step with a 'Future' of its own cancels that, which takes a moment.
       |  vl watch = Stopwatch()
       |  while (topic.readers > 0 && watch.elapsed < 5.seconds) sleep(1.milliseconds)
       |  topic.readers
       |}
       |fn nothing(r: Result[Vector[String], Error]): Result[Unit, Error] = r.map(all => ())
       |print((1 to 200).toVector.map(i => one(s => nothing(s.take(1).toVector()))).sum)
       |print(one(s => s.headOption().map(x => ())))
       |print(one(s => nothing(s.takeWhile(t => t == "text 0").toVector())))
       |print(one(s => nothing(s.tryMap[String](t => Err(StreamError("no"))).toVector())))
       |print(one(s => nothing(s.timeout(20.milliseconds).toVector())))
       |print(one(s => nothing(s.groupedWithin(2, 1.minutes).map(g => g[0]).take(1).toVector())))
       |print(one(s => nothing(s.ahead(1).take(1).toVector())))
       |print(one(s => nothing(s.merge(Stream("a")).take(3).toVector())))
       |vl waits = (1 to 20).toVector.map(i => Future { topic.stream.toVector() })
       |while (topic.readers < 20) sleep(1.milliseconds)
       |for (w : waits) w.cancel()
       |vl watch = Stopwatch()
       |while (topic.readers > 0 && watch.elapsed < 5.seconds) sleep(1.milliseconds)
       |print(topic.readers)
       |// Without a stream that somebody reads, nothing is kept.
       |{ vl unused = topic.stream; print(topic.readers) }
       |vl last = Future { topic.stream.toVector() }
       |while (topic.readers < 1) sleep(1.milliseconds)
       |topic.send("still there")
       |topic.close()
       |print(last.await())""".stripMargin
  )
  private val leavingBy = List.fill(10)("0") :+ "Ok(Vector(still there))"

  test("who stops reading a topic is forgotten")(check(leaving, leavingBy*))

  test("a topic without a Future") {
    check(program("vl t = Topic[Int](2)\nt.send(1)\nprint(t.readers)\nt.close()\nprint(t.stream.toVector())"), "0", "Ok(Vector())")
    val stuck = program("vl t = Topic[Int](2)\nprint(t.stream.headOption())")
    for outcome <- runWith(stuck, BuildMode.Release, List(1), Nil) do assert(outcome.status == 1 && outcome.errors.contains("the program is stuck"), outcome)
    // Only the time ends this wait.
    check(program("vl t = Topic[Int](2)\nprint(t.stream.timeout(20.milliseconds).headOption())"), "Err(StreamError(nothing came for PT0.02S))")
  }

  test("groups of values that can change") {
    check(program("print(Stream(1, 2, 3).map(n => MtVector(n)).grouped(2).toVector())"), "Ok(Vector(Vector(MtVector(1), MtVector(2)), Vector(MtVector(3))))")
  }

  test("no races") {
    for (source, output) <- List(together -> atOnce, shared -> sharedBy, leaving -> leavingBy); outcome <- runWith(source, BuildMode.Release, List(4), List("-fsanitize=thread")) do
      assertEquals(outcome, Outcome(0, output.map(_ + "\n").mkString, ""))
  }

  test("mistakes") {
    def problem(body: String): String =
      Compiler().compile("test.jez", program(body), BuildMode.Development, java.nio.file.Path.of("unused"), Packages.none).left.map(_.linesIterator.next()).swap.getOrElse("none")
    val change = "because the content of MtVector[Int] can change"
    assertEquals(problem("vl seen = MtVector[Int]()\nprint(Stream(1).map(n => { seen.add(n); n }).toVector())"), s"test.jez:7:9: a step of a Stream can't use 'seen', $change")
    assertEquals(problem("print(Stream(1).map(n => MtVector(n)).ahead(3).map(v => v.size).toVector())"), s"test.jez:6:9: a Stream with 'ahead' can't take MtVector[Int], $change")
    assertEquals(problem("print(Stream(1).map(n => MtVector(n)).groupedWithin(3, 1.seconds).map(v => v.size).toVector())"), s"test.jez:6:9: a Stream with 'groupedWithin' can't take MtVector[Int], $change")
    assertEquals(problem("Topic[MtVector[Int]]().send(MtVector(1))"), s"test.jez:6:3: a Topic can't take MtVector[Int], $change")
    assertEquals(problem("for (x : Stream(1)) print(x)"), "test.jez:6:12: 'for' can't go through Stream[Int]")
  }
