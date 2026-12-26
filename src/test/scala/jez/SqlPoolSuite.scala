package jez

import java.net.{InetAddress, ServerSocket, Socket}
import java.nio.charset.StandardCharsets.ISO_8859_1

import scala.util.{Try, Using}

import jez.lower.BuildMode

/** Connections to PostgreSQL: how they begin and end, and how several `Future`s share them. */
class SqlPoolSuite extends Databases:

  test("transactions") {
    checkQueries(
      17,
      """|db.runScript("drop table if exists items; create table items (id int primary key, name text unique not null)")?
         |print(db.transaction(tx => {
         |  tx.run("insert into items values (1, 'a')")?
         |  vl inner = tx.transaction(t2 => {
         |    t2.run("insert into items values (2, 'a')")?
         |    Ok(1)
         |  })
         |  print(inner.isOk)
         |  print(tx.one[Long]("select count(*) from items")?)
         |  print(db.one[Long]("select count(*) from items")?)
         |  tx.run("insert into items values (3, 'c')")
         |}))
         |vl failed: Result[Int, Error] = db.transaction(tx => {
         |  tx.run("insert into items values (5, 'e')")?
         |  Err(SqlError(SqlProblem.Other, "no"))
         |})
         |print(failed.mapErr(e => e.message))
         |print(db.transaction(tx => { print(tx.run("insert into items values (1, 'zz')").isOk); Ok(1) }).mapErr(e => e.message))
         |print(db.transaction(tx => tx.run("insert into items values (9, 'i')"), readOnly = true).mapErr(e => e.message))
         |print(db.transaction(tx => tx.one[String]("show transaction_isolation"), isolation = Isolation.Serializable))
         |vl kept = db.transaction(tx => Ok(tx))?
         |print(shown(kept.run("select 1")))
         |print(db.all[(Int, String)]("select id, name from items order by id")?)
         |// Nobody waits for the rest of this one any more.
         |vl lost = Future { db.transaction(tx => { tx.run("insert into items values (7, 'g')")?; sleep(60.seconds); Ok(1) }) }
         |sleep(200.milliseconds)
         |lost.cancel()
         |print(db.within(5.seconds).run("insert into items values (7, 'g')")?)""".stripMargin
    )(
      "false", "1", "0", "Ok(1)", "Err(no)", "false", "Err(nothing of the transaction has happened, because one of its queries had an error)",
      "Err(cannot execute INSERT in a read-only transaction)", "Ok(serializable)", "Other: the transaction has ended, so nothing can use it any more", "Vector((1, a), (3, c))", "1"
    )
  }

  test("transactions inside of each other") {
    checkQueries(
      17,
      """|db.runScript("drop table if exists inner_items; create table inner_items (id int primary key)")?
         |fn add(d: Database, id: Int): Result[Long, SqlError] = d.run("insert into inner_items values ($id)")
         |fn told[T](r: Result[T, Error]): String = r match { case Ok(x) => "$x"; case Err(e) => e.message }
         |print(told(db.transaction(tx => {
         |  // The handle of an inner one ends with it, and the outer one has to wait for that.
         |  vl kept = tx.transaction(t2 => { add(t2, 1)?; print(shown(add(tx, 9))); Ok(t2) })?
         |  print(shown(add(kept, 9)))
         |  // One inside of that one is undone with it.
         |  vl undone: Result[Int, Error] = tx.transaction(t2 => { t2.transaction(t3 => add(t3, 2))?; Err(SqlError(SqlProblem.Other, "no")) })
         |  print(told(undone))
         |  // An error that the program ignores
         |  print(told(tx.transaction(t2 => { add(t2, 3)?; add(t2, 1); Ok(1) })))
         |  add(tx, 4)
         |})))
         |// Options
         |print(told(db.transaction(tx => tx.transaction(t2 => Ok(1), isolation = Isolation.Serializable))))
         |print(told(db.transaction(tx => tx.transaction(t2 => t2.one[String]("show transaction_isolation"), isolation = Isolation.RepeatableRead), isolation = Isolation.Serializable)))
         |print(told(db.transaction(tx => {
         |  print(told(tx.transaction(t2 => add(t2, 5), readOnly = true)))
         |  add(tx, 6)
         |})))
         |print(told(db.transaction(tx => tx.transaction(t2 => add(t2, 7)), readOnly = true)))
         |// Two at once, where one is cancelled in the middle of a query
         |print(told(db.transaction(tx => {
         |  vl long = Future { told(tx.transaction(t2 => { add(t2, 8)?; t2.run("select pg_sleep(30)") })) }
         |  sleep(200.milliseconds)
         |  print(told(tx.transaction(t2 => add(t2, 9))))
         |  long.cancel()
         |  sleep(50.milliseconds)
         |  print(told(tx.transaction(t2 => add(t2, 10))))
         |  add(tx, 11)
         |})))
         |// The outer one ends before the inner one.
         |vl later = MtVector[Future[String]]()
         |print(told(db.transaction(tx => {
         |  add(tx, 12)?
         |  later.add(Future { told(tx.transaction(t2 => { sleep(400.milliseconds); add(t2, 13) })) })
         |  sleep(100.milliseconds)
         |  Ok(1)
         |})))
         |print(later[0].await())
         |// A stream in a transaction doesn't end it.
         |print(told(db.transaction(tx => {
         |  print(tx.stream[Int]("select generate_series(1, 5)", rows = 2).toVector())
         |  print(tx.stream[Int]("select generate_series(1, 5)", rows = 2).take(1).toVector())
         |  add(tx, 14)
         |})))
         |print(db.all[Int]("select id from inner_items order by id")?)""".stripMargin
    )(
      "Other: there is a transaction inside of this one, so only that can use the database until it is over",
      "Other: the transaction has ended, so nothing can use it any more",
      "no", "nothing of the transaction has happened, because one of its queries had an error", "1",
      "a transaction inside of another one can't have a higher isolation than that", "serializable",
      "cannot execute INSERT in a read-only transaction", "1", "cannot execute INSERT in a read-only transaction",
      "there is a transaction inside of this one, so only that can use the database until it is over", "1", "1",
      "there is a transaction inside of this one, so only that can use the database until it is over",
      "the transaction has ended, so nothing can use it any more",
      "Ok(Vector(1, 2, 3, 4, 5))", "Ok(Vector(1))", "1", "Vector(1, 4, 6, 10, 11, 14)"
    )
  }

  /** A way to the database that breaks when somebody ends a transaction: before the server hears of it, or before it has answered. */
  private def throughBroken(isHeard: Boolean)(use: Int => Unit): Unit =
    val target = database(17)
    Using.resource(ServerSocket(0, 50, InetAddress.getByName("127.0.0.1"))) { listener =>
      def forward(from: Socket, to: Socket)(goesOn: Array[Byte] => Boolean): Unit =
        val buffer = new Array[Byte](65536)
        Iterator.continually(Try(from.getInputStream.read(buffer)).getOrElse(-1)).takeWhile(_ > 0).takeWhile { count =>
          val part = buffer.take(count)
          val isOpen = goesOn(part)
          if isOpen then to.getOutputStream.write(part)
          isOpen
        }.foreach(_ => ())
        from.close()
        to.close()
      def start(work: => Unit): Unit =
        val thread = Thread(() => Try(work): Unit)
        thread.setDaemon(true)
        thread.start()
      start {
        while true do
          val client = listener.accept()
          val server = Socket("127.0.0.1", target)
          val isEnding = java.util.concurrent.atomic.AtomicBoolean()
          start(forward(client, server) { part =>
            val commits = String(part, ISO_8859_1).contains("commit\u0000")
            if commits then isEnding.set(true)
            !commits || isHeard
          })
          start(forward(server, client)(_ => !isEnding.get))
      }
      use(listener.getLocalPort)
    }

  test("a connection that breaks at the end of a transaction") {
    for (isHeard, count) <- List(true -> 1, false -> 0) do
      throughBroken(isHeard) { port =>
        checkQueries(
          17,
          s"""|db.runScript("drop table if exists ended; create table ended (id int primary key deferrable initially deferred)")?
              |vl other = Postgres.open("postgres://jez:jez-test@127.0.0.1:$port/jez", timeout = 3.seconds, connections = 1)?
              |fn problem[T](r: Result[T, Error]): String = r match { case Err(e: SqlError) => "$${e.problem}"; case Ok(_) => "Ok"; case Err(e) => e.message }
              |print(problem(other.transaction(tx => tx.run("insert into ended values (1)"))))
              |print(problem(other.copyInto("ended", Vector(5))))
              |sleep(200.milliseconds)
              |print(db.one[Long]("select count(*) from ended where id = 1")?)
              |// The connection that nobody knows anything about isn't used again.
              |print(other.one[Int]("select 1")?)
              |// What the server says itself is no question.
              |db.run("delete from ended")?
              |print(problem(db.transaction(tx => { tx.run("insert into ended values (2)")?; tx.run("insert into ended values (2)") })))
              |print(db.one[Long]("select count(*) from ended")?)""".stripMargin,
          workers = List(4)
        )("Unknown", "Unknown", s"$count", "1", "Unique", "0")
      }
  }

  private val manyAtOnce =
    """|vl busy = (0 until 32).toVector.map(t => Future { (1 to 100).toVector.map(i => db.one[Int]("select ${t * 100 + i}::int").getOrElse(0)).sum })
       |print(busy.map(b => b.await()).sum)
       |vl parts = (0 until 200).toVector.map(i => Future { (0 until 5).toVector.map(j => db.one[Int]("select $i::int + $j::int").getOrElse(-1)).sum })
       |print(parts.map(p => p.await()).sum)
       |vl totals = (1 to 20).toVector.map(i => Future { db.transaction(tx => tx.one[Int]("select $i::int")).getOrElse(-1) })
       |print(totals.map(p => p.await()).sum)
       |print(db.stream[Int]("select generate_series(1, 25000)", rows = 1000).foldLeft(0L, (a, b) => a + b.toLong))
       |print((1 to 15).toVector.map(i => db.stream[Int]("select generate_series(1, 25000)").take(i).toVector().map(v => v.size)).filter(r => r.isOk).size)
       |print(db.stream[Int]("select 10 / (3 - i) from generate_series(1, 5) i").toVector().mapErr(e => e.message))
       |vl long = db.all[(Int, String)]("select i, repeat('x', i % 1000) from generate_series(1, 20000) i")?
       |print("${long.size} ${long.map(r => r[1].size).sum}")
       |vl large = db.one[String]("select repeat('é', 5000000)")?
       |print(large.size)
       |print(db.one[Int]("select length(${large})")?)""".stripMargin
  private val manyShown = List("5121600", "101500", "210", "Ok(312512500)", "15", "Err(division by zero)", "20000 9990000", "5000000", "5000000")

  test("many queries at once, streams and long texts")(checkQueries(17, manyAtOnce)(manyShown*))

  test("queries have no races") {
    for options <- List("-fsanitize=thread", "-fsanitize=address"); outcome <- runWith(withDatabase(17, manyAtOnce), BuildMode.Release, List(4), List(options)) do
      assertEquals(outcome, Outcome(0, manyShown.map(_ + "\n").mkString, ""), options)
  }

  test("time limits, and queries that nobody waits for any more") {
    checkQueries(
      17,
      """|fn active: Long = db.one[Long]("select count(*) from pg_stat_activity where query like '%pg_sleep(30%' and state = 'active' and pid <> pg_backend_pid()").getOrElse(-1L)
         |print(shown(db.within(200.milliseconds).run("select pg_sleep(30.1)")))
         |vl slow = Future { db.run("select pg_sleep(30.2)") }
         |sleep(300.milliseconds)
         |print(active > 0L)
         |slow.cancel()
         |mt tries = 0
         |while (active > 0L && tries < 50) { sleep(100.milliseconds); tries += 1 }
         |print(active)
         |vl few = Postgres.open(address, timeout = 300.milliseconds, connections = 1)?
         |few.transaction(tx => {
         |  print(shown(few.one[Int]("select 1")))
         |  tx.one[Int]("select 1")
         |})?
         |print(shown(few.one[Int]("select 1")))
         |few.close()
         |print(shown(few.one[Int]("select 1")))""".stripMargin
    )("TimedOut: the query took longer than PT0.2S", "true", "0", "TimedOut: no connection to the database 'jez' at localhost:PORT was free within PT0.3S, because transactions and streams have all 1".replace("PORT", database(17).toString), "1", "Connection: this database is closed")
  }

  test("tables that change, and connections that end") {
    checkQueries(
      17,
      """|db.runScript("drop table if exists changing; create table changing (id int); insert into changing values (1)")?
         |vl few = Postgres.open(address, connections = 1)?
         |print(few.all[Row]("select * from changing")?)
         |db.run("alter table changing add column name text default 'a'")?
         |print(few.all[Row]("select * from changing")?)
         |few.run("deallocate all")?
         |print(few.all[Row]("select * from changing")?)
         |// More queries than a connection remembers
         |print((1 to 1200).toVector.map(i => few.one[Int](Sql.raw("select $i::int")).getOrElse(0)).sum)
         |print(few.one[Long]("select count(*) from pg_prepared_statements")? < 600L)
         |print(shown(few.run("select pg_terminate_backend(pg_backend_pid())")))
         |print(few.one[Int]("select 1")?)""".stripMargin,
      """record Row(id: Int, name: String = "none")"""
    )("Vector(Row(1, none))", "Vector(Row(1, a))", "Vector(Row(1, a))", "720600", "true", "Connection: terminating connection due to administrator command", "1")
  }

  test("ways to log in") {
    val port = database(17)
    checkQueries(
      17,
      s"""|vl trust = Trust.read("$folder/ca.pem")?
          |fn attempt(address: String, trust: Trust+ = None): Unit = Postgres.open(address, trust = trust).flatMap(d => d.one[(String, Bool)]("select current_user::text, ssl from pg_stat_ssl where pid = pg_backend_pid()")) match {
          |  case Ok(x)  => print(x)
          |  case Err(e) => print("$${e.problem} $${e.message.replace("$port", "PORT").split(": ").drop(1).join(": ")}")
          |}
          |attempt("postgres://jez:jez-test@localhost:$port")
          |attempt("postgresql://jez:jez-test@127.0.0.1:$port/jez?sslmode=require&application_name=a%20b", Some(trust))
          |attempt("postgres://secret:p@ss%3A/w%rd@localhost:$port/jez?sslmode=require", Some(trust))
          |attempt("postgres://secret:p%40ss%3A%2Fw%25rd@localhost:$port/jez?sslmode=verify-full", Some(trust))
          |attempt("postgres://old:old@localhost:$port/jez")
          |attempt("postgres://plain:plain@localhost:$port/jez")
          |attempt("postgres://plain:plain@localhost:$port/jez?sslmode=require", Some(trust))
          |attempt("postgres://jez:wrong@localhost:$port/jez")
          |attempt("postgres://jez@localhost:$port/jez")
          |attempt("postgres://jez:jez-test@localhost:$port/nothing")
          |attempt("postgres://jez:jez-test@localhost:$port/jez?sslmode=require")
          |attempt("postgres://jez:jez-test@localhost:$port/jez?sslmode=prefer")
          |attempt("postgres://jez:jez-test@localhost:1/jez")
          |attempt("mysql://jez:jez-test@localhost/jez")
          |attempt("postgres://localhost/jez")""".stripMargin
    )(
      "(jez, false)", "(jez, true)", "Connection can't connect to [ss:]:5432: there is no such host", "(secret, true)", "(old, false)",
      "Refused the server wants the password in plain text, and that only works with TLS", "(plain, true)",
      "Refused ", "Refused the server wants a password for 'jez', and the address has none", "Query ",
      "Connection the certificate can't be trusted: unable to get local issuer certificate",
      "Connection 'sslmode=prefer' would go on without TLS if somebody on the way asks for that. Use 'require' or 'disable'",
      "Connection can't connect to localhost:1: Connection refused", "Connection it has to start with 'postgres://'", "Connection it has no user"
    )
  }
