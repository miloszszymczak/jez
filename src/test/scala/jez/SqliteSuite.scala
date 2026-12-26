package jez

import jez.lower.BuildMode

/** The package `sqlite`. It needs no server. */
class SqliteSuite extends WorkerChecks, DatabaseCommands:

  private def program(body: String, more: String): String =
    s"""|import jez.json.*
        |import jez.sql.*
        |import jez.time.*
        |import sqlite.Sqlite
        |
        |$more
        |fn shown[T](r: Result[T, Error]): String = r match {
        |  case Ok(x)  => "$$x"
        |  case Err(e) => e.message
        |}
        |fn main(): Result[Unit, Error] = {
        |${body.linesIterator.map("  " + _).mkString("\n")}
        |  Ok(())
        |}
        |""".stripMargin

  /** Each run begins without the file 'test.db'. */
  private def check(body: String, more: String = "")(output: String*)(using munit.Location): Unit =
    for mode <- BuildMode.values; outcome <- runWith(program(body, more), mode, List(1, 4)) do
      assertEquals(outcome, Outcome(0, output.map(_ + "\n").mkString, ""), s"$mode")

  private val tables =
    """|db.runScript("create table people (id integer primary key, name text unique not null, age int, city text not null, joined text not null); create table order_item (id int, user_id int, kind text, price numeric, tags text); create table event (id int, at text, here text, clock text, half real, is_on int)")?
       |""".stripMargin

  test("queries from code") {
    check("vl db = Sqlite.open(\":memory:\")?\n" + tables + OtherDatabases.queries, OtherDatabases.types)(OtherDatabases.shown*)
  }

  private val kinds =
    """|enum Mood { case Happy, Sad }
       |record Place(city: String, zip: Int)
       |record All(aLong: Long, small: Short, real: Float, exact: Decimal, isOn: Bool, raw: Bytes, day: Date, clock: Time, here: DateTime, at: Instant, took: Duration, every: Period, extra: Json, place: Place, places: List[Place], tags: List[String], moods: Vector[Mood], maybe: Vector[Int+], mood: Mood)
       |record Lists(a: Vector[Bool], b: Vector[Double], c: Vector[Decimal], d: Vector[Date], e: Vector[Instant], f: Vector[Bytes], g: Vector[Long])""".stripMargin

  test("all types") {
    check(
      """|vl db = Sqlite.open(":memory:")?
         |db.runScript("create table everything (a_long integer, small integer, real real, exact text, is_on integer, raw blob, day text, clock text, here text, at text, took text, every text, extra text, place text, places text, tags text, moods text, maybe text, mood text)")?
         |vl x = All(-5000000000L, -7, 1.5f, Decimal("-12345.678"), true, "aé\\".toBytes, Date(1999, 12, 31), Time(23, 59, 58, 123456000), DateTime(Date(2026, 2, 3), Time(4, 5, 0, 0)), Instant.epoch, -1.5.hours, Period.parse("P1Y2M3D")?, Json.parse("{\"a\": [1, null]}")?, Place("Łódź", 90), List(Place("a\"b", 1), Place("", 2)), List("x,y", "q\"\\", "", "NULL", "it's"), Vector(Mood.Sad, Mood.Happy), Vector(Some(1), None), Mood.Sad)
         |print(db.run("insert into everything values (${x.aLong}, ${x.small}, ${x.real}, ${x.exact}, ${x.isOn}, ${x.raw}, ${x.day}, ${x.clock}, ${x.here}, ${x.at}, ${x.took}, ${x.every}, ${x.extra}, ${x.place}, ${x.places}, ${x.tags}, ${x.moods}, ${x.maybe}, ${x.mood})")?)
         |print(db.one[All]("select * from everything")? == x)
         |print(db.one[(String, String, String, String, String, String)]("select day, clock, here, at, took, every from everything")?)
         |vl lists = Lists(Vector(true, false), Vector(0.1, -1e300), Vector(Decimal("1.10")), Vector(Date(2024, 2, 29)), Vector(Instant.epoch, Instant.epoch + 1.microseconds), Vector("ab".toBytes, Bytes()), Vector())
         |print(db.one[Lists]("select ${lists.a} as a, ${lists.b} as b, ${lists.c} as c, ${lists.d} as d, ${lists.e} as e, ${lists.f} as f, ${lists.g} as g")? == lists)
         |vl large = Decimal("12345678901234567890.123456789")
         |print(db.one[(Decimal, Decimal, Decimal, Decimal)]("select ${large}, 0.1, 12, ${Decimal("0.00001")}")?)
         |// What other programs write into columns for times
         |print(db.one[(Instant, Instant, Instant, DateTime, Time, Date)]("select '2026-01-02T03:04:05+02:00', 1767323045, '2026-01-02 03:04', '2026-01-02', '03:04', date('2026-01-02')")?)
         |print(db.one[(Bool, Double, Long, Long)]("select 'TRUE', 1, 2.0, '12'")?)
         |print(db.one[(Duration, Duration)]("select '-12:30:05.5', 'PT1M0.000001S'")?)
         |vl long = "${(1 to 100000).toVector.map(i => "é").join("")}"
         |print(db.one[String]("select $long")? == long)
         |print(db.one[(Long, Long, Double)]("select ${-9223372036854775807L}, 9223372036854775807, ${0.1}")?)""".stripMargin,
      kinds
    )(
      "1", "true", "(1999-12-31, 23:59:58.123456, 2026-02-03 04:05:00, 1970-01-01 00:00:00, PT-5400S, P14M3D)", "true",
      "(12345678901234567890.123456789, 0.1, 12, 0.00001)",
      "(2026-01-02T01:04:05Z, 2026-01-02T03:04:05Z, 2026-01-02T03:04:00Z, 2026-01-02T00:00, 03:04, 2026-01-02)",
      "(true, 1.0, 2, 12)", "(-PT12H30M5.5S, PT1M0.000001S)", "true", "(-9223372036854775807, 9223372036854775807, 0.1)"
    )
  }

  test("lists in a query, and parts of queries") {
    check(
      """|vl db = Sqlite.open("sqlite::memory:")?
         |db.runScript("create table t (id integer primary key, name text); insert into t values (1, 'a'), (2, 'b'), (3, 'c')")?
         |vl ids = List(1, 3)
         |vl none = List[Int]()
         |vl name = "O'Neil; drop table x --"
         |vl filter: Sql = "id in ($ids)"
         |print(db.all[(Int, String)]("select id, $name from t where $filter order by ${Sql.name("id")} desc")?)
         |print(db.all[Int]("select id from t where id in ($none)")?)
         |print(db.all[Int]("select id from t where id not in ($none) and name IN ( ${List("a", "c")} )")?)
         |print(db.all[Int]("select id from t where id in (${Sql.join(ids.map(i => named(i)))})")?)
         |print(db.all[Int]("select t.id from t, json_each($ids) e where e.value = t.id")?)
         |print(db.run("update t set name = 'x' where id in ($ids)"))
         |print(db.run("select 1"))
         |print(db.one[Int]("insert into t (name) values ('d') returning id"))
         |print(db.one[Int]("select count(*) from t where name regexp 'x'").isOk)""".stripMargin,
      "fn named(i: Int): Sql = \"$i\""
    )("Vector((3, O'Neil; drop table x --), (1, O'Neil; drop table x --))", "Vector()", "Vector(1, 3)", "Vector(1, 3)", "Vector(1, 3)", "Ok(2)", "Ok(0)", "Ok(4)", "false")
  }

  project.test("migrations and checks") { folder =>
    checkCommands(folder, "sqlite:shop.db", "integer primary key", List("src/main.jez:11:3: the query gives 2 columns, but the type in the program needs more", "src/main.jez:12:3: no such column: nam"))
    // Nothing of a file with a mistake counts.
    write(folder, "migrations/3_wrong.sql", "create table shop_other (id int);")
    assertEquals(shown(folder)(DatabaseTools.migrate), (0, "applied 3_wrong.sql"))
  }

  test("mistakes") {
    check(
      """|vl db = Sqlite.open(":memory:")?
         |print(shown(db.one[Int]("select 3000000000 as a")))
         |print(shown(db.one[Int]("select null as age")))
         |print(shown(db.one[Int]("select 'a' as name")))
         |print(shown(db.one[Int]("select 1, 2")))
         |print(shown(db.one[(Int, Int)]("select 1")))
         |print(shown(db.one[Int]("select 1 where false")))
         |print(shown(db.one[Int]("select value from json_each('[1, 2]')")))
         |print(shown(db.one[Mood]("select 'Angry' as mood")))
         |print(shown(db.one[Place]("select 'x' as city")))
         |print(shown(db.one[Vector[Int]]("select '[1, \"a\"]' as grid")))
         |print(shown(db.one[Date]("select '2026-02-30' as day")))
         |print(shown(db.one[Bool]("select 2 as flag")))
         |print(shown(db.first[Int](Sql.raw("select ?"))))
         |print(shown(db.run("selec 1")))
         |print(shown(db.run("select a\nfrom nowhere\nwhere x")))
         |print(shown(db.run("select 1; select 2")))
         |print(shown(db.run("  ")))
         |print(shown(db.runScript("create table a (b int); insert into a values (1); insert into nowhere values (1)")))
         |print(shown(db.one[Int]("select count(*) from a")))
         |print(shown(db.notify("a", "b")))
         |print(shown(db.listen("a").map(s => 1)))
         |db.runScript("create table rules (id integer primary key, age int not null check (age > 0), other int references rules)")?
         |db.run("insert into rules values (1, 1, null)")?
         |vl errors = Vector[Sql]("insert into rules values (1, 1, null)", "insert into rules values (2, null, null)", "insert into rules values (2, -1, null)", "insert into rules values (2, 1, 9)").map(q => db.run(q))
         |for (e : errors) e match {
         |  case Err(e) => print("${e.problem} ${e.code} ${e.table} ${e.column} ${e.constraint}")
         |  case Ok(_)  => print("?")
         |}
         |print(db.one[Int]("select 1")?)
         |db.runScript("create table grown (a int); insert into grown values (1)")?
         |print(db.all[Int]("select * from grown")?)
         |db.runScript("alter table grown add column b int")?
         |print(shown(db.all[Int]("select * from grown")))
         |print(shown(db.all[(Int, Int+)]("select * from grown")))
         |db.close()
         |print(shown(db.one[Int]("select 1")))
         |print(shown(Sqlite.open("no/such/folder/a.db")))
         |print(shown(Sqlite.open("")))
         |print(shown(Sqlite.open("missing.db", readOnly = true)))""".stripMargin,
      "enum Mood { case Happy, Sad }\nrecord Place(city: String, zip: Int)"
    )(
      "the column 'a' has a value of the type bigint that doesn't fit the type in the program",
      "the column 'age' is null, but the type in the program doesn't allow that. Write a '+' behind the type",
      "the column 'name' has the text \"a\", which can't be a whole number of this size",
      "the query gives 2 columns, but the type in the program has room for 1",
      "the query gives 1 column, but the type in the program needs more",
      "the query found no row", "the query found more than one row",
      "the column 'mood': expected \"Happy\" or \"Sad\", found \"Angry\"",
      "the query gives no column 'zip', only city",
      "the column 'grid' has the text \"[1, \"a\"]\", which can't be a list with whole numbers",
      "the column 'day' has the text \"2026-02-30\", which can't be a Date",
      "the column 'flag' has the number 2, which can't be a Bool",
      "the query needs 1 value, but has 0. Only '$' in a text of the program makes them",
      "near \"selec\": syntax error, at: selec 1",
      "no such table: nowhere",
      "there are several queries. Use 'runScript' for them",
      "there is no query in the text",
      "no such table: nowhere",
      "no such table: a",
      "this database has no messages", "this database has no messages",
      "Unique 1555 rules id ", "NotNull 1299 rules age ", "Check 275   age > 0", "ForeignKey 787   ", "1", "Vector(1)", "the query gives 2 columns, but the type in the program has room for 1", "Vector((1, None))",
      "this database is closed",
      "can't open the database 'no/such/folder/a.db': unable to open database file",
      "a database needs a path, or ':memory:'",
      "can't open the database 'missing.db': unable to open database file"
    )
  }

  test("transactions") {
    check(
      """|for (path : List(":memory:", "test.db")) {
         |  vl db = Sqlite.open(path)?
         |  db.runScript("drop table if exists items; create table items (id int primary key, name text unique not null)")?
         |  print(shown(db.transaction(tx => {
         |    tx.run("insert into items values (1, 'a')")?
         |    print(tx.transaction(t2 => { t2.run("insert into items values (2, 'b')")?; t2.run("insert into items values (3, 'a')") }).isOk)
         |    print(tx.one[Long]("select count(*) from items")?)
         |    tx.run("insert into items values (3, 'c')")
         |  })))
         |  vl failed: Result[Int, Error] = db.transaction(tx => {
         |    tx.run("insert into items values (5, 'e')")?
         |    Err(SqlError(SqlProblem.Other, "no"))
         |  })
         |  print(shown(failed))
         |  print(shown(db.transaction(tx => tx.run("insert into items values (9, 'i')"), readOnly = true)))
         |  print(shown(db.transaction(tx => { print(shown(tx.transaction(t2 => t2.run("delete from items"), readOnly = true))); tx.run("insert into items values (10, 'j')") })))
         |  vl kept = db.transaction(tx => Ok(tx))?
         |  print(shown(kept.run("select 1")))
         |  print(shown(db.transaction(tx => { vl t3 = tx.transaction(t2 => { print(shown(tx.run("select 1"))); Ok(t2) })?; t3.run("select 1") })))
         |  // An inner one that is cancelled, and after it the outer one goes on.
         |  print(shown(db.transaction(tx => {
         |    vl inner = Future { tx.transaction(t2 => { t2.run("delete from items")?; sleep(60.seconds); Ok(1) }, readOnly = false) }
         |    sleep(50.milliseconds)
         |    inner.cancel()
         |    sleep(20.milliseconds)
         |    tx.one[Int]("select count(*) from items")
         |  })))
         |  // A stream that outlives its transaction
         |  vl late = db.transaction(tx => Ok(tx.stream[Int]("select id from items", rows = 1)))?
         |  print(shown(late.toVector()))
         |  // Nobody waits for the rest of this one any more.
         |  vl lost = Future { db.transaction(tx => { tx.run("insert into items values (7, 'g')")?; sleep(60.seconds); Ok(1) }) }
         |  sleep(100.milliseconds)
         |  lost.cancel()
         |  print(db.within(5.seconds).run("insert into items values (7, 'g')")?)
         |  print(db.transaction(tx => { print(tx.stream[Int]("select id from items order by id", rows = 2).take(1).toVector()); tx.run("insert into items values (8, 'h')") }))
         |  print(db.all[(Int, String)]("select id, name from items order by id")?)
         |  vl adding = (1 to 40).toVector.map(i => Future { db.transaction(tx => { vl n = tx.one[Int]("select max(id) from items")?; sleep(1.milliseconds); tx.run("insert into items values (${n + 1}, ${"n$i"})") }).isOk })
         |  print(adding.map(f => f.await()).filter(ok => ok).size)
         |  print(db.one[(Int, Int)]("select count(*), max(id) from items")?)
         |}""".stripMargin
    )(List(1, 2).flatMap(_ => List("false", "1", "1", "no", "attempt to write a readonly database", "attempt to write a readonly database", "1", "the transaction has ended, so nothing can use it any more", "there is a transaction inside of this one, so only that can use the database until it is over", "the transaction has ended, so nothing can use it any more", "3", "the transaction has ended, so nothing can use it any more", "1", "Ok(Vector(1))", "Ok(1)", "Vector((1, a), (3, c), (7, g), (8, h), (10, j))", "40", "(45, 50)"))*)
  }

  test("a file with several connections") {
    check(
      """|vl db = Sqlite.open("sqlite:test.db", connections = 2, timeout = 400.milliseconds)?
         |vl other = Sqlite.open("test.db", timeout = 300.milliseconds)?
         |db.runScript("drop table if exists t; create table t (id integer primary key, name text)")?
         |print(db.one[String]("pragma journal_mode")?)
         |// Others read what was there before, while one writes.
         |print(shown(db.transaction(tx => {
         |  tx.run("insert into t values (1, 'a')")?
         |  print(db.one[Int]("select count(*) from t")?)
         |  print(shown(db.run("insert into t values (2, 'b')")))
         |  print(shown(other.run("insert into t values (2, 'b')")))
         |  Ok(1)
         |})))
         |print(other.one[Int]("select count(*) from t")?)
         |// It waits until the other one is done.
         |vl long = Future { other.transaction(tx => { tx.run("insert into t values (3, 'c')")?; sleep(150.milliseconds); Ok(1) }) }
         |sleep(50.milliseconds)
         |print(shown(db.run("insert into t values (4, 'd')")))
         |long.await()?
         |// Streams and transactions have connections for themselves.
         |print(shown(db.transaction(a => db.transaction(b => { print(shown(db.one[Int]("select 1"))); Ok(a.one[Int]("select count(*) from t")? + b.one[Int]("select count(*) from t")?) }, readOnly = true), readOnly = true)))
         |vl rows = db.stream[Int]("select id from t order by id", rows = 1)
         |print(rows.take(2).toVector())
         |print(db.one[Int]("select count(*) from t")?)
         |vl forever = "with recursive n(i) as (select 1 union all select i + 1 from n) select count(*) from n"
         |print(shown(db.within(100.milliseconds).one[Int](Sql.raw(forever))))
         |print(db.one[Int]("select count(*) from t")?)
         |vl reader = Sqlite.open("test.db", readOnly = true)?
         |print(reader.one[Int]("select count(*) from t")?)
         |print(shown(reader.run("delete from t")))
         |print(shown(db.run("pragma foreign_keys")))
         |db.close()
         |print(shown(db.run("delete from t")))
         |other.runScript("drop table t")?""".stripMargin
    )(
      "wal", "0", "others have written to the database for longer than PT0.4S", "another program has the database for itself for longer than PT0.3S", "1", "1", "1",
      "no connection was free within PT0.4S, because transactions and streams have all 2", "6", "Ok(Vector(1, 3))", "3", "the query took longer than PT0.1S", "3", "3",
      "attempt to write a readonly database", "0", "this database is closed"
    )
  }

  private val many =
    """|vl db = Sqlite.open("test.db")?
       |db.runScript("drop table if exists numbers; create table numbers (a int, b text)")?
       |vl rows = (1 to 20000).toVector.map(i => (i, "name $i"))
       |print(db.copyInto("numbers", rows))
       |print(db.copyStreamInto("numbers", rows.toStream.filter(r => r[0] % 2 == 0))?)
       |print(db.copyStreamInto("numbers", rows.toStream.tryMap(r => if (r[0] < 9000) Ok(r) else Err(SqlError(SqlProblem.Other, "stop")))).mapErr(e => e.message))
       |print(db.copyInto("nowhere", rows).mapErr(e => e.message))
       |print(db.one[(Int, Int)]("select count(*), sum(a) from numbers")?)
       |vl reads = (1 to 200).toVector.map(i => Future { db.one[Int]("select count(*) from numbers where a <= $i").getOrElse(-1) })
       |vl writes = (1 to 100).toVector.map(i => Future { db.run("insert into numbers values (${-i}, 'x')").getOrElse(-1L) })
       |print(reads.map(f => f.await()).sum)
       |print(writes.map(f => f.await()).sum)
       |print(db.stream[(Int, String)]("select a, b from numbers where a > 0").map(r => r[0].toLong).toVector().map(v => v.sum))
       |vl gone = (1 to 20).toVector.map(i => Future { db.transaction(tx => { tx.run("delete from numbers")?; sleep(20.seconds); Ok(1) }) })
       |sleep(20.milliseconds)
       |for (f : gone) f.cancel()
       |print(db.one[Int]("select count(*) from numbers")?)
       |db.run("delete from numbers where a < 0")""".stripMargin
  private val manyShown = List("Ok(20000)", "10000", "Err(stop)", "Err(no such table: nowhere)", "(30000, 300020000)", "30100", "100", "Ok(300020000)", "30100")

  test("many rows, and many queries at once")(check(many, "import jez.stream.*")(manyShown*))

  test("queries have no races") {
    for options <- List("-fsanitize=thread", "-fsanitize=address"); outcome <- runWith(program(many, "import jez.stream.*"), BuildMode.Release, List(4), List(options)) do
      assertEquals(outcome, Outcome(0, manyShown.map(_ + "\n").mkString, ""), options)
  }
