package jez

import java.net.{InetAddress, ServerSocket}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Files
import java.util.Base64
import java.util.concurrent.TimeUnit

import scala.util.{Try, Using}

import jez.lower.BuildMode

/** The package `mysql`, with servers in Docker. Without Docker, or without the image of a server, its tests are skipped. */
class MysqlSuite extends Certificates, DatabaseCommands:

  private enum Server(val image: String):
    case Mysql extends Server("mysql:8.4")
    case Maria extends Server("mariadb:10.11")

  private val running = java.util.concurrent.ConcurrentHashMap[Server, (String, Int)]()

  private def docker(arguments: String*): (Int, String) =
    val process = ProcessBuilder(("docker" +: arguments)*).redirectErrorStream(true).start()
    val output = String(process.getInputStream.readAllBytes(), UTF_8).trim
    (process.waitFor(), output)

  private lazy val images: String = Try(docker("image", "ls", "--format", "{{.Repository}}:{{.Tag}}")).toOption.collect { case (0, all) => all }.getOrElse("")

  private def port(server: Server): Int =
    assume(images.linesIterator.contains(server.image), s"this test needs Docker with ${server.image}")
    running.computeIfAbsent(server, _ => start(server))._2

  private def start(server: Server): (String, Int) =
    val port = Using.resource(ServerSocket(0, 1, InetAddress.getLoopbackAddress))(_.getLocalPort)
    def encoded(name: String) = Base64.getEncoder.encodeToString(Files.readAllBytes(folder.resolve(name)))
    val (daemon, more, old) = server match
      case Server.Mysql => ("mysqld", "--mysql-native-password=ON", "identified with mysql_native_password by 'old'")
      case Server.Maria => ("mariadbd", "", "identified by 'old'")
    val prepare =
      s"""|echo "$$CERTIFICATE" | base64 -d > /tmp/server.pem
          |echo "$$KEY" | base64 -d > /tmp/server.key
          |chown mysql /tmp/server.*; chmod 600 /tmp/server.key
          |cat > /docker-entrypoint-initdb.d/users.sql <<'EOF'
          |create user secret@'%' identified by 'p@ss:/w%rd' require ssl;
          |create user old@'%' $old;
          |create user nobody@'%' identified by '';
          |grant all on jez.* to secret@'%', old@'%', nobody@'%';
          |EOF
          |exec timeout 1200 docker-entrypoint.sh $daemon --ssl-cert=/tmp/server.pem --ssl-key=/tmp/server.key --innodb-flush-log-at-trx-commit=0 --skip-log-bin --max-connections=300 $more
          |""".stripMargin
    val names = List("MYSQL", "MARIADB").flatMap(name => List("-e", s"${name}_ROOT_PASSWORD=root-test", "-e", s"${name}_DATABASE=jez", "-e", s"${name}_USER=jez", "-e", s"${name}_PASSWORD=jez-test"))
    val (status, id) = docker((List("run", "-d", "--rm", "--label", "jez-test", "-p", s"127.0.0.1:$port:3306", "-e", s"CERTIFICATE=${encoded("good.pem")}", "-e", s"KEY=${encoded("good.key")}") ++ names ++ List(server.image, "sh", "-c", prepare))*)
    assertEquals(status, 0, id)
    val container = id.linesIterator.toList.last
    val client = if server == Server.Mysql then "mysql" else "mariadb"
    // It starts once without the network to prepare everything.
    val isReady = (1 to 400).exists { _ =>
      val answers = docker("exec", container, client, "--protocol=tcp", "-h", "127.0.0.1", "-u", "jez", "-pjez-test", "-e", "select 1", "jez")._1 == 0
      if !answers then TimeUnit.MILLISECONDS.sleep(200)
      answers
    }
    assert(isReady, docker("logs", container)._2)
    (container, port)

  override def afterAll(): Unit =
    running.values.forEach((container, _) => docker("kill", container): Unit)
    super.afterAll()

  private def program(server: Server, body: String, more: String): String =
    s"""|import jez.json.*
        |import jez.net.*
        |import jez.sql.*
        |import jez.time.*
        |import mysql.Mysql
        |
        |$more
        |fn shown[T](r: Result[T, Error]): String = r match {
        |  case Ok(x)  => "$$x"
        |  case Err(e) => e.message
        |}
        |fn main(): Result[Unit, Error] = {
        |  vl address = "mysql://jez:jez-test@localhost:${port(server)}/jez"
        |  vl db = Mysql.open(address)?
        |${body.linesIterator.map("  " + _).mkString("\n")}
        |  Ok(())
        |}
        |""".stripMargin

  private def check(server: Server, body: String, more: String)(output: String*)(using munit.Location): Unit =
    for mode <- BuildMode.values; outcome <- runWith(program(server, body, more), mode, List(1, 4)) do
      assertEquals(outcome, Outcome(0, output.map(_ + "\n").mkString, ""), s"$mode, $server")

  /** The same for each server */
  private def testAll(name: String, body: String, more: String = "", maria: Map[String, String] = Map.empty)(output: String*)(using munit.Location): Unit =
    for server <- Server.values do
      test(s"$name, with $server")(check(server, body, more)(output.map(line => if server == Server.Maria then maria.getOrElse(line, line) else line)*))

  testAll(
    "queries from code",
    """|db.runScript("drop table if exists people, order_item, event; create table people (id int auto_increment primary key, name varchar(100) unique not null, age int, city varchar(100) not null, joined date not null); create table order_item (id int, user_id int, kind varchar(10), price decimal(10, 2), tags json); create table event (id int, at datetime(6), here datetime(6), clock time(6), half double, is_on boolean)")?
       |""".stripMargin + OtherDatabases.queries.replace("Decimal(\"2.5\")", "Decimal(\"2.5\")"),
    OtherDatabases.types
  )(OtherDatabases.shown.map(_.replace("2.5)", "2.50)").replace("(30)), (Ann, Some(2.50))", "(30.00)), (Ann, Some(2.50))").replace("Tea, 4)", "Tea, 4.00)").replace("Pot, 30)", "Pot, 30.00)").replace("Some(4)", "Some(4.00)").replace("32.5,", "32.50,"))*)

  private val kinds =
    """|enum Mood { case Happy, Sad }
       |record Place(city: String, zip: Int)
       |record All(aLong: Long, small: Short, real: Float, exact: Decimal, isOn: Bool, raw: Bytes, day: Date, clock: Time, here: DateTime, at: Instant, took: Duration, every: Period, extra: Json, place: Place, places: List[Place], tags: List[String], moods: Vector[Mood], maybe: Vector[Int+], mood: Mood)
       |record Lists(a: Vector[Bool], b: Vector[Double], c: Vector[Decimal], d: Vector[Date], e: Vector[Instant], f: Vector[Bytes], g: Vector[Long])""".stripMargin

  testAll(
    "all types",
    """|db.runScript("drop table if exists everything; create table everything (a_long bigint, small smallint, `real` float, exact numeric(20, 3), is_on boolean, raw varbinary(20), day date, clock time(6), here datetime(6), at timestamp(6) null, took time(6), every varchar(20), extra json, place json, places json, tags json, moods json, maybe json, mood varchar(20))")?
       |vl x = All(-5000000000L, -7, 1.1f, Decimal("-12345.678"), true, "aé\\".toBytes, Date(1999, 12, 31), Time(23, 59, 58, 123456000), DateTime(Date(2026, 2, 3), Time(4, 5, 0, 0)), Instant.epoch + 5.seconds, -1.5.hours, Period.parse("P1Y2M3D")?, Json.parse("{\"a\": [1, null]}")?, Place("Łódź", 90), List(Place("a\"b", 1), Place("", 2)), List("x,y", "q\"\\", "", "NULL", "it's"), Vector(Mood.Sad, Mood.Happy), Vector(Some(1), None), Mood.Sad)
       |print(db.run("insert into everything values (${x.aLong}, ${x.small}, ${x.real}, ${x.exact}, ${x.isOn}, ${x.raw}, ${x.day}, ${x.clock}, ${x.here}, ${x.at}, ${x.took}, ${x.every}, ${x.extra}, ${x.place}, ${x.places}, ${x.tags}, ${x.moods}, ${x.maybe}, ${x.mood})")?)
       |print(db.one[All]("select * from everything")? == x)
       |print(db.one[(Int, Int)]("select count(*), count(at) from everything where at = ${x.at} and took = ${x.took} and exact = ${x.exact} and day = ${x.day} and is_on = ${x.isOn}")?)
       |vl lists = Lists(Vector(true, false), Vector(0.1, -1e300), Vector(Decimal("1.10")), Vector(Date(2024, 2, 29)), Vector(Instant.epoch, Instant.epoch + 1.microseconds), Vector("ab".toBytes, Bytes()), Vector())
       |print(db.one[Lists]("select ${lists.a} as a, ${lists.b} as b, ${lists.c} as c, ${lists.d} as d, ${lists.e} as e, ${lists.f} as f, ${lists.g} as g")? == lists)
       |vl large = Decimal("12345678901234567890.123456789")
       |print(db.one[(Decimal, Decimal, Decimal, Double)]("select ${large}, 0.1, 12, 1.5e0")?)
       |print(db.one[(Long, Int, Int, Int, Int)]("select cast(-1 as signed), cast(200 as unsigned), year('2026-01-02'), b'101', 2.0")?)
       |print(shown(db.one[Long]("select 18446744073709551615 as big")))
       |vl long = "${(1 to 100000).toVector.map(i => "é").join("")}"
       |print(db.one[String]("select $long")? == long)
       |print(db.one[(Long, Double, Bool)]("select ${-9223372036854775807L}, ${0.1}, ${true}")?)
       |vl none: Int+ = None
       |print(db.one[Int+]("select ${none}")?)""".stripMargin,
    kinds
  )("1", "true", "(1, 1)", "true", "(12345678901234567890.123456789, 0.1, 12, 1.5)", "(-1, 200, 2026, 5, 2)", "the column 'big' has the number 18446744073709551615, which can't be a whole number of this size", "true", "(-9223372036854775807, 0.1, true)", "None")

  private val schema = "drop table if exists rules, items; create table items (id int primary key, name varchar(50) unique not null); create table rules (id int primary key, age int not null check (age > 0), other int, city varchar(20) not null default 'x', foreign key (other) references items(id))"

  testAll(
    "transactions",
    s"""|db.runScript("$schema")?
        |print(shown(db.transaction(tx => {
        |  tx.run("insert into items values (1, 'a')")?
        |  print(tx.transaction(t2 => { t2.run("insert into items values (2, 'b')")?; t2.run("insert into items values (3, 'a')") }).isOk)
        |  print(tx.one[Long]("select count(*) from items")?)
        |  print(db.one[Long]("select count(*) from items")?)
        |  tx.run("insert into items values (3, 'c')")
        |})))
        |vl failed: Result[Int, Error] = db.transaction(tx => {
        |  tx.run("insert into items values (5, 'e')")?
        |  Err(SqlError(SqlProblem.Other, "no"))
        |})
        |print(shown(failed))
        |print(shown(db.transaction(tx => tx.run("insert into items values (9, 'i')"), readOnly = true)))
        |print(shown(db.transaction(tx => tx.transaction(t2 => tx.run("select 1")))))
        |vl kept = db.transaction(tx => Ok(tx))?
        |print(shown(kept.run("select 1")))
        |print(shown(db.transaction(tx => { vl a = tx.one[Int]("select count(*) from items")?; db.run("insert into items values (20, 'new')")?; vl b = tx.one[Int]("select count(*) from items")?; tx.run("delete from items where id = 20")?; Ok(b - a) }, isolation = Isolation.ReadCommitted)))
        |print(shown(db.transaction(tx => { vl a = tx.one[Int]("select count(*) from items")?; db.run("insert into items values (20, 'new')")?; vl b = tx.one[Int]("select count(*) from items")?; tx.run("delete from items where id = 20")?; Ok(b - a) }, isolation = Isolation.RepeatableRead)))
        |// An inner one that is cancelled in the middle of a query, and one between two of them
        |print(shown(db.transaction(tx => {
        |  vl inner = Future { tx.transaction(t2 => { t2.run("delete from items")?; sleep(60.seconds); Ok(1) }) }
        |  sleep(100.milliseconds)
        |  inner.cancel()
        |  sleep(20.milliseconds)
        |  tx.one[Int]("select count(*) from items")
        |})))
        |// Nobody waits for the rest of this one any more.
        |vl lost = Future { db.transaction(tx => { tx.run("insert into items values (7, 'g')")?; sleep(60.seconds); Ok(1) }) }
        |sleep(100.milliseconds)
        |lost.cancel()
        |print(db.within(5.seconds).run("insert into items values (7, 'g')")?)
        |print(db.transaction(tx => { print(tx.stream[Int]("select id from items order by id", rows = 2).take(1).toVector()); tx.run("insert into items values (8, 'h')") }))
        |// Two that wait for each other. The server ends one of them.
        |vl first = Future { db.transaction(tx => { tx.run("update items set name = 'x1' where id = 1")?; sleep(200.milliseconds); tx.run("update items set name = 'x3' where id = 3") }) }
        |vl second = db.transaction(tx => { tx.run("update items set name = 'y3' where id = 3")?; sleep(200.milliseconds); vl r = tx.run("update items set name = 'y1' where id = 1"); if (!r.isOk) print(shown(tx.run("insert into items values (99, 'lost')"))) else print("nothing of the transaction has happened, because the server ended it for the sake of another one"); r })
        |print(List(first.await().isOk, second.isOk).filter(ok => ok).size)
        |print(db.all[Int]("select id from items order by id")?)""".stripMargin,
    maria = Map("Cannot execute statement in a READ ONLY transaction." -> "Cannot execute statement in a READ ONLY transaction")
  )("false", "1", "0", "1", "no", "Cannot execute statement in a READ ONLY transaction.", "there is a transaction inside of this one, so only that can use the database until it is over",
    "the transaction has ended, so nothing can use it any more", "1", "0", "2", "1", "Ok(Vector(1))", "Ok(1)", "nothing of the transaction has happened, because the server ended it for the sake of another one", "1", "Vector(1, 3, 7, 8)")

  testAll(
    "mistakes",
    s"""|db.runScript("$schema")?
        |print(shown(db.one[Int]("select 3000000000 as a")))
        |print(shown(db.one[Int]("select null as age")))
        |print(shown(db.one[Int]("select 'a' as name")))
        |print(shown(db.one[Int]("select 1, 2")))
        |print(shown(db.one[(Int, Int)]("select 1")))
        |print(shown(db.one[Int]("select 1 from items")))
        |print(shown(db.one[Int]("select 1 union all select 2")))
        |print(shown(db.first[Int]("select 1 union all select 2 union all select 3")))
        |print(shown(db.one[Date]("select 'x' as day")))
        |print(shown(db.first[Int](Sql.raw("select ?"))))
        |print(shown(db.run("selec 1")))
        |print(shown(db.run("select a from nowhere")))
        |print(shown(db.run("select nam from items")))
        |print(shown(db.run("select 1; select 2")))
        |print(shown(db.runScript("insert into items values (1, 'a'); insert into items values (1, 'b')")))
        |print(shown(db.one[Int]("select count(*) from items")))
        |print(shown(db.notify("a", "b")))
        |print(shown(db.listen("a").map(s => 1)))
        |db.run("insert into items values (1, 'a')")?
        |vl errors = Vector[Sql]("insert into items values (1, 'b')", "insert into rules values (2, null, 1, 'x')", "insert into rules values (2, -1, 1, 'x')", "insert into rules values (2, 1, 9, 'x')", "insert into rules (id) values (1)").map(q => db.run(q))
        |for (e : errors) e match {
        |  case Err(e) => print("$${e.problem} $${e.code} $${e.table} $${e.column} $${e.constraint}")
        |  case Ok(_)  => print("?")
        |}
        |print(shown(db.into[Item].insert(NewItem("a"))))
        |print(shown(db.one[(String, String)]("show variables like 'autocommit'")))
        |print(db.run("update items set name = 'a' where id = 1")?)
        |vl name = "O'Neil\\\\"
        |vl ids = List(1, 3)
        |print(db.all[(Int, String)]("select id, $$name from items where id in ($$ids) order by $${Sql.name("id")}")?)
        |print(db.one[(String, String)]("select 'a' || \\"name\\", 'it''s' from items")?)
        |db.runScript("drop table if exists grown; create table grown (a int); insert into grown values (1)")?
        |print(db.all[Int]("select * from grown")?)
        |db.runScript("alter table grown add column b int")?
        |print(shown(db.all[Int]("select * from grown")))
        |print(shown(db.all[(Int, Int+)]("select * from grown")))
        |db.close()
        |print(shown(db.one[Int]("select 1")))""".stripMargin,
    """|@table("items")
       |record Item(id: Int, name: String)
       |@table("items")
       |record NewItem(name: String)""".stripMargin,
    Map(
      "Unknown column 'nam' in 'field list'" -> "Unknown column 'nam' in 'SELECT'", "Duplicate entry '1' for key 'items.PRIMARY'" -> "Duplicate entry '1' for key 'PRIMARY'",
      "Unique 1062 items  PRIMARY" -> "Unique 1062   PRIMARY", "Check 3819   rules_chk_1" -> "Check 4025 rules  rules.age"
    )
  )(
    "the column 'a' has a value of the type bigint that doesn't fit the type in the program",
    "the column 'age' is null, but the type in the program doesn't allow that. Write a '+' behind the type",
    "the column 'name' has the text \"a\", which can't be a whole number of this size",
    "the query gives 2 columns, but the type in the program has room for 1",
    "the query gives 1 column, but the type in the program needs more",
    "the query found no row", "the query found more than one row", "Some(1)",
    "the column 'day' has the text \"x\", which can't be a Date",
    "the query needs 1 value, but has 0. Only '$' in a text of the program makes them",
    "syntax error near 'selec 1' at line 1", "Table 'jez.nowhere' doesn't exist", "Unknown column 'nam' in 'field list'", "syntax error near 'select 2' at line 1",
    "Duplicate entry '1' for key 'items.PRIMARY'", "0", "this database has no messages", "this database has no messages",
    "Unique 1062 items  PRIMARY", "NotNull 1048  age ", "Check 3819   rules_chk_1", "ForeignKey 1452 rules  rules_ibfk_1", "NotNull 1364  age ",
    "Field 'id' doesn't have a default value", "(autocommit, ON)", "1", "Vector((1, O'Neil\\))", "(aa, it's)", "Vector(1)",
    "the query gives 2 columns, but the type in the program has room for 1", "Vector((1, None))", "this database is closed"
  )

  private val many =
    """|db.runScript("drop table if exists numbers; create table numbers (a int, b varchar(50))")?
       |vl rows = (1 to 20000).toVector.map(i => (i, "name $i"))
       |print(db.copyInto("numbers", rows))
       |print(db.copyStreamInto("numbers", rows.toStream.filter(r => r[0] % 2 == 0))?)
       |print(db.copyStreamInto("numbers", rows.toStream.tryMap(r => if (r[0] < 9000) Ok(r) else Err(SqlError(SqlProblem.Other, "stop")))).mapErr(e => e.message))
       |print(db.one[(Int, Int)]("select count(*), sum(a) from numbers")?)
       |vl reads = (1 to 300).toVector.map(i => Future { db.one[Int]("select count(*) from (select a from numbers limit 100) t where a <= $i").getOrElse(-1) })
       |vl writes = (1 to 100).toVector.map(i => Future { db.run("insert into numbers values (${-i}, 'x')").getOrElse(-1L) })
       |print(reads.map(f => f.await()).filter(n => n > 0).size)
       |print(writes.map(f => f.await()).sum)
       |print(db.stream[(Int, String)]("select a, b from numbers where a > 0").map(r => r[0].toLong).toVector().map(v => v.sum))
       |vl gone = (1 to 20).toVector.map(i => Future { db.transaction(tx => { tx.run("delete from numbers where a = $i")?; sleep(20.seconds); Ok(1) }) })
       |sleep(50.milliseconds)
       |for (f : gone) f.cancel()
       |print(db.one[Int]("select count(*) from numbers")?)
       |vl large = "${rows.join("")}${rows.join("")}"
       |vl texts = db.all[String]("select concat($large, a) from numbers where a between 1 and 40")?
       |print(texts.map(t => t.size - large.size).sum)""".stripMargin
  private val manyShown = List("Ok(20000)", "10000", "Err(stop)", "(30000, 300020000)", "300", "100", "Ok(300020000)", "30100", "107")

  testAll("many rows, and many queries at once", many, "import jez.stream.*")(manyShown*)

  for options <- List("thread", "address") do
    test(s"queries have no races or wrong addresses, with -fsanitize=$options") {
      for outcome <- runWith(program(Server.Mysql, many, "import jez.stream.*"), BuildMode.Release, List(4), List(s"-fsanitize=$options")) do
        assertEquals(outcome, Outcome(0, manyShown.map(_ + "\n").mkString, ""), options)
    }

  testAll(
    "time limits, and queries that nobody waits for any more",
    """|vl own = "%sleep(30%"
       |fn active: Long = db.one[Long]("select count(*) from information_schema.processlist where info like $own and info not like '%processlist%'").getOrElse(-1L)
       |print(shown(db.within(200.milliseconds).run("select sleep(30.1)")))
       |vl slow = Future { db.run("select sleep(30.2)") }
       |sleep(300.milliseconds)
       |print(active)
       |slow.cancel()
       |mt tries = 0
       |while (active > 0L && tries < 50) { sleep(100.milliseconds); tries += 1 }
       |print(active)
       |vl few = Mysql.open(address, timeout = 300.milliseconds, connections = 1)?
       |few.transaction(tx => {
       |  print(few.one[Int]("select 1").isOk)
       |  // Two at once on one connection wait for each other.
       |  vl other = Future { tx.one[Int]("select 2 from (select sleep(0.1)) t") }
       |  vl own = tx.one[Int]("select 1")?
       |  Ok(own + other.await()?)
       |})?
       |print(few.one[Int]("select 1")?)
       |few.run("kill connection_id()")
       |print(few.one[Int]("select 1")?)""".stripMargin
  )("the query took longer than PT0.2S", "1", "0", "false", "1", "1")

  for server <- Server.values do
    project.test(s"migrations and checks, with $server") { folder =>
      docker("exec", { port(server); running.get(server)._1 }, if server == Server.Mysql then "mysql" else "mariadb", "-u", "jez", "-pjez-test", "jez", "-e", "drop table if exists jez_migrations, shop_users, shop_other"): Unit
      val clause = if server == Server.Mysql then "field list" else "SET"
      checkCommands(folder, s"mysql://jez:jez-test@localhost:${port(server)}/jez", "int auto_increment primary key", List("src/main.jez:11:3: the query gives 2 columns, but the type in the program needs more", s"src/main.jez:12:3: Unknown column 'nam' in '$clause'"))
      // MySQL can't undo 'create table', so somebody has to look first.
      assertEquals(shown(folder)(DatabaseTools.migrate)._1, 1)
    }

  test("ways to log in") {
    for server <- Server.values do
      val at = s"localhost:${port(server)}/jez"
      check(
        server,
        s"""|vl trust = Trust.read("${folder.resolve("ca.pem")}")?
            |fn told(address: String, trust: Trust+ = None): String = Mysql.open(address, trust = trust).flatMap(d => d.one[Int]("select 1")) match {
            |  case Ok(x)  => "$$x"
            |  case Err(e) => "$${e.problem}: $${_after(e.message)}"
            |}
            |// The first time, the server of MySQL needs the password itself.
            |print(told("mysql://secret:p%40ss%3A%2Fw%25rd@$at?sslmode=require", Some(trust)))
            |print(told("mysql://secret:p%40ss%3A%2Fw%25rd@$at"))
            |print(told("mysql://jez:jez-test@$at?sslmode=require", Some(trust)))
            |print(told("mysql://jez:jez-test@$at?sslmode=require"))
            |print(told("mariadb://old:old@$at"))
            |print(told("mysql://nobody@$at"))
            |print(told("mysql://jez:wrong@$at"))
            |print(told("mysql://jez:jez-test@localhost:${port(server)}/none"))
            |print(told("mysql://jez:jez-test@localhost:${port(server)}"))
            |print(told("mysql://jez:jez-test@$at?sslmode=prefer"))
            |print(told("postgres://jez@$at"))
            |print(told("mysql://jez@localhost:1/jez"))""".stripMargin,
        s"""fn _after(text: String): String = text.replace("no connection to the database ", "").replace("${port(server)}", "PORT").split("'@")[0]"""
      )(
        "1", "Refused: 'jez' at localhost:PORT: Access denied for user 'secret", "1",
        "Connection: 'jez' at localhost:PORT: the certificate can't be trusted: unable to get local issuer certificate", "1", "1",
        "Refused: 'jez' at localhost:PORT: Access denied for user 'jez", "Refused: 'none' at localhost:PORT: Access denied for user 'jez",
        "Connection: this is not an address like 'mysql://user:password@host/database': it has no database",
        "Connection: this is not an address like 'mysql://user:password@host/database': 'sslmode=prefer' would go on without TLS if somebody on the way asks for that. Use 'require' or 'disable'",
        "Connection: this is not an address like 'mysql://user:password@host/database': it has to start with 'mysql://'",
        "Connection: 'jez' at localhost:1: can't connect to localhost:1: Connection refused"
      )
  }
