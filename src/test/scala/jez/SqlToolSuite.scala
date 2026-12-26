package jez

import java.io.ByteArrayOutputStream
import java.nio.file.{Files, Path}

import jez.lower.BuildMode

/** The commands `jez sql migrate` and `jez sql check`. */
class SqlToolSuite extends Databases:

  private val source =
    """import jez.sql.*
      |
      |@table("users")
      |record User(id: Int, name: String, age: Int+)
      |@table("users")
      |record NewUser(name: String)
      |record Lost(id: Int)
      |enum Kind { case A, B }
      |
      |fn find[T: _SqlRow](db: Database, q: Sql): Result[Vector[T], SqlError] = db.all[T](q)
      |fn right(db: Database, name: String, ids: List[Int], kind: Kind): Result[Unit, Error] = {
      |  db.all[User]("select * from users where name = $name and id = any($ids) and name <> $kind")?
      |  db.from[User].where(age.isEmpty).count()?
      |  db.into[User].insert(NewUser("Bo"))?
      |  Ok(())
      |}
      |""".stripMargin

  private val wrong =
    """fn wrong(db: Database, name: String): Unit = {
      |  db.first[(Int, Int)]("select id, name from users")
      |  db.run("update users set nam = $name")
      |  db.run("update users set age = $name")
      |  db.from[Lost].all()
      |}
      |""".stripMargin

  private val project = FunFixture[Path](setup = _ => Files.createTempDirectory("jez-sql"), teardown = folder => delete(folder.toFile))
  private def delete(file: java.io.File): Unit =
    Option(file.listFiles).foreach(_.foreach(delete))
    file.delete(): Unit

  private def write(folder: Path, name: String, text: String): Unit =
    Files.createDirectories(folder.resolve(name).getParent)
    Files.writeString(folder.resolve(name), text): Unit

  /** What a command prints. */
  private def shown(folder: Path)(command: (Project, Modules) => Int): (Int, String) =
    val out = ByteArrayOutputStream()
    val project = Project.read(folder).fold(fail(_), identity)
    val modules = Dependencies(project, GitCache(folder.resolve("cache"), true), "", false).modules().fold(fail(_), identity)
    val status = Console.withOut(out)(Console.withErr(out)(command(project, modules)))
    (status, out.toString("UTF-8").trim.replace(folder.toString + "/", "").replace(folder.toRealPath().toString + "/", ""))

  project.test("migrations and checks") { folder =>
    assume(sys.env.get("DATABASE_URL").isEmpty, "DATABASE_URL would win over the project")
    val create = "create table users (id serial primary key, name text not null, age int);\ninsert into users (name) values ('Ann');\n"
    write(folder, "project.jp", s"name = shop\nsql { database = \"${address(17)}\", migrations = changes }\ndependencies { postgres { folder = \"${NativePackages.folder("postgres").getParent.toAbsolutePath}\" } }\n")
    write(folder, "src/main.jez", source)
    write(folder, "changes/001_users.sql", "drop table if exists jez_migrations_none, users;\n" + create)
    write(folder, "changes/010_index.sql", "-- no transaction\ncreate index concurrently on users (name);\n")
    write(folder, "changes/2_more.sql", "alter table users add column city text;\n")
    def migrate() = shown(folder)(DatabaseTools.migrate)
    def check() = shown(folder)(DatabaseTools.check)
    assertEquals(migrate(), (0, "applied 001_users.sql\napplied 2_more.sql\napplied 010_index.sql"))
    assertEquals(migrate(), (0, "nothing to do"))
    assertEquals(check(), (0, "3 queries are fine. 1 query is put together while the program runs, so nobody can check it before"))

    write(folder, "src/main.jez", source + wrong)
    val (status, problems) = check()
    assertEquals(status, 1)
    assertEquals(
      problems.linesIterator.filter(_.startsWith("src/")).toList,
      List(
        "src/main.jez:18:3: the column 'name' is text, which can't be Int",
        "src/main.jez:19:3: column \"nam\" of relation \"users\" does not exist, at: nam = $1",
        "src/main.jez:20:3: the value $1 is String, but the query needs integer there",
        "src/main.jez:21:3: relation \"lost\" does not exist, at: \"lost\""
      )
    )
  }

  project.test("migrations that can't run") { folder =>
    val address = this.address(14)
    def migrated(files: (String, String)*): String =
      Files.createDirectories(folder.resolve("m"))
      for (name, text) <- files do write(folder, s"m/$name", text)
      val source = s"""import postgres.Postgres
                      |fn main(): Unit = Postgres.open("$address") match {
                      |  case Ok(db) => print(db.migrate("$folder/m").mapErr(e => e.message))
                      |  case Err(e) => print(e.message)
                      |}""".stripMargin
      run(source, BuildMode.Development).output.trim.replace(folder.toString + "/", "")
    assertEquals(migrated(), "Err(there are no files such as '001_users.sql' in 'm')")
    assertEquals(migrated("5_a.sql" -> "create table a (id int);", "7_b.sql" -> "create table b (id int); create tabel c;"), "Err(m/7_b.sql: syntax error at or near \"tabel\", at: tabel c;)")
    assertEquals(migrated("7_b.sql" -> "create table b (id int);"), "Ok(Vector(7_b.sql))")
    assertEquals(migrated("6_c.sql" -> "select 1"), "Err('6_c.sql' is new, but '7_b.sql' with a higher number has already run. Give the new file a higher one)")
    Files.delete(folder.resolve("m/6_c.sql"))
    assertEquals(migrated("5_a.sql" -> "create table a (id int8);"), "Err('5_a.sql' has changed since it ran. Undo that, and put the change into a new file)")
    assertEquals(migrated("5_a.sql" -> "create table a (id int);\r"), "Ok(Vector())")
    assertEquals(migrated("7_c.sql" -> ""), "Err('7_b.sql' and '7_c.sql' have the same number)")
    Files.delete(folder.resolve("m/7_c.sql"))
    assertEquals(migrated("c.sql" -> ""), "Err('m/c.sql' needs a name with a number, such as '001_users.sql')")
  }

  project.test("concurrent migrations keep the same session through a nontransactional command") { folder =>
    write(folder, "m/1_init.sql", "create table applied (id int)")
    write(folder, "m/2_once.sql", "-- no transaction\ninsert into applied select 1 from pg_sleep(0.3)")
    val body = s"""vl other = Postgres.open(address, connections = 1)?
                  |vl one = Future { db.migrate("$folder/m").mapErr(e => e.message) }
                  |vl two = Future { other.migrate("$folder/m").mapErr(e => e.message) }
                  |print(one.await().isOk)
                  |print(two.await().isOk)
                  |print(db.one[Long]("select count(*) from applied")?)
                  |print(other.migrate("$folder/m")?)
                  |db.run("update jez_migrations set checksum = 'pending:test' where name = '2_once.sql'")?
                  |print(other.migrate("$folder/m").isErr)
                  |print(other.one[Long]("select count(*) from applied")?)""".stripMargin
    val out = run(withDatabase(16, body), BuildMode.Development)
    assertEquals(out, Outcome(0, lines(List("true", "true", "1", "Vector()", "true", "1")), ""))
  }

  project.test("a migration whose connection ends before its success is recorded") { folder =>
    write(folder, "m/1_init.sql", "create table halfway (id int)")
    // The insert counts, and then the server ends the connection.
    write(folder, "m/2_once.sql", "-- no transaction\ninsert into halfway values (1); commit; select pg_terminate_backend(pg_backend_pid())")
    write(folder, "m/3_more.sql", "insert into halfway values (2)")
    val body = s"""vl one = Postgres.open(address, connections = 1)?
                  |fn told[T](r: Result[T, Error]): String = r match { case Ok(x) => "$$x"; case Err(e) => e.message.split("/m/").last }
                  |print(one.migrate("$folder/m").isErr)
                  |// The pool goes on with a new connection, and the lock is free.
                  |print(one.all[Int]("select id from halfway")?)
                  |print(one.one[Bool]("select pg_try_advisory_lock(7236837) and pg_advisory_unlock(7236837)")?)
                  |// Nobody runs it again, or what comes after it.
                  |print(told(one.migrate("$folder/m")))
                  |print(told(db.migrate("$folder/m")))
                  |print(one.one[Long]("select count(*) from halfway")?)
                  |// Someone has looked, and says that it is done.
                  |db.run("update jez_migrations set checksum = substr(checksum, 9) where checksum like 'pending:%'")?
                  |print(told(one.migrate("$folder/m")))
                  |print(told(one.migrate("$folder/m")))
                  |print(one.all[Int]("select id from halfway order by id")?)""".stripMargin
    val out = run(withDatabase(15, body), BuildMode.Development)
    val unfinished = "check the unfinished migration '2_once.sql' before continuing"
    assertEquals(out, Outcome(0, lines(List("true", "Vector(1)", "true", unfinished, unfinished, "1", "Vector(3_more.sql)", "Vector()", "Vector(1, 2)")), ""))
  }
