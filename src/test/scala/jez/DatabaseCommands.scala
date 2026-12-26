package jez

import java.io.ByteArrayOutputStream
import java.nio.file.{Files, Path}

/** Runs the commands `jez sql` in a project of a test. */
trait DatabaseCommands extends munit.FunSuite:

  protected val project = FunFixture[Path](setup = _ => Files.createTempDirectory("jez-sql"), teardown = folder => delete(folder.toFile))
  private def delete(file: java.io.File): Unit =
    Option(file.listFiles).foreach(_.foreach(delete))
    file.delete(): Unit

  protected def write(folder: Path, name: String, text: String): Unit =
    Files.createDirectories(folder.resolve(name).getParent)
    Files.writeString(folder.resolve(name), text): Unit

  /** What a command prints. */
  protected def shown(folder: Path)(command: (Project, Modules) => Int): (Int, String) =
    val out = ByteArrayOutputStream()
    val project = Project.read(folder).fold(fail(_), identity)
    val modules = Dependencies(project, GitCache(folder.resolve("cache"), true), "", false).modules().fold(fail(_), identity)
    val status = Console.withOut(out)(Console.withErr(out)(command(project, modules)))
    (status, out.toString("UTF-8").trim.replace(folder.toString + "/", "").replace(folder.toRealPath().toString + "/", ""))

  /** Migrations and checks with a database that isn't PostgreSQL. */
  protected def checkCommands(folder: Path, address: String, key: String, mistakes: List[String])(using munit.Location): Unit =
    assume(sys.env.get("DATABASE_URL").isEmpty, "DATABASE_URL would win over the project")
    // With several drivers in a project, the address says which one it is.
    val dependencies = NativePackages.names.map(name => s"$name { folder = \"${NativePackages.folder(name).getParent.toAbsolutePath}\" }").mkString("\n")
    write(folder, "project.jp", s"name = shop\nsql { database = \"$address\" }\ndependencies { $dependencies }\n")
    val source =
      """import jez.sql.*
        |
        |@table("shop_users")
        |record User(id: Int, name: String, age: Int+)
        |fn right(db: Database, name: String, ids: List[Int]): Result[Unit, Error] = {
        |  db.all[User]("select * from shop_users where name = $name and id in ($ids) and name <> $name")?
        |  db.from[User].where(age.isEmpty).count()?
        |  Ok(())
        |}
        |""".stripMargin
    write(folder, "src/main.jez", source)
    write(folder, "migrations/001_users.sql", s"create table shop_users (id $key, name varchar(50) not null, age int);\ninsert into shop_users (name) values ('Ann');\n")
    write(folder, "migrations/2_more.sql", "alter table shop_users add column city varchar(50);\n")
    assertEquals(shown(folder)(DatabaseTools.migrate), (0, "applied 001_users.sql\napplied 2_more.sql"))
    assertEquals(shown(folder)(DatabaseTools.migrate), (0, "nothing to do"))
    assertEquals(shown(folder)(DatabaseTools.check), (0, "2 queries are fine"))
    write(folder, "src/main.jez", source + "fn wrong(db: Database): Unit = {\n  db.first[(Int, Int, Int)](\"select id, name from shop_users\")\n  db.run(\"update shop_users set nam = 1\")\n}\n")
    val (status, problems) = shown(folder)(DatabaseTools.check)
    assertEquals(status, 1)
    assertEquals(problems.linesIterator.filter(_.startsWith("src/")).toList, mistakes)
    // A file with a mistake
    write(folder, "migrations/3_wrong.sql", "create table shop_other (id int); create tabel x;")
    assert(shown(folder)(DatabaseTools.migrate)._1 != 0)
