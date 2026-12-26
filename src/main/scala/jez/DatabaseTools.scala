package jez

import java.nio.file.{Files, Path}

import jez.lower.BuildMode
import jez.syntax.SourceError
import jez.typed.{DatabaseQuery, JsonCode}

/** The commands `jez sql`. A package has the driver, so they compile a small program that uses it. */
object DatabaseTools:
  private val program = "import driver.SqlTools\n\nfn main(): Result[Unit, Error] = SqlTools.run()\n"

  private def failure(message: String): Int =
    Console.err.println(message)
    1

  /** Runs the program, and returns its status and what it has printed. Its errors go to the terminal. */
  private def run(project: Project, modules: Modules, command: String, data: Path): Either[String, (Int, List[String])] =
    sys.env.get("DATABASE_URL").filter(_.nonEmpty).orElse(project.database) match
      case None => Left(s"'jez sql' needs the address of a database, in the variable DATABASE_URL or as 'sql.database = \"postgres://...\"' in ${Project.fileName}")
      case Some(address) => driverFor(address).flatMap { name =>
        modules.driver(name).toRight(s"'jez sql' needs the driver of the database. Add it to the project with 'jez add $name'")
      }.flatMap { driver =>
        val executable = Files.createTempFile("jez-sql", "")
        try
          Compiler().compile("sql.jez", program, BuildMode.Release, executable, driver).map { _ =>
            val builder = ProcessBuilder(executable.toString).directory(project.folder.toFile).redirectError(ProcessBuilder.Redirect.INHERIT)
            builder.environment.put("DATABASE_URL", address)
            builder.environment.put("JEZ_SQL_COMMAND", command)
            builder.environment.put("JEZ_SQL_DATA", data.toString)
            val process = builder.start()
            process.getOutputStream.close()
            val lines = String(process.getInputStream.readAllBytes(), "UTF-8").linesIterator.toList
            (process.waitFor(), lines)
          }
        finally Files.deleteIfExists(executable): Unit
      }

  /** The package for an address. An error doesn't show the address, because it can have a password. */
  private def driverFor(address: String): Either[String, String] = address.takeWhile(_ != ':') match
    case "postgres" | "postgresql" => Right("postgres")
    case "mysql" | "mariadb"       => Right("mysql")
    case "sqlite"                  => Right("sqlite")
    case _                         => Left("the address of the database has to start with 'postgres://', 'mysql://' or 'sqlite:'")

  def migrate(project: Project, modules: Modules): Int =
    val folder = project.migrations.getOrElse(project.folder.resolve("migrations"))
    run(project, modules, "migrate", project.folder.relativize(folder)).fold(failure, { (status, lines) =>
      lines.foreach(println)
      status
    })

  def check(project: Project, modules: Modules): Int =
    val loaded = Loader.loadAll(modules.files(withTests = true), project.files.map(_._2).distinct)
    Compiler().queriesIn(loaded) match
      case Left(errors) => failure(errors)
      case Right(all) =>
        val known = all.filter(_.text.isDefined)
        val open = all.length - known.length
        val note = if open == 0 then "" else s". ${counted(open)} put together while the program runs, so nobody can check ${if open == 1 then "it" else "them"} before"
        if known.isEmpty then
          println(s"no queries to check$note")
          0
        else
          val data = Files.createTempFile("jez-sql", ".json")
          try
            Files.writeString(data, known.map(json).mkString("[", ",\n", "]"))
            run(project, modules, "check", data).fold(failure, { (status, lines) =>
              val problems = lines.flatMap(line => line.split(" ", 2) match
                case Array(index, message) => index.toIntOption.flatMap(known.lift).map(query => SourceError(message, query.span))
                case _                     => None
              )
              if problems.nonEmpty then failure(problems.map(loaded.sources.render).mkString("\n\n"))
              else if status != 0 then status
              else
                println(s"${counted(known.length)} fine$note")
                0
            })
          finally Files.deleteIfExists(data): Unit

  private def counted(count: Int): String = if count == 1 then "1 query is" else s"$count queries are"

  private def json(query: DatabaseQuery): String = (query.text.get :: query.fields :: query.values).map(JsonCode.quoted).mkString("[", ", ", "]")
