package jez

import java.net.{InetAddress, ServerSocket}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Files
import java.util.Base64
import java.util.concurrent.TimeUnit

import scala.util.{Try, Using}

import jez.lower.BuildMode

/** Servers of PostgreSQL in Docker. Without Docker, the tests that need one are skipped. */
trait Databases extends Certificates:

  private val running = java.util.concurrent.ConcurrentHashMap[Int, (String, Int)]()

  private def docker(arguments: String*): (Int, String) =
    val process = ProcessBuilder(("docker" +: arguments)*).redirectErrorStream(true).start()
    val output = String(process.getInputStream.readAllBytes(), UTF_8).trim
    (process.waitFor(), output)

  private lazy val hasDocker: Boolean = Try(docker("info", "--format", "{{.OSType}}")).toOption.contains((0, "linux"))

  /** The port of a server with this version. It has TLS, the user 'jez', and others with older kinds of passwords. */
  protected def database(version: Int): Int =
    assume(hasDocker, "this test needs Docker")
    running.computeIfAbsent(version, _ => start(version))._2

  private def start(version: Int): (String, Int) =
    val port = Using.resource(ServerSocket(0, 1, InetAddress.getLoopbackAddress))(_.getLocalPort)
    def encoded(name: String) = Base64.getEncoder.encodeToString(Files.readAllBytes(folder.resolve(name)))
    val prepare =
      """|echo "$CERTIFICATE" | base64 -d > /tmp/server.pem
         |echo "$KEY" | base64 -d > /tmp/server.key
         |chown postgres /tmp/server.*; chmod 600 /tmp/server.key
         |cat > /docker-entrypoint-initdb.d/users.sh <<'EOF'
         |psql -U jez -d jez -c "create user secret password 'p@ss:/w%rd'" -c "set password_encryption = 'md5'" -c "create user old password 'old'" -c "create user plain password 'plain'"
         |sed -i '1i host all old all md5\nhost all plain all password\nhostssl all secret all scram-sha-256\nhost all secret all reject' "$PGDATA/pg_hba.conf"
         |EOF
         |exec timeout 1200 docker-entrypoint.sh postgres -c ssl=on -c ssl_cert_file=/tmp/server.pem -c ssl_key_file=/tmp/server.key -c fsync=off -c max_connections=200
         |""".stripMargin
    val (status, id) = docker("run", "-d", "--rm", "--label", "jez-test", "-p", s"127.0.0.1:$port:5432", "-e", "POSTGRES_USER=jez", "-e", "POSTGRES_PASSWORD=jez-test", "-e", s"CERTIFICATE=${encoded("good.pem")}", "-e", s"KEY=${encoded("good.key")}", s"postgres:$version-alpine", "sh", "-c", prepare)
    assertEquals(status, 0, id)
    val container = id.linesIterator.toList.last
    // It starts once without the network to prepare everything.
    val isReady = (1 to 300).exists { _ =>
      val answers = docker("exec", container, "pg_isready", "-h", "127.0.0.1", "-U", "jez")._1 == 0
      if !answers then TimeUnit.MILLISECONDS.sleep(100)
      answers
    }
    assert(isReady, docker("logs", container)._2)
    (container, port)

  override def afterAll(): Unit =
    running.values.forEach((container, _) => docker("kill", container): Unit)
    super.afterAll()

  protected def address(version: Int): String = s"postgres://jez:jez-test@localhost:${database(version)}/jez"

  /** A program with a database `db`, whose tables are its own. */
  protected def withDatabase(version: Int, body: String, more: String = ""): String =
    s"""|import jez.json.*
        |import jez.net.*
        |import jez.sql.*
        |import postgres.Postgres
        |import jez.time.*
        |
        |$more
        |fn shown[T](r: Result[T, SqlError]): String = r match {
        |  case Ok(x)  => "$$x"
        |  case Err(e) => "$${e.problem}: $${e.message}"
        |}
        |fn main(): Result[Unit, Error] = {
        |  vl address = "${address(version)}"
        |  vl db = Postgres.open(address)?
        |${body.linesIterator.map("  " + _).mkString("\n")}
        |  Ok(())
        |}
        |""".stripMargin

  protected def checkQueries(version: Int, body: String, more: String = "", workers: List[Int] = List(1, 4))(output: String*)(using munit.Location): Unit =
    val source = withDatabase(version, body, more)
    for mode <- BuildMode.values; outcome <- runWith(source, mode, workers) do
      assertEquals(outcome, Outcome(0, output.map(_ + "\n").mkString, ""), s"$mode, PostgreSQL $version")
