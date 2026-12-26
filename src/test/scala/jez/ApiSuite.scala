package jez

import java.nio.file.{Files, Path}

import scala.jdk.CollectionConverters.*
import scala.util.Using

import jez.doc.{Api, Docs}

/** The pages about what programs can use: those of the library, and those that `jez doc` writes for a project. */
class ApiSuite extends munit.FunSuite:

  test("everything public in the library and the native packages has a comment") {
    val missing = for
      one <- ApiSite.packages
      (owner, member) <- one.types.flatMap(tpe => Api.Member("", tpe.signature, tpe.comment, tpe.place) :: tpe.members ++ tpe.statics map (tpe.name -> _))
        ++ one.functions.map(one.name -> _) ++ one.extensions.flatMap(extension => extension.members.map(extension.target -> _))
      if member.comment.isEmpty
    yield s"${member.place}: $owner ${member.name}"
    assertEquals(missing, Nil, "write a comment right above these")
    assertEquals(ApiSite.packages.filter(_.comment.isEmpty).map(_.name), Nil, "docs/api/compiler.jez needs a text for these packages")
  }

  test("no page shows a private name") {
    val found = for
      page <- ApiSite.pages
      line <- page.text.linesIterator.map(_.replaceAll("<[^>]*>", "").replaceAll("\\]\\([^)]*\\)", "]")) if "(^|[^\\w`(*])_[A-Za-z]\\w*".r.findFirstIn(line).isDefined
    yield s"${page.file}: $line"
    assertEquals(found, Nil)
  }

  test("what the compiler makes itself is on the pages") {
    val core = ApiSite.packages.find(_.path.isEmpty).get
    val sql = ApiSite.packages.find(_.name == "jez.sql").get
    def of(one: Api.Package, tpe: String) = one.types.find(_.name == tpe).get.members.map(_.name).toSet
    for (name, needed, shown) <- List(
        ("Dataset", typed.MadeByCompiler.dataset, of(core, "Dataset")),
        ("ChunkedDataset", typed.MadeByCompiler.chunkedDataset, of(core, "ChunkedDataset")),
        ("functions", typed.MadeByCompiler.functions, core.functions.map(_.name).toSet),
        ("numbers", typed.MadeByCompiler.conversions, core.extensions.flatMap(_.members).map(_.name).toSet),
        ("queries", typed.MadeByCompiler.queries, of(sql, "Runnable") ++ of(sql, "Table"))
      )
    do assertEquals(needed -- shown, Set.empty[String], s"$name: add this to docs/api/compiler.jez")
  }

  private val project = FunFixture[Path](_ => Files.createTempDirectory("jez-doc"), folder => Using.resource(Files.walk(folder))(_.iterator.asScala.toList).reverse.foreach(Files.delete))

  private def write(folder: Path, files: (String, String)*): Unit =
    for (name, text) <- files do
      Files.createDirectories(folder.resolve(name).getParent)
      Files.writeString(folder.resolve(name), text)

  private def pagesOf(folder: Path): Either[String, Map[String, String]] =
    Docs.write(Project.read(folder).toOption.get, folder.resolve("out")).map { _ =>
      val out = folder.resolve("out")
      Using.resource(Files.walk(out))(_.iterator.asScala.filter(Files.isRegularFile(_)).map(file => out.relativize(file).toString -> Files.readString(file)).toMap)
    }

  project.test("jez doc writes the pages of a project") { folder =>
    write(
      folder,
      "project.jp" -> "name = shop\nversion = 1.0.0\n",
      "src/orders/orders.jez" ->
        """// What people buy.
          |
          |// This is about the code.
          |
          |import people.Person
          |
          |// How far an 'Order' is.
          |enum Step {
          |  case Open
          |  case Sent // It is on its way.
          |}
          |
          |trait Priced {
          |  // What it costs.
          |  fn price: Int
          |}
          |
          |// One order.
          |class Order(vl buyer: Person, count: Int = 1) extends Priced {
          |  fn price: Int = count * 2
          |  // Sends it.
          |  fn send(step: Step = Step.Sent): Result[Unit, Error] = Ok(())
          |  private fn hidden(): Int = 1
          |}
          |""".stripMargin,
      "src/people/people.jez" -> "record Person(name: String)\n\n// Greets.\nfn greet(person: Person): String = \"hi\"\n"
    )
    val pages = pagesOf(folder).fold(fail(_), identity)
    val order = pages.find(_._1.endsWith("Order.md")).get._2
    assert(order.contains("What it costs."), order)
    assert(order.contains("Sends it."), order)
    assert(order.contains("Step.Sent"), order)
    assert(order.contains("people/index.md#person"), order)
    assert(!order.contains("hidden"), order)
    val orders = pages.find(_._1.endsWith("orders/index.md")).get._2
    assert(orders.contains("What people buy.") && !orders.contains("about the code"), orders)
    assert(orders.contains("- `Sent`: It is on its way."), orders)
    assert(pages.values.exists(_.contains("Greets.")))
    assert(pages("index.md").contains("What people buy."), pages("index.md"))
  }

  project.test("jez doc shows the errors of files that it can't read") { folder =>
    write(folder, "project.jp" -> "name = shop\nversion = 1.0.0\n", "src/shop.jez" -> "fn broken(: Int = 1\n")
    assert(pagesOf(folder).left.exists(_.contains("shop.jez:1:")))
  }
