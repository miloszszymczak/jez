package jez.syntax

import java.nio.file.{Files, Path}

import scala.jdk.CollectionConverters.*

/** The style of `jez format`. */
class FormatterSuite extends munit.FunSuite:

  private def filesIn(folder: String, ending: String): List[Path] =
    val files = Files.walk(Path.of(folder))
    try files.iterator.asScala.filter(_.toString.endsWith(ending)).toList.sorted
    finally files.close()

  /** All jez code of the repository that can be parsed. */
  private lazy val programs: List[(String, String)] =
    val files = (filesIn("src/main/resources/jez", ".jez") ++ filesIn("benchmarks", ".jez")).map(file => file.toString -> Files.readString(file))
    val samples = filesIn("docs/src/content/docs", ".md").flatMap { page =>
      Files.readString(page).split("(?m)^```").toList.zipWithIndex
        .collect { case (code, index) if index % 2 == 1 && code.startsWith("jez") => s"$page#$index" -> code.drop(code.indexOf('\n') + 1) }
    }
    val inTests = filesIn("src/test/scala", ".scala").flatMap { file =>
      Files.readString(file).split("\"\"\"").toList.zipWithIndex
        .collect { case (code, index) if index % 2 == 1 && code.contains("fn ") => s"$file#$index" -> code.stripMargin }
    }
    (files ++ samples ++ inTests).filter((_, text) => Parser.parse(text).isRight)

  test("all code of the repository keeps its meaning, and formatting twice changes nothing") {
    assert(programs.length > 500, programs.length)
    val folder = sys.env.get("JEZ_FORMATTED").map(Path.of(_))
    val wrong = programs.flatMap { (name, text) =>
      val once = Formatter.write(text, Parser.parse(text).toOption.get)
      for folder <- folder do
        val file = folder.resolve(name.replaceAll("[/#]", "_"))
        Files.writeString(folder.resolve(file.toString + ".old"), text)
        Files.writeString(folder.resolve(file.toString + ".new"), once)
      Option.when(Parser.parse(once) != Parser.parse(text) || Formatter.format(once) != Right(once))(name)
    }
    assertEquals(wrong, Nil)
  }

  test("the old indentation doesn't matter") {
    // Lines of texts and comments that belong to a case keep something of it.
    val plain = programs.filter((_, text) => !text.contains("\"\"\"") && !text.contains("/*") && !text.linesIterator.exists(_.trim.startsWith("//")))
    assert(plain.length > 200, plain.length)
    val wrong = plain.filter((_, text) => Formatter.format(text.linesIterator.map(_.trim).mkString("\n")) != Formatter.format(text))
    assertEquals(wrong.map(_._1), Nil)
  }

  private def check(before: String, after: String)(using munit.Location): Unit =
    assertNoDiff(Formatter.format(before.stripMargin).fold(error => fail(s"$error"), identity), after.stripMargin)

  test("spaces") {
    check(
      """import   a.b.{ C,D }
        |vl x:Int=1+2 *-3
        |vl y = - x - -1
        |fn  f [T:Ordered] ( a:T,b : => Int,c:Int * ):T + =if(a<a)(None)else Some( a )
        |fn g(xs:List[Int]):Int=xs[1 : 3].map{x=>x+1}.map( _*2 )(0) ?
        |fn h(o:Int+):Int=o match{case Some(n)=>n;case None=>0}
        |fn i():R = for(x:List(1)if x>0,y : List(2))yield (x,y)
        |record P(id:Int){fn -():P=P(-id);fn +(o:P):P=P(id+o.id);fn [] (i:Int):Int=id}
        |vl e = {}
        |vl b = ! (1 between 0- and 3) &&true
        |""",
      """import a.b.{C, D}
        |vl x: Int = 1 + 2 * -3
        |vl y = -x - -1
        |fn f[T: Ordered](a: T, b: => Int, c: Int*): T+ = if (a < a) (None) else Some(a)
        |fn g(xs: List[Int]): Int = xs[1:3].map { x => x + 1 }.map(_ * 2)(0)?
        |fn h(o: Int+): Int = o match { case Some(n) => n; case None => 0 }
        |fn i(): R = for (x : List(1) if x > 0, y : List(2)) yield (x, y)
        |record P(id: Int) { fn -(): P = P(-id); fn +(o: P): P = P(id + o.id); fn [](i: Int): Int = id }
        |vl e = {}
        |vl b = !(1 between 0- and 3) && true
        |"""
    )
  }

  test("lines, comments and indentation") {
    check(
      """
        |
        |// top
        |fn f(
        |a: Int,
        |     b: Int // second
        | ): Int =
        |   a +
        |      b
        |
        |
        |
        |fn main(): Unit = {
        |
        |      vl text = \"\"\"
        |        one
        |          two
        |        \"\"\"
        |  // before if
        |    if (text.isEmpty)
        |    print(1)
        |    else if (text.size > 1 &&
        |    text.size < 9) {
        |       print(2)
        |    }
        |      else print(3)
        |  vl all = List(1, 2)
        |  .map(_ + 1)
        |     .filter(_ > 1) /* here */
        |  f(1, 2) match {
        |    case 1 => print(1) // one
        |       case 100 | 200 => () // many
        |      // more
        |    // others
        |    case _ if true =>
        |    vl x = 1
        |    print(x)
        |  // last
        |  }
        |
        |}
        |// end""".replace("\\", ""),
      """// top
        |fn f(
        |  a: Int,
        |  b: Int  // second
        |): Int =
        |  a +
        |    b
        |
        |fn main(): Unit = {
        |  vl text = \"\"\"
        |    one
        |      two
        |    \"\"\"
        |  // before if
        |  if (text.isEmpty)
        |    print(1)
        |  else if (text.size > 1 &&
        |    text.size < 9) {
        |    print(2)
        |  }
        |  else print(3)
        |  vl all = List(1, 2)
        |    .map(_ + 1)
        |    .filter(_ > 1) /* here */
        |  f(1, 2) match {
        |    case 1         => print(1)  // one
        |    case 100 | 200 => ()        // many
        |      // more
        |    // others
        |    case _ if true =>
        |      vl x = 1
        |      print(x)
        |    // last
        |  }
        |}
        |// end
        |""".replace("\\", "")
    )
  }

  test("mistakes in the syntax are reported") {
    assertEquals(Formatter.format("fn main( = 1").left.map(_.message).isLeft, true)
  }

  test("the library is formatted") {
    val wrong = (filesIn("src/main/resources/jez", ".jez") ++ filesIn("benchmarks", ".jez")).filter(file => !Formatter.format(Files.readString(file)).contains(Files.readString(file)))
    assertEquals(wrong, Nil)
  }

  test("numbers and names stay as they are") {
    val source = "fn main(): Unit = {\n  vl zażółć = 1_000 + 0xFF_ff + 1_0.5e1_0\n  vl `x-ł` = \"cafe\u0301 ٣\"\n  print(zażółć)\n}\n"
    assertEquals(Formatter.format(source), Right(source))
  }
