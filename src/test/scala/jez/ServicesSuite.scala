package jez

import java.nio.file.{Files, Path}

import jez.lower.{BuildMode, Lowering}
import jez.typed.Typer

/** `@service` and `inject`. */
class ServicesSuite extends WorkerChecks:

  /** The packages that these files make, whose names have their folders in them. */
  private def folders(all: Seq[(String, String)]): Packages = new Packages:
    private def folderOf(name: String) = name.split('/').init.toList
    def files(path: List[String]): List[(String, String)] = all.toList.filter((name, _) => folderOf(name) == path)
    override def folders: List[List[String]] = Nil :: all.toList.map((name, _) => folderOf(name)).filter(_.nonEmpty).distinct
    override def isTest(name: String): Boolean = name.startsWith("tests/")

  private def inFolders[T](use: Path => T): T =
    val folder = Files.createTempDirectory("jez-services")
    try use(folder)
    finally Files.walk(folder).sorted(java.util.Comparator.reverseOrder()).forEach(Files.delete(_))

  private def testFiles(name: String, main: String)(files: (String, String)*)(expected: String*)(using munit.Location): Unit =
    test(name) {
      for mode <- BuildMode.values do assertEquals(run(main, mode, folders(files)), Outcome(0, lines(expected), ""), mode)
    }

  private val mail =
    """|record Settings(name: String)
       |trait Mailer { fn send(to: String): String }
       |@service
       |class SmtpMailer(settings: Settings) extends Mailer { fn send(to: String): String = "${settings.name} to $to" }
       |class FakeMailer extends Mailer { fn send(to: String): String = "fake to $to" }
       |""".stripMargin

  testProgram(
    "what a parameter gets",
    mail +
      """|trait Repo[T] { fn first: T }
         |record User(name: String)
         |record Order(id: Int)
         |@service
         |class Users extends Repo[User] { fn first: User = User("Anna") }
         |@service
         |class Orders extends Repo[Order] { fn first: Order = Order(7) }
         |trait Clock { fn now: Int }
         |@service
         |object Fixed extends Clock { fn now: Int = 12 }
         |trait Log
         |trait Step { fn name: String }
         |@service
         |class First extends Step { fn name: String = "first" }
         |@service
         |class Second(mailer: Mailer) extends Step { fn name: String = mailer.send("second") }
         |@service
         |class App(
         |  mailer: Mailer, same: SmtpMailer, users: Repo[User], orders: Repo[Order], clock: Clock,
         |  log: Log+, maybe: Clock+, name: String+, given_: Int+ = Some(4),
         |  steps: List[Step], again: Vector[Step], logs: List[Log], names: Vector[String] = Vector("x"),
         |  retries: Int = 3, other: Mailer = FakeMailer()
         |) {
         |  fn show(): Unit = {
         |    print("${mailer.send("a")}, ${same.send("b")}, ${users.first}, ${orders.first}, ${clock.now}")
         |    print("${log.isEmpty} ${maybe.map(c => c.now)} $name $given_")
         |    print("${steps.map(s => s.name)} ${again.map(s => s.name)} ${logs.size} $names")
         |    print("$retries ${other.send("c")}")
         |  }
         |}
         |fn main(): Unit = {
         |  inject[App](Settings("shop")).show()
         |  inject[App](Settings("shop"), 5, "name").show()
         |}
         |""".stripMargin
  )(
    "shop to a, shop to b, User(Anna), Order(7), 12",
    "true Some(12) None Some(4)",
    "List(first, shop to second) Vector(first, shop to second) 0 Vector(x)",
    "3 shop to c",
    "shop to a, shop to b, User(Anna), Order(7), 12",
    "true Some(12) Some(name) Some(5)",
    "List(first, shop to second) Vector(first, shop to second) 0 Vector(x)",
    "5 shop to c"
  )

  testProgram(
    "passed values come before services",
    mail +
      """|class LoudMailer extends Mailer { fn send(to: String): String = "LOUD to $to" }
         |@service
         |class All(mailers: List[Mailer]) { fn show: String = mailers.map(m => m.send("all")).toString }
         |@service
         |class One(mailer: Mailer, maybe: Mailer+) { fn show: String = "${mailer.send("one")}, ${maybe.map(m => m.send("maybe"))}" }
         |fn main(): Unit = {
         |  print(inject[One](FakeMailer()).show)
         |  print(inject[All](FakeMailer(), LoudMailer()).show)
         |  vl some: List[Mailer] = List(LoudMailer())
         |  print(inject[All](some).show)
         |  print(inject[All](List[Mailer]()).show)
         |  vl mailer: Mailer = LoudMailer()
         |  print(inject[Mailer](mailer).send("itself"))
         |  print(inject[Mailer](Settings("trait")).send("itself"))
         |  print(inject[List[Mailer]](Settings("list")).size)
         |  print(inject[Mailer+](Settings("some")).isEmpty)
         |}
         |""".stripMargin
  )(
    "fake to one, Some(fake to maybe)",
    "List(fake to all, LOUD to all)",
    "List(LOUD to all)",
    "List()",
    "LOUD to itself",
    "trait to itself",
    "1",
    "false"
  )

  testProgram(
    "a service exists once for each call",
    """|record Settings(start: Int)
       |@service
       |class Counter(settings: Settings) { private mt n = settings.start; fn next(): Int = { n += 1; n } }
       |@service
       |class Left(counter: Counter) { fn next(): Int = counter.next() }
       |@service
       |class Right(counter: Counter) { fn next(): Int = counter.next() }
       |@service
       |class Unused { print("never") }
       |@service
       |class Pair(vl left: Left, vl right: Right) { print("created") }
       |fn main(): Unit = {
       |  vl one = inject[Pair](Settings(0))
       |  vl other = inject[Pair](Settings(100))
       |  print("${one.left.next()} ${one.right.next()} ${other.left.next()} ${other.right.next()} ${one.left.next()}")
       |}
       |""".stripMargin
  )("created", "created", "1 2 101 102 3")

  testProgram(
    "'inject' is a name like others if the program defines it",
    "fn inject[T](value: T): T = value\nfn main(): Unit = print(inject[Int](4) + inject(1))"
  )("5")

  testProgram(
    "what is passed is evaluated once, in its order",
    """|class A(vl n: Int)
       |class B(vl n: Int)
       |@service
       |class Sum(b: B, a: A, again: B) { fn show: String = "${a.n} ${b.n} ${again.n}" }
       |fn said(n: Int): Int = { print("$n"); n }
       |fn main(): Unit = print(inject[Sum](A(said(1)), B(said(2))).show)
       |""".stripMargin
  )("1", "2", "1 2 2")

  testFiles(
    "services of several files, in the order of their paths",
    """|import shop.{Step, Steps}
       |import shop.a.Early
       |import shop.b.Late
       |@service
       |class Mine extends Step { fn name: String = "mine" }
       |fn main(): Unit = {
       |  print(inject[Steps]().names)
       |  print(Early().name + Late().name)
       |}
       |""".stripMargin
  )(
    "shop/steps.jez" -> "trait Step { fn name: String }\n@service\nclass Steps(all: List[Step]) { fn names: String = all.map(s => s.name).toString }\n@service\nprivate class Hidden extends Step { fn name: String = \"hidden\" }",
    "shop/b/late.jez" -> "import shop.Step\n@service\nclass Late extends Step { fn name: String = \"late\" }",
    "shop/a/early.jez" -> "import shop.Step\n@service\nclass Early extends Step { fn name: String = \"early\" }"
  )("List(early, late, hidden, mine)", "earlylate")

  test("the code is that of somebody who writes it by hand") {
    val parts = mail +
      """|trait Log
         |@service
         |class Users(mailer: Mailer, retries: Int = 3) { fn all: String = mailer.send("$retries") }
         |@service
         |class Health(users: Users, mailers: List[Mailer], log: Log+) { fn show: String = "${users.all} ${mailers.size} ${log.isEmpty}" }
         |@service
         |class App(settings: Settings, users: Users, health: Health) { fn start(): Unit = print("${settings.name} ${users.all} ${health.show}") }
         |""".stripMargin
    def main(code: String) = parts + s"fn main(): Unit = {\n  vl settings = Settings(\"shop\")\n  $code\n}\n"
    val made = main("inject[App](settings).start()")
    val written = main("""{
      vl smtpMailer = SmtpMailer(settings)
      vl users = Users(smtpMailer)
      vl health = Health(users, List[Mailer](smtpMailer), None)
      App(settings, users, health)
    }.start()""")
    def lowered(source: String, mode: BuildMode) =
      val loaded = Loader.load("test.jez", source, Packages.none, Nil)
      loaded.files.flatMap(Typer.checkAll).flatMap(Lowering.lower(_, mode, loaded.sources)).fold(problem => fail(problem.toString), identity)
    for mode <- BuildMode.values do
      assertEquals(lowered(made, mode).functions.map(_.toString), lowered(written, mode).functions.map(_.toString), mode)
  }

  testMistakes(
    "what can't be a service",
    """|@service
       |class Box[T](value: T)
       |@service
       |record R(a: Int)
       |@service("x")
       |class Named
       |@service
       |enum E { case A }
       |fn main(): Unit = {
       |  @service class Inner
       |}""".stripMargin
  )(
    "test.jez:1:1: 'Box' has type parameters, so it can't be a service. Nothing says what they stand for",
    "test.jez:3:1: '@service' can't stand before a record, only before a class, an object or a function",
    "test.jez:5:1: '@service' takes no arguments",
    "test.jez:7:1: '@service' can't stand before an enum, only before a class, an object or a function",
    "test.jez:10:3: a service has to stand outside of functions"
  )

  testMistakes("'@service' before a trait", "@service\ntrait T\nfn main(): Unit = ()")(
    "test.jez:1:1: an annotation can't stand before 'trait', only before a record, an enum, a class, an object, a function, a parameter, a field or a case"
  )

  testMistakes(
    "nothing or too much fits",
    """|trait Step
       |class Plain
       |@service
       |class One extends Step
       |@service
       |class Two extends Step
       |trait Log
       |record Data(n: Int)
       |@service
       |class App(name: String, plain: Plain, step: Step, maybe: Step+, log: Log, data: Data, both: One)
       |@service
       |class Small(data: Data)
       |fn main(): Unit = {
       |  inject[App]()
       |  inject[Small](Data(1), Data(2))
       |  inject[Small](Data(1), One())
       |  inject[Log]()
       |}""".stripMargin
  )(
    "test.jez:14:3: 'name' of App (test.jez:9:1) needs a String, but nothing fits. Put the value into a record of settings, and pass that to 'inject'",
    "test.jez:14:3: 'plain' of App (test.jez:9:1) needs a Plain, but nothing fits. Put '@service' before 'Plain', or pass one to 'inject'",
    "test.jez:14:3: 'step' of App (test.jez:9:1) needs one Step, but 2 services fit: One (test.jez:3:1) and Two (test.jez:5:1). Ask for one of these types, or pass one to 'inject'",
    "test.jez:14:3: 'maybe' of App (test.jez:9:1) needs one Step, but 2 services fit: One (test.jez:3:1) and Two (test.jez:5:1). Ask for one of these types, or pass one to 'inject'",
    "test.jez:14:3: 'log' of App (test.jez:9:1) needs a Log, but nothing fits. Put '@service' before a class that extends it, or pass one to 'inject'",
    "test.jez:14:3: 'data' of App (test.jez:9:1) needs a Data, but nothing fits. Pass one to 'inject'",
    "test.jez:15:3: 'data' of Small (test.jez:11:1) needs one Data, but 2 passed values fit: Data and Data. Pass only one of them",
    "test.jez:16:26: nothing needs the passed One",
    "test.jez:17:3: 'inject[Log]' needs a Log, but nothing fits. Put '@service' before a class that extends it, or pass one to 'inject'"
  )

  testMistakes(
    "two fit, because a type parameter is 'out'",
    """|trait Animal
       |class Cat extends Animal
       |trait Source[out T] { fn get: T }
       |@service
       |class Cats extends Source[Cat] { fn get: Cat = Cat() }
       |@service
       |class Animals extends Source[Animal] { fn get: Animal = Cat() }
       |fn main(): Unit = {
       |  inject[Source[Cat]]().get
       |  inject[Source[Animal]]().get
       |}""".stripMargin
  )("test.jez:10:3: 'inject[Source[Animal]]' needs one Source[Animal], but 2 services fit: Cats (test.jez:4:1) and Animals (test.jez:6:1). Ask for one of these types, or pass one to 'inject'")

  testMistakes(
    "circles",
    """|trait Mailer
       |@service
       |class SmtpMailer(users: Users) extends Mailer
       |@service
       |class Users(mailer: Mailer)
       |@service
       |class Itself(all: List[Itself])
       |fn main(): Unit = {
       |  inject[Users]()
       |  inject[Itself]()
       |}""".stripMargin
  )(
    "test.jez:9:3: services can't need each other in a circle: Users needs Mailer (SmtpMailer), which needs Users",
    "test.jez:10:3: services can't need each other in a circle: Itself needs Itself"
  )

  private val form = "'inject' needs the type to create, and in parentheses what the program itself creates, as in 'inject[App](settings)'"
  testMistakes(
    "wrong calls",
    """|@service
       |class A
       |fn main(): Unit = {
       |  inject()
       |  inject[A, A]()
       |  vl a = inject[A]
       |  inject[A](x = 3)
       |}""".stripMargin
  )(
    s"test.jez:4:3: $form",
    s"test.jez:5:3: $form",
    s"test.jez:6:10: $form",
    "test.jez:7:13: the values for 'inject' have no names. Their types say where they go"
  )

  private val store =
    """|record Settings(name: String)
       |@service
       |class Cache { mt hits = 0 }
       |trait Counts { fn add(name: String): Int }
       |@service
       |class Store(settings: Settings, cache: Cache) extends Counts {
       |  mt counts = Map[String, Int]()
       |  fn add(name: String): Int = {
       |    cache.hits += 1
       |    counts = counts.updated(name, counts.get(name).getOrElse(0) + 1)
       |    counts[name] * 100 + cache.hits
       |  }
       |}
       |""".stripMargin

  test("a service with changing data in two controllers, also without races") {
    val source = "import jez.http.*\n" + store +
      """|@service
         |class Users(store: Shared[Store]) extends Controller {
         |  @post("/users/{name}")
         |  fn add(name: String): Int = store.use(s => s.add(name))
         |}
         |@service
         |class Orders(store: Shared[Store], maybe: Shared[Store]+) extends Controller {
         |  @post("/orders/{name}")
         |  fn add(name: String): Int = store.use(s => s.add(name)) + maybe.map(m => m.use(s => s.add(name))).getOrElse(0)
         |}
         |fn main(): Unit = {
         |  for (_ : 1 to 2) {
         |    vl server = Server(port = 0)
         |    server.add(inject[List[Controller]](Settings("shop")))
         |    vl all = (1 to 50).map(n => Future { server.answer(Request("POST", if (n % 2 == 0) "/users/a" else "/users/b")).status })
         |    print(all.map(f => f.await()).distinct)
         |    for (p : Vector("/users/a", "/orders/a", "/users/b")) print(server.answer(Request("POST", p)).text)
         |  }
         |}
         |""".stripMargin
    val expected = Outcome(0, lines(List.fill(2)(List("Vector(200)", "Ok(2651)", "Ok(5605)", "Ok(2654)")).flatten), "")
    for mode <- BuildMode.values; outcome <- runWith(source, mode, List(1, 4)) do assertEquals(outcome, expected)
    for outcome <- runWith(source, BuildMode.Release, List(4), List("-fsanitize=thread")) do assertEquals(outcome, expected)
  }

  testProgram(
    "a Shared of a trait, a passed one, and one that a function gives",
    store +
      """|@service
         |class A(counts: Shared[Counts]) { fn add(): Int = counts.use(c => c.add("x")) }
         |@service
         |class B(counts: Shared[Counts], a: A) { fn add(): Int = a.add() + counts.use(c => c.add("x")) }
         |class Tally { mt n = 0 }
         |@service
         |fn tally(): Shared[Tally] = Shared(Tally())
         |@service
         |class C(one: Shared[Tally], other: Shared[Tally]) { fn next(): Int = { one.use { t => t.n += 1 }; other.use { t => t.n += 1; t.n } } }
         |class Fake extends Counts { fn add(name: String): Int = 7 }
         |fn main(): Unit = {
         |  print(inject[B](Settings("s")).add())
         |  vl fake: Shared[Counts] = Shared { vl made: Counts = Fake(); made }
         |  print(inject[B](fake).add())
         |  print(inject[C]().next())
         |  print(inject[Shared[Store]](Settings("s")).use(s => s.add("y")))
         |}
         |""".stripMargin
  )("303", "14", "2", "101")

  testProgram(
    "functions for services",
    """|record Settings(name: String)
       |trait Mailer { fn send(to: String): String }
       |class Smtp(url: String, retries: Int) extends Mailer { fn send(to: String): String = "$url $retries $to" }
       |@service
       |private fn mailer(settings: Settings, retries: Int = 3): Mailer = { print("made"); Smtp("smtp://${settings.name}", retries) }
       |@service
       |fn names(mailer: Mailer): Vector[String] = Vector(mailer.send("a"), "b")
       |@service
       |class App(mailer: Mailer, all: List[Mailer], names: Vector[String]) { fn show: String = "${mailer.send("x")} ${all.size} $names" }
       |fn main(): Unit = {
       |  print(inject[App](Settings("shop")).show)
       |  print(inject[Mailer](Settings("other"), 5).send("y"))
       |}
       |""".stripMargin
  )("made", "smtp://shop 3 x 1 Vector(smtp://shop 3 a, b)", "made", "smtp://other 5 y")

  testMistakes(
    "a service that would change without its lock",
    store +
      """|@service
         |class Safe(store: Shared[Store])
         |@service
         |class Alone(store: Store)
         |@service
         |class First(safe: Safe, alone: Alone)
         |@service
         |class Second(alone: Alone, safe: Safe)
         |@service
         |class Other(counts: Shared[Counts], safe: Safe)
         |@service
         |class Third(cache: Cache, safe: Safe)
         |fn main(): Unit = {
         |  vl settings = Settings("s")
         |  inject[First](settings)
         |  inject[Second](settings)
         |  inject[Other](settings)
         |  inject[Safe](settings, Store(settings, Cache()))
         |}""".stripMargin
  )(
    "test.jez:28:3: 'store' of Alone (test.jez:16:1) needs Store alone, but 'store' of Safe (test.jez:14:1) needs it in a Shared[Store]. Something could change it without the lock, so both have to ask for the Shared",
    "test.jez:29:3: 'store' of Alone (test.jez:16:1) needs Store alone, but 'store' of Safe (test.jez:14:1) needs it in a Shared[Store]. Something could change it without the lock, so both have to ask for the Shared",
    "test.jez:30:3: 'store' of Safe (test.jez:14:1) needs a Shared[Store], but 'counts' of Other (test.jez:22:1) needs a Shared[Counts]. Store can have only one lock, so both have to ask for the same type",
    "test.jez:31:3: 'store' of Safe (test.jez:14:1) needs a Shared[Store], but a Store was passed without a Shared. Something could change it without the lock, so pass a Shared[Store]"
  )

  testMistakes(
    "changing data that a service in a Shared has in common with others",
    store + "@service\nclass App(cache: Cache, store: Shared[Store])\nfn main(): Unit = { inject[App](Settings(\"s\")); () }"
  )("test.jez:16:21: the start of a Shared can't use 'cache', because 'hits' of Cache can change")

  testMistakes(
    "a controller with a service that can change",
    "import jez.http.*\n" + store +
      """|@service
         |class Users(counts: Counts) extends Controller {
         |  @post
         |  fn add(): Int = counts.add("x")
         |}
         |fn main(): Unit = Server().add(inject[Users](Settings("s")))""".stripMargin
  )("test.jez:17:3: a route of a Server can't use 'Users', because 'counts' of Store can change")

  testMistakes(
    "functions that can't be services",
    """|@service
       |fn a[T](x: T): T = x
       |@service
       |fn b(): Result[Int, String] = Ok(1)
       |@service
       |fn c(): Int+ = Some(1)
       |@service
       |fn d(): Unit = ()
       |@service
       |fn e(x: => Int): Int = x
       |@service @test
       |fn f(): Unit = ()
       |class G {
       |  @service
       |  fn g(): Int = 1
       |}
       |@service
       |fn h(i: String): Int = 1
       |@service
       |fn i(h: Int): String = "a"
       |class Thing
       |@service
       |fn one(): Thing = Thing()
       |@service
       |fn two(): Thing = Thing()
       |fn main(): Unit = {
       |  @service
       |  fn j(): Int = 1
       |  print(inject[Int]() + j())
       |  inject[Thing]()
       |  inject[Shared[G]]()
       |}""".stripMargin
  )(
    "test.jez:1:1: 'a' has type parameters, so it can't be a service. Nothing says what they stand for",
    "test.jez:3:1: 'b' gives a Result, but creating a service can't fail. Call it in 'main', and pass what it gives to 'inject'",
    "test.jez:5:1: 'c' gives an optional, but a service is always there. Call it in 'main', and pass what it gives to 'inject'",
    "test.jez:7:1: 'd' gives nothing back, so it can't be a service",
    "test.jez:9:1: 'e' has a parameter with '=>', so it can't be a service",
    "test.jez:11:1: a function can't have both '@test' and '@service'",
    "test.jez:14:3: only a function outside of types can be a service",
    "test.jez:27:3: a service has to stand outside of functions",
    "test.jez:29:9: services can't need each other in a circle: h needs String (i), which needs Int (h)",
    "test.jez:30:3: 'inject[Thing]' needs one Thing, but 2 services fit: one (test.jez:22:1) and two (test.jez:24:1). Ask for one of these types, or pass one to 'inject'",
    "test.jez:31:3: 'inject[Shared[G]]' needs a Shared[G], but nothing fits. Put '@service' before 'G', or pass one to 'inject'"
  )

  private def errorsOf(main: String, files: Seq[(String, String)]): List[String] =
    Compiler().check("test.jez", main, folders(files), Nil).left.getOrElse("").split("\n\n").toList.map(_.linesIterator.nextOption().getOrElse(""))

  private val steps =
    """|trait Step { fn name: String }
       |@service
       |class Steps(all: List[Step], fast: Fast+) { fn names: String = "${all.map(s => s.name)} ${fast.isEmpty}" }
       |trait Fast
       |""".stripMargin
  private val start = "import app.Steps\nfn main(): Unit = print(inject[Steps]().names)"

  testFiles("services that nothing mentions", start)(
    "app/steps.jez" -> steps,
    "one/deep/first.jez" -> "import app.Step\nimport one.helper\n@service\nclass First extends Step { fn name: String = helper() }",
    "one/helper.jez" -> "fn helper(): String = \"first\"",
    "two/second.jez" -> "import app.Step\n@service\nobject Second extends Step { fn name: String = \"second\" }",
    "two/broken.jez" -> "fn broken( = 1"
  )("List(first, second) true")

  testFiles("mistakes in services that nothing needs don't matter", start)(
    "app/steps.jez" -> steps,
    "one/a.jez" -> "import app.Step\n@service\nclass First extends Step { fn name: String = \"first\" }",
    "one/type.jez" -> "import gone.Thing\nimport other.f\n@service\nclass Wrong(a: Missing) { fn x: Int = \"text\" + f() }",
    "one/syntax.jez" -> "@service\nclass Unfinished { fn x: Int = ) }\nfn after(): Int = 1",
    "one/calls.jez" -> "@service\nclass Caller { fn x: Int = { inject[Lost]().y; 1 } }",
    "one/lost.jez" -> "@service\nclass Lost(n: Int) { fn y: Int = z }",
    "other/f.jez" -> "fn f(): String = 1"
  )("List(first) true")

  test("error: mistakes in services that something needs") {
    val first = "one/a.jez" -> "import app.Step\nimport other.f\n@service\nclass First extends Step { fn name: String = f() }"
    val f = "other/f.jez" -> "fn f(): String = 1"
    assertEquals(errorsOf(start, Seq("app/steps.jez" -> steps, first, f)), List("other/f.jez:1:18: expected String, found Int"))
    val broken = "one/a.jez" -> "import app.Step\n@service\nclass First extends Step { fn name: String = ) }"
    assertEquals(errorsOf(start, Seq("app/steps.jez" -> steps, broken)).map(_.takeWhile(_ != ' ')), List("one/a.jez:3:46:"))
    val wrongImport = "one/a.jez" -> "import app.Step\nimport app.Gone\n@service\nclass First extends Step { fn name: String = \"a\" }"
    assertEquals(errorsOf(start, Seq("app/steps.jez" -> steps, wrongImport)), List("one/a.jez:2:12: the package 'app' has no 'Gone'"))
  }

  test("error: a syntax error that hides a service") {
    val broken = "one/a.jez" -> "import app.Step\n@service\nclass (First extends Step { fn name: String = \"a\" }"
    assertEquals(errorsOf(start, Seq("app/steps.jez" -> steps, broken)).map(_.takeWhile(_ != ' ')), List("one/a.jez:3:7:"))
  }

  test("error: a name in a file with a syntax error and a service") {
    val broken = "app/b.jez" -> "@service\nclass Other { fn x: Int = ) }\nfn helper(): Int = 1"
    val main = "import app.{Steps, helper}\nfn main(): Unit = print(inject[Steps]().names + helper().toString)"
    assertEquals(errorsOf(main, Seq("app/steps.jez" -> steps, broken)).map(_.takeWhile(_ != ' ')), List("app/b.jez:2:27:"))
  }

  test("two services in files that nothing mentions") {
    val files = Seq(
      "app/steps.jez" -> "trait Step\n@service\nclass App(step: Step)",
      "b/two.jez" -> "import app.Step\n@service\nclass Two extends Step",
      "a/one.jez" -> "import app.Step\n@service\nclass One extends Step"
    )
    assertEquals(
      errorsOf("import app.App\nfn main(): Unit = { inject[App](); () }", files),
      List("test.jez:2:21: 'step' of App (app/steps.jez:2:1) needs one Step, but 2 services fit: One (a/one.jez:2:1) and Two (b/two.jez:2:1). Ask for one of these types, or pass one to 'inject'")
    )
    // Without 'inject', nobody looks at them.
    assertEquals(errorsOf("import app.App\nimport app.Step\nclass S extends Step\nfn main(): Unit = { App(S()); () }", files :+ ("c/x.jez" -> "@service class (")), List(""))
    assertEquals(errorsOf("import app.App\nfn inject[T](n: Int): Int = n\nfn main(): Unit = print(inject[App](1))", files :+ ("c/x.jez" -> "@service class (")), List(""))
  }

  test("services and tests") {
    val app = "app/steps.jez" -> "trait Step { fn name: String }\n@service\nclass App(step: Step) { fn show: String = step.name }"
    val one = "app/one.jez" -> "@service\nclass One extends Step { fn name: String = \"one\" }"
    val tests = "tests/app.jez" -> "import app.{App, Step}\nclass Fake extends Step { fn name: String = \"fake\" }\n@test\nfn fake(): Unit = check(inject[App](Fake()).show == \"fake\")\n@test\nfn real(): Unit = check(inject[App]().show == \"one\")"
    val bad = "tests/bad.jez" -> "import app.Step\n@service\nclass Second extends Step { fn name: String = \"second\" }"
    val files = Seq(app, one, tests)
    inFolders { folder =>
      val loaded = Loader.load("tests/app.jez", tests._2, folders(files :+ bad), List("tests"))
      assertEquals(Compiler().compileTests(loaded, folder.resolve("a")).map(_.map(_.fullName)), Right(List("tests.fake", "tests.real")))
      val all = Loader.loadAll(folders(files :+ bad), List(List("app"), List("tests")))
      assertEquals(
        Compiler().compileTests(all, folder.resolve("b")).left.map(_.linesIterator.next()),
        Left("tests/bad.jez:2:1: a file in the test folder can't have services, because the tests would find two of everything. Pass the object to 'inject'")
      )
    }
  }

  test("a program in a folder without a project") {
    inFolders { folder =>
      def write(name: String, text: String) =
        Files.createDirectories(folder.resolve(name).getParent)
        Files.writeString(folder.resolve(name), text)
      write("main.jez", start)
      write("app/steps.jez", steps)
      write("app/more/a.jez", "import app.Step\n@service\nclass A extends Step { fn name: String = \"a\" }")
      write("b.jez", "import app.Step\n@service\nclass B extends Step { fn name: String = \"b\" }\nfn main(): Unit = print(1)")
      write("not-a-package/c.jez", "@service class (")
      write(".hidden/c.jez", "@service class (")
      write("other/project.jp", "name = other")
      write("other/c.jez", "@service class (")
      val main = folder.resolve("main.jez")
      val packages = Packages.around(main)
      assertEquals(packages.folders, List(Nil, List("app"), List("app", "more")))
      assertEquals(run(start, BuildMode.Release, packages).output, "List(a, b) true\n")
    }
  }

  test("jez check --services") {
    val source = mail +
      """|trait Step
         |@service
         |object Start extends Step
         |@service
         |class App(mailer: Mailer, steps: List[Step], names: List[Mailer] = List(), log: App+ = None, retries: Int = 3)
         |fn main(): Unit = {
         |  inject[Mailer](Settings("x"))
         |  inject[Users](FakeMailer())
         |}
         |@service
         |class Users(mailer: Mailer, steps: Vector[Step], retries: Int = 3, name: String+, port: Port, tally: Shared[Tally])
         |record Port(n: Int)
         |@service
         |fn port(steps: List[Step]): Port = Port(1)
         |@service
         |class Tally
         |""".stripMargin
    assertEquals(Compiler().injectionsIn(Loader.load("test.jez", source, Packages.none, Nil)), Right(List(
      """|test.jez:12:3: inject[Mailer]
         |  1. SmtpMailer (test.jez:3:1)
         |       settings: Settings = the passed Settings""".stripMargin,
      """|test.jez:13:3: inject[Users]
         |  1. Start (test.jez:7:1), an object
         |  2. port (test.jez:18:1), a function for a Port
         |       steps: List[Step] = Start
         |  3. Tally (test.jez:20:1)
         |  4. Users (test.jez:15:1)
         |       mailer: Mailer = the passed FakeMailer, not SmtpMailer (test.jez:3:1), because passed values come first
         |       steps: Vector[Step] = Start
         |       retries: Int = the default value, because nothing else fits
         |       name: String+ = None, because nothing fits
         |       port: Port = port
         |       tally: Shared[Tally] = Tally in a Shared""".stripMargin
    )))
  }
