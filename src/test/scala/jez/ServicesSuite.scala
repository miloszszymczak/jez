package jez

import jez.lower.{BuildMode, Lowering}
import jez.typed.Typer

/** `@service` and `inject`. */
class ServicesSuite extends ProgramChecks:

  /** The packages that these files make, whose names have their folders in them. */
  private def folders(files: Seq[(String, String)]): Packages = path =>
    files.toList.filter((name, _) => name.split('/').init.toList == path)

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
       |fn made(): Int = 1
       |@service
       |enum E { case A }
       |fn main(): Unit = {
       |  @service class Inner
       |}""".stripMargin
  )(
    "test.jez:1:1: 'Box' has type parameters, so it can't be a service. Nothing says what they stand for",
    "test.jez:3:1: '@service' can't stand before a record, only before a class or an object",
    "test.jez:5:1: '@service' takes no arguments",
    "test.jez:7:1: '@service' can't stand before a function, only before a class or an object",
    "test.jez:9:1: '@service' can't stand before an enum, only before a class or an object",
    "test.jez:12:3: a service has to stand outside of functions"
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
         |class Users(mailer: Mailer, steps: Vector[Step], retries: Int = 3, name: String+)
         |""".stripMargin
    assertEquals(Compiler().injectionsIn(Loader.load("test.jez", source, Packages.none, Nil)), Right(List(
      """|test.jez:12:3: inject[Mailer]
         |  1. SmtpMailer (test.jez:3:1)
         |       settings: Settings = the passed Settings""".stripMargin,
      """|test.jez:13:3: inject[Users]
         |  1. Start (test.jez:7:1), an object
         |  2. Users (test.jez:15:1)
         |       mailer: Mailer = the passed FakeMailer, not SmtpMailer (test.jez:3:1), because passed values come first
         |       steps: Vector[Step] = Start
         |       retries: Int = the default value, because nothing else fits
         |       name: String+ = None, because nothing fits""".stripMargin
    )))
  }
