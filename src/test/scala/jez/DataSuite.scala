package jez

import jez.lower.BuildMode

/** Runs programs with records, enums, `match` and generics. */
class DataSuite extends ProgramChecks:

  private val point =
    """record Point(x: Double, y: Double = 0) {
      |  fn +(other: Point): Point = Point(x + other.x, y + other.y)
      |  fn -(other: Point): Point = this + -other
      |  fn -(): Point = Point(-x, -y)
      |  fn *(by: Double): Point = copy(x = x * by, y = this.y * by)
      |  fn <(other: Point): Bool = norm < other.norm
      |  fn [](i: Int): Double = if (i == 0) x else y
      |  fn norm: Double = this dot this
      |  infix fn dot(other: Point): Double = x * other.x + y * other.y
      |  object {
      |    fn origin(): Point = Point(0)
      |    fn unit: Point = origin() + Point(1, 1)
      |  }
      |}
      |""".stripMargin

  private val tree =
    """enum Tree {
      |  case Leaf
      |  case Node(left: Tree, value: Int, right: Tree)
      |
      |  fn add(v: Int): Tree = this match {
      |    case Leaf                      => Tree.Node(Tree.Leaf, v, Leaf)
      |    case Node(l, x, r) if v < x    => Tree.Node(l.add(v), x, r)
      |    case Node(l, x, r) if v > x    => Tree.Node(l, x, r.add(v))
      |    case _                         => this
      |  }
      |  fn sum: Int = this match {
      |    case Leaf          => 0
      |    case Node(l, x, r) => l.sum + x + r.sum
      |  }
      |}
      |""".stripMargin

  private val generic =
    """enum Opt[T] {
      |  case Some(value: T)
      |  case None
      |  fn or(other: T): T = this match {
      |    case Some(v) => v
      |    case None    => other
      |  }
      |}
      |enum Chain[T] {
      |  case Link(head: T, tail: Chain[T])
      |  case End
      |}
      |record Pair[A, B](first: A, second: B) {
      |  fn swap: Pair[B, A] = Pair(second, first)
      |  fn with[C](third: C): Pair[Pair[A, B], C] = Pair(this, third)
      |}
      |fn length[T](chain: Chain[T], sofar: Int = 0): Int = chain match {
      |  case Chain.Link(_, tail) => length(tail, sofar + 1)
      |  case Chain.End           => sofar
      |}
      |fn count(n: Int): Chain[Int] = {
      |  mt chain: Chain[Int] = Chain.End
      |  mt i = 0
      |  while (i < n) {
      |    chain = Chain.Link(i, chain)
      |    i += 1
      |  }
      |  chain
      |}
      |fn first[T](a: T, b: T): T = a
      |""".stripMargin

  /** Prints each expression on its own line, next to the given definitions. */
  private def testPrinted(name: String, definitions: String)(expected: (String, String)*)(using munit.Location): Unit =
    val prints = expected.map((code, _) => s"print($code)\n").mkString
    testProgram(name, s"${definitions}fn main(): Unit = {\n$prints}")(expected.map(_._2)*)

  testPrinted("records", point)(
    "Point(1, 2)" -> "Point(1.0, 2.0)",
    "Point(y = 1, x = 2)" -> "Point(2.0, 1.0)",
    "Point(3)" -> "Point(3.0, 0.0)",
    "Point(3).x" -> "3.0",
    "Point(1, 2) + Point(10, 20)" -> "Point(11.0, 22.0)",
    "Point(1, 2) - Point(10, 20)" -> "Point(-9.0, -18.0)",
    "-Point(1, 2)" -> "Point(-1.0, -2.0)",
    "Point(1, 2) * 3" -> "Point(3.0, 6.0)",
    "Point(1, 2) < Point(2, 1)" -> "false",
    "Point(1, 2)[1]" -> "2.0",
    "Point(3, 4).norm" -> "25.0",
    "Point(1, 2) dot Point(3, 4)" -> "11.0",
    "Point(1, 2).dot(Point(3, 4))" -> "11.0",
    "Point.origin()" -> "Point(0.0, 0.0)",
    "Point.unit" -> "Point(1.0, 1.0)",
    "Point(1, 2).copy()" -> "Point(1.0, 2.0)",
    "Point(1, 2).copy(y = 5)" -> "Point(1.0, 5.0)",
    "Point(1, 2) == Point(1, 2)" -> "true",
    "Point(1, 2) != Point(1, 3)" -> "true",
    "Point(0.0 / 0) == Point(0.0 / 0)" -> "true"
  )

  testProgram(
    "a type can define its own ==, which also counts inside other data",
    """record Name(id: Int, note: Int) { fn ==(other: Name): Bool = id == other.id }
      |record Box(name: Name)
      |fn main(): Unit = {
      |  print(Name(1, 2) == Name(1, 3))
      |  print(Name(1, 2) != Name(2, 2))
      |  print(Box(Name(1, 2)) == Box(Name(1, 3)))
      |}
      |""".stripMargin
  )("true", "true", "true")

  testProgram(
    "enums and match",
    """enum Color { case Red, Green, Blue }
      |enum Shape {
      |  case Circle(r: Double)
      |  case Rect(w: Double, h: Double)
      |  case Mixed(a: Int, b: Double, c: Bool, d: Color)
      |  case Empty
      |}
      |fn area(s: Shape): Double = s match {
      |  case Shape.Circle(r)                         => 3 * r * r
      |  case Shape.Rect(w, h) if w == h              => -w * h
      |  case Shape.Rect(w, h)                        => w * h
      |  case Shape.Mixed(a, b, true, Color.Blue)     => a.toDouble + b
      |  case Shape.Mixed(_, _, _, Color.Red | Color.Green) => 7
      |  case other @ Shape.Mixed(_, _, _, _)         => { print(other); 8 }
      |  case Shape.Empty                             => 0
      |}
      |fn name(n: Int): Unit = n match {
      |  case 0          => print("zero")
      |  case 1 | 2      => print("few")
      |  case x if x < 0 => print("negative $x")
      |  case _          => print("many")
      |}
      |fn main(): Unit = {
      |  print(area(Shape.Circle(1)))
      |  print(area(Shape.Rect(2, 2)))
      |  print(area(Shape.Rect(2, 3)))
      |  print(area(Shape.Mixed(1, 0.5, true, Color.Blue)))
      |  print(area(Shape.Mixed(1, 0.5, false, Color.Green)))
      |  print(area(Shape.Mixed(1, 0.5, false, Color.Blue)))
      |  print(area(Shape.Empty))
      |  name(0); name(2); name(-5); name(9)
      |  print(Color.Red == Color.Red)
      |  print(Shape.Circle(1) == Shape.Circle(1))
      |  print(Shape.Circle(1) == Shape.Rect(1, 1))
      |  vl d: Double = Color.Green match { case Color.Green => 1; case _ => 2 }
      |  print(d)
      |  print(true match { case true => 1; case false => 2.5 })
      |}
      |""".stripMargin
  )(
    "3.0", "-4.0", "6.0", "1.5", "7.0", "Mixed(1, 0.5, false, Blue)", "8.0", "0.0",
    "zero", "few", "negative -5", "many", "true", "true", "false", "1.0", "1.0"
  )

  testProgram(
    "data that contains itself",
    tree +
      """fn main(): Unit = {
        |  mt t = Tree.Leaf.add(5).add(2).add(9)
        |  vl old = t
        |  t = t.add(7).add(2)
        |  print(old)
        |  print(t)
        |  print("${old.sum} ${t.sum} ${old == t} ${t == old.add(7)}")
        |  t match {
        |    case Tree.Node(_, _, Tree.Node(Tree.Node(l, x, _), _, r)) => print("$l $x $r")
        |    case _ => print("no")
        |  }
        |}
        |""".stripMargin
  )(
    "Node(Node(Leaf, 2, Leaf), 5, Node(Leaf, 9, Leaf))",
    "Node(Node(Leaf, 2, Leaf), 5, Node(Node(Leaf, 7, Leaf), 9, Leaf))",
    "16 23 false true",
    "Leaf 7 Leaf"
  )

  testPrinted("generics", generic)(
    "Pair(1, true)" -> "Pair(1, true)",
    "Pair(1, true).swap" -> "Pair(true, 1)",
    "Pair(1, true).with(2.5)" -> "Pair(Pair(1, true), 2.5)",
    "Pair(1, true).with[Long](2).second + 1L" -> "3",
    "Pair[Long, Double](1, 2)" -> "Pair(1, 2.0)",
    "first(1, 2.5)" -> "1.0",
    "first(1, 2)" -> "1",
    "first(3, 2L)" -> "3",
    "first[Double](1, 2)" -> "1.0",
    "first(Opt.None, Opt.Some(1))" -> "None",
    "Opt.Some(Pair(1, 2)).or(Pair(3, 4)).second" -> "2",
    "Opt.Some(1) == Opt.None" -> "false",
    "(if (1 < 2) Opt.None else Opt.Some(2)).or(3)" -> "3",
    "Pair((), 1)" -> "Pair((), 1)",
    "length(count(10))" -> "10",
    "count(3)" -> "Link(2, Link(1, Link(0, End)))"
  )

  testProgram(
    "long chains are built, compared and freed without running out of stack",
    generic +
      """fn main(): Unit = {
        |  vl a = count(1000000)
        |  print(length(a))
        |  print(a == count(1000000))
        |}
        |""".stripMargin
  )("1000000", "true")

  testProgram(
    "a tree that is deep on both sides is freed without running out of stack",
    tree +
      """fn main(): Unit = {
        |  mt left = Tree.Leaf
        |  mt right = Tree.Leaf
        |  mt i = 0
        |  while (i < 1000000) {
        |    left = Tree.Node(left, i, Tree.Leaf)
        |    right = Tree.Node(Tree.Leaf, i, right)
        |    i += 1
        |  }
        |  vl both = Tree.Node(left, 0, right)
        |  print(both == Tree.Leaf)
        |}
        |""".stripMargin
  )("false")

  testProgram(
    "every way to use data frees it",
    generic + tree +
      """record Big(a: Tree, b: Tree, c: Opt[Tree], d: Pair[Long, Long], e: Pair[Long, Long], f: Double, g: Double)
        |fn drop(t: Tree, use: Bool): Int = if (use) t.sum else 0
        |fn one(): Tree = Tree.Leaf.add(1)
        |fn loop(t: Tree, n: Int): Tree = if (n == 0) t else loop(t.add(n), n - 1)
        |fn pick(big: Big, n: Int): Tree = n match {
        |  case 0 => big.a
        |  case 1 => big.c match { case Opt.Some(t) if t.sum > 100 => t; case Opt.Some(_) => big.b; case Opt.None => one() }
        |  case _ => Tree.Leaf
        |}
        |fn main(): Unit = {
        |  one()
        |  vl unused = one()
        |  vl _ = one()
        |  vl t = one().add(3)
        |  print(drop(t, true) + drop(t, false) + drop(one(), false))
        |  mt m = t
        |  m = m
        |  mt i = 0
        |  while (i < 3) {
        |    vl inner = m.add(i)
        |    if (i == 1) m = inner
        |    t
        |    i += 1
        |  }
        |  print(loop(m, 5).sum)
        |  vl big = Big(t, m, Opt.Some(one()), Pair(1, 2), Pair(3, 4), 5, 6)
        |  vl other = big.copy(a = Tree.Leaf, d = Pair(7, 8))
        |  print(pick(big, 0).sum + pick(other, 0).sum + pick(big, 1).sum + pick(big, 2).sum)
        |  print(big == other)
        |  print(other.d)
        |  vl Big(a, _, c, _, _, f, _) = big
        |  print("$a $c $f")
        |  vl Pair(x, mt1) = Pair(one(), one())
        |  print(x == mt1)
        |  print(Opt.Some(Opt.Some(t)).or(Opt.None).or(one()).sum)
        |  print({ vl y = one(); y }.sum)
        |  if (t == m && one() == one()) print("same") else print("different")
        |}
        |""".stripMargin
  )(
    "4", "15", "8", "false", "Pair(7, 8)", "Node(Leaf, 1, Node(Leaf, 3, Leaf)) Some(Node(Leaf, 1, Leaf)) 5.0", "true", "4", "1", "same"
  )

  testProgram(
    "loops by recursion need no extra stack for the data that they pass on",
    generic + tree +
      """fn grow(t: Tree, n: Int): Tree = if (n == 0) t else grow(if (n % 1000 == 0) t.add(n % 7) else t, n - 1)
        |fn read(t: Tree, n: Int): Int = if (n == 0) t.sum else read(Tree.Node(Tree.Leaf, n, Tree.Leaf), n - 1)
        |fn even(t: Tree, n: Int): Bool = if (n == 0) t == Tree.Leaf else odd(Tree.Node(Tree.Leaf, n, Tree.Leaf), n - 1)
        |fn odd(t: Tree, n: Int): Bool = if (n == 0) t == Tree.Leaf else even(Tree.Leaf, n - 1)
        |fn main(): Unit = {
        |  print(grow(Tree.Leaf, 1000000).sum)
        |  print(read(Tree.Leaf, 1000000))
        |  print(even(Tree.Leaf, 1000000))
        |}
        |""".stripMargin
  )("21", "1", "true")

  testProgram(
    "a value that is replaced can be used up, but not if something else has it",
    tree +
      """fn main(): Unit = {
        |  mt t = Tree.Leaf.add(5).add(3).add(8)
        |  vl before = t
        |  t = t.add(4)
        |  t = t.add(9)
        |  print(before)
        |  print(t)
        |  t = if (t.sum > 100) t else Tree.Node(t, 1, t)
        |  t = t match { case Tree.Node(l, k, _) => Tree.Node(l, k, Tree.Leaf); case Tree.Leaf => t }
        |  print(t.sum)
        |  t = { t = t.add(50); t.add(60) }
        |  print(t.sum)
        |  print(before.sum)
        |}
        |""".stripMargin
  )(
    "Node(Node(Leaf, 3, Leaf), 5, Node(Leaf, 8, Leaf))",
    "Node(Node(Leaf, 3, Node(Leaf, 4, Leaf)), 5, Node(Leaf, 8, Node(Leaf, 9, Leaf)))",
    "30",
    "140",
    "16"
  )

  testProgram(
    "a function can read data while a later argument replaces it",
    tree +
      """fn both(a: Tree, b: Int, c: Tree): Int = a.sum * 100 + b * 10 + c.sum
        |fn main(): Unit = {
        |  mt t = Tree.Leaf.add(1)
        |  print(both(t, { t = Tree.Leaf.add(2); 3 }, t))
        |  print(both(t.add(1), { t = Tree.Leaf; 4 }, Tree.Leaf.add(7)))
        |}
        |""".stripMargin
  )("132", "347")

  testProgram(
    "taking data apart keeps the parts that are used",
    tree +
      """record Two(a: Tree, b: Tree, n: Int)
        |enum Shape { case Of(two: Two, rest: Shape); case Nothing }
        |fn left(s: Shape): Tree = s match {
        |  case Shape.Of(Two(a, _, n), _) if n > 1 => a
        |  case Shape.Of(Two(_, b, _), rest)       => if (rest == Shape.Nothing) b else left(rest)
        |  case Shape.Nothing                      => Tree.Leaf
        |}
        |fn swap(s: Shape): Shape = s match {
        |  case Shape.Of(Two(a, b, n), rest) => if (n == 3) s else Shape.Of(Two(b, a, n), swap(rest))
        |  case Shape.Nothing                => s
        |}
        |fn main(): Unit = {
        |  vl x = Tree.Leaf.add(1)
        |  vl y = Tree.Leaf.add(2)
        |  vl s = Shape.Of(Two(x, y, 1), Shape.Of(Two(y, x, 2), Shape.Of(Two(x, x, 3), Shape.Nothing)))
        |  print(left(s))
        |  print(left(swap(s)))
        |  print(left(Shape.Of(Two(x, y, 0), Shape.Nothing)))
        |  print(swap(swap(s)) == s)
        |}
        |""".stripMargin
  )("Node(Leaf, 2, Leaf)", "Node(Leaf, 1, Leaf)", "Node(Leaf, 2, Leaf)", "true")

  testProgram(
    "cases without the name of their enum, where the type is known",
    """enum Opt[T] {
      |  case Some(value: T)
      |  case None
      |  fn or(other: T): T = this match { case Some(value) => value; case None => other }
      |  fn color: Color = if (this == None) None else Green
      |}
      |enum Color { case Red, Green, None }
      |record Circle(r: Int)
      |enum Shape { case Circle(shape: Circle); case Many(first: Shape, second: Opt[Shape] = None); case Empty }
      |fn find(n: Int): Opt[Int] = if (n > 0) Some(n) else None
      |fn same[T](a: T, b: T): Bool = a == b
      |fn radius(s: Shape): Int = s match {
      |  case Circle(Circle(r))               => r
      |  case Many(first, Some(Circle(c)))    => radius(first) + c.r
      |  case Many(first, None)               => radius(first)
      |  case Many(_, Some(_)) | Empty        => 0
      |}
      |fn main(): Unit = {
      |  vl x: Opt[Int] = None
      |  vl y: Opt[Opt[Double]] = Some(Some(1))
      |  vl z: Opt[Opt[Int]] = Some[Opt[Int]](None)
      |  print("$x $y $z ${find(3).or(1)} ${find(0) == None}")
      |  mt color: Color = Red
      |  print(color == Green)
      |  color = { print("change"); if (color == Red) Green else Red }
      |  print("$color ${same(color, Red)} ${same(Color.Green, Green)}")
      |  print("${x.color} ${find(1).color}")
      |  print(radius(Many(Circle(Circle(2)), Some(Circle(Circle(3))))))
      |  print(radius(Many(Circle(Circle(4)))) + radius(Many(Empty, Some(Empty))))
      |  vl second = Shape.Many(Empty) match { case Many(_, s) => s; case _ => Opt.None }
      |  print(second)
      |}
      |""".stripMargin
  )("None Some(Some(1.0)) Some(None) 3 true", "false", "change", "Green false true", "None Green", "5", "4", "None")

  testProgram(
    "types that contain each other",
    """enum Opt[T] { case Some(value: T); case None }
      |record Person(id: Int, boss: Opt[Person], team: Team)
      |enum Team { case Of(first: Person, rest: Team); case Nobody }
      |fn main(): Unit = {
      |  vl a = Person(1, Opt.None, Team.Nobody)
      |  vl b = Person(2, Opt.Some(a), Team.Of(a, Team.Of(a, Team.Nobody)))
      |  print(b)
      |  print(b.boss == Opt.Some(a))
      |}
      |""".stripMargin
  )("Person(2, Some(Person(1, None, Nobody)), Of(Person(1, None, Nobody), Of(Person(1, None, Nobody), Nobody)))", "true")

  testProgram(
    "defaults of fields and generic functions",
    """enum Opt[T] { case Some(value: T); case None }
      |record Box[T](value: Opt[T] = Opt.None, size: Int = 1 + 2)
      |fn wrap[T](value: T, box: Box[T] = Box()): Box[T] = box.copy(value = Opt.Some(value))
      |fn main(): Unit = {
      |  print(Box[Int]())
      |  print(wrap(true))
      |  print(wrap(2, Box(size = 9)))
      |}
      |""".stripMargin
  )("Box(None, 3)", "Box(Some(true), 3)", "Box(Some(2), 9)")

  test("a definition that uses itself with ever larger types is reported") {
    val source =
      """record Box[T](value: T)
        |fn grow[T](value: T, n: Int): Int = if (n == 0) 0 else grow(Box(value), n - 1)
        |fn main(): Unit = print(grow(1, 3))
        |""".stripMargin
    val folder = java.nio.file.Files.createTempDirectory("jez-test")
    val result = Compiler().compile("test.jez", source, BuildMode.Release, folder.resolve("program"))
    java.nio.file.Files.delete(folder)
    assertEquals(result, Left("test.jez: 'grow' uses itself with endlessly many different types"))
  }
