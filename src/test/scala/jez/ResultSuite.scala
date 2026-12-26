package jez

/** Runs programs with values that can be missing, results that can be errors, and `?`. */
class ResultSuite extends ProgramChecks:

  testProgram(
    "'?' ends the function wherever it stands",
    """enum Problem {
      |  case Empty
      |  case Bad(text: String)
      |}
      |
      |record User(name: String, age: Int)
      |
      |fn first(xs: Vector[String]): Int+ = Some(xs.headOption?.toInt? + 1)
      |
      |fn sum(xs: Vector[String]): Int+ = {
      |  mt total = 0
      |  for (x : xs) total += x.toInt?
      |  Some(total)
      |}
      |
      |fn upTo(xs: Vector[String], n: Int): Vector[Int]+ = {
      |  mt i = 0
      |  vl out = MtVector[Int]()
      |  while (i < n) {
      |    vl one = "$i:" + (if (i == 3) "x" else "y")
      |    out.add((if (i % 2 == 0) xs[i].toInt? else i) + one.size)
      |    i += 1
      |  }
      |  Some(out.toVector)
      |}
      |
      |fn all(xs: List[String]): Vector[Int]+ = Some((for (x : xs) yield x.toInt?).toVector)
      |
      |fn parse(text: String): Result[Int, Problem] =
      |  if (text.isEmpty) Err(Problem.Empty) else text.toInt match {
      |    case Some(n) => Ok(n)
      |    case None => Err(Bad(text))
      |  }
      |
      |fn user(line: String): Result[User, Problem] = {
      |  vl parts = line.split(",")
      |  vl age = parse(parts[1])?
      |  Ok(User(parts[0], age))
      |}
      |
      |fn users(lines: List[String]): Result[Vector[User], Problem] = {
      |  vl found = MtVector[User]()
      |  for (i : 1 to 2, line : lines if line.size > parse("0")?) found.add(user(line)?)
      |  Ok(found.toVector)
      |}
      |
      |fn cond(xs: MtVector[String]): Int+ = {
      |  mt n = 0
      |  while (xs[n].toInt? < 3) n += 1
      |  Some(n)
      |}
      |
      |fn args(a: String, b: String): String+ = Some("${a + "!"} ${b.toInt?} ${a.toInt?}")
      |
      |fn main(): Unit = {
      |  print(first(Vector("4")))
      |  print(first(Vector("a")))
      |  print(first(Vector()))
      |  print(sum(Vector("1", "2")))
      |  print(sum(Vector("1", "x", "2")))
      |  print(upTo(Vector("1", "2", "3", "4", "a"), 4))
      |  print(upTo(Vector("1", "2", "3", "4", "a"), 5))
      |  print(all(List("1", "2")))
      |  print(all(List("1", "2", "z")))
      |  print(user("Ann,31"))
      |  print(user("Ann,"))
      |  print(user("Ann,x"))
      |  print(users(List("Ann,31", "Bob,5")))
      |  print(users(List("Ann,31", "Bob,z", "C,")))
      |  print(cond(MtVector("1", "2", "3")))
      |  print(cond(MtVector("1", "2", "q")))
      |  print(args("1", "2"))
      |  print(args("1", "x"))
      |  print(args("x", "1"))
      |}
      |""".stripMargin
  )(
    "Some(5)", "None", "None", "Some(3)", "None", "Some(Vector(4, 4, 6, 6))", "None", "Some(Vector(1, 2))", "None",
    "Ok(User(Ann, 31))", "Err(Empty)", "Err(Bad(x))", "Ok(Vector(User(Ann, 31), User(Bob, 5), User(Ann, 31), User(Bob, 5)))",
    "Err(Bad(z))", "Some(2)", "None", "Some(1! 2 1)", "None", "None"
  )

  testProgram(
    "methods of optional values and results, and '?' in function values",
    """record ParseError(message: String) extends Error
      |enum NetError extends Error {
      |  case Timeout(ms: Int)
      |  case Gone
      |  fn message: String = this match {
      |    case Timeout(ms) => "after $ms ms"
      |    case Gone => "gone"
      |  }
      |}
      |fn parse(s: String): Result[Int, ParseError] = s.toInt match {
      |  case Some(n) => Ok(n)
      |  case None => Err(ParseError("'$s' is no number"))
      |}
      |fn load(n: Int): Result[String, NetError] = if (n > 100) Err(Timeout(n)) else if (n < 0) Err(NetError.Gone) else Ok("page $n")
      |fn page(s: String): Result[String, Error] = {
      |  vl n = parse(s)?
      |  Ok(load(n)?)
      |}
      |fn show(r: Result[String, Error]): Unit = r match {
      |  case Ok(t) => print(t)
      |  case Err(e) => print("error: ${e.message}")
      |}
      |fn loud(n: Int): Int = { print("asked"); n }
      |fn firstOr(xs: List[Int], o: Int+): Int+ = Some(xs.headOption.getOrElse(o?))
      |
      |fn main(): Unit = {
      |  show(page("5")); show(page("x")); show(page("500")); show(page("-1"))
      |  vl some: Int+ = Some(4)
      |  vl none: Int+ = None
      |  print("${some.map(_ * 2)} ${none.map(_ * 2)} ${some.flatMap(x => if (x > 3) Some("big") else None)} ${some.filter(_ > 4)} ${some.filter(_ > 3)}")
      |  print("${some.exists(_ > 3)} ${none.exists(_ > 3)} ${some.forall(_ > 4)} ${none.forall(_ > 4)} ${some.contains(4)} ${none.contains(4)} ${some.isEmpty} ${none.isEmpty} ${some.nonEmpty}")
      |  some.foreach(x => print(x))
      |  none.foreach(x => print(x))
      |  print(some.getOrElse(loud(1)))
      |  print(none.getOrElse(loud(1)))
      |  print(some.orElse(Some(loud(2))))
      |  print(none.orElse(Some(loud(2))))
      |  print("7".toInt.orElse(none))
      |  print(firstOr(List(1), None)); print(firstOr(Nil, None)); print(firstOr(Nil, Some(3)))
      |  vl r = parse("12")
      |  vl bad = parse("z")
      |  print("${r.map(_ + 1)} ${bad.map(_ + 1)} ${bad.mapErr(_.message.size)} ${r.mapErr(_.message)} ${r.isOk} ${r.isErr} ${bad.isErr} ${bad.toOption} ${r.toOption}")
      |  print("${r.getOrElse(0)} ${bad.getOrElse(loud(0))} ${r.flatMap(n => parse("$n$n"))} ${r.flatMap(n => parse("$n z"))}")
      |  print(List("1", "2", "x").map(s => Some(s.toInt? + 1)))
      |  print(List("1", "2", "x").map(s => { vl n = parse(s)?; Ok(n * 2) }))
      |  vl f = (s: String) => { vl n = parse(s)?; Ok(n * 2) }
      |  print(f("21"))
      |  print(some.flatMap(x => Some(x + none?)))
      |  print(Array.tabulate(3) { i => Some("${i}".toInt? + i) })
      |}
      |""".stripMargin
  )(
    "page 5", "error: 'x' is no number", "error: after 500 ms", "error: gone", "Some(8) None Some(big) None Some(4)",
    "true false false true true false false true true", "4", "4", "asked", "1", "Some(4)", "asked", "Some(2)", "Some(7)",
    "Some(1)", "None", "Some(3)", "Ok(13) Err(ParseError('z' is no number)) Err(16) Ok(12) true false true None Some(12)",
    "asked", "12 0 Ok(1212) Err(ParseError('12 z' is no number))", "List(Some(2), Some(3), None)",
    "List(Ok(2), Ok(4), Err(ParseError('x' is no number)))", "Ok(42)", "None", "Array(Some(0), Some(2), Some(4))"
  )

  testProgram(
    "function values for pairs, and collections from maps and strings",
    """fn main(): Unit = {
      |  vl ages = Map("Ann" -> 31, "Bob" -> 5)
      |  print(ages.keys.toVector.sorted)
      |  print(ages.values.sorted)
      |  print(ages.keys.append("Cy").size)
      |  print(ages.map((name, age) => (name, age + 1))["Ann"])
      |  print(ages.map((name, age) => "$name $age").toVector.sorted)
      |  print(ages.filter((_, age) => age > 10))
      |  print(List((1, 2), (3, 4)).map(_ + _))
      |  print(List(1, 2).zipWithIndex.foldLeft(0, (sum, pair) => sum + pair[0] * pair[1]))
      |  ages.foreach((name, age) => if (age > 10) print(name))
      |  print("Hello, World".filter(_.isLetter))
      |  print("héllo".map(_.toUpper))
      |  print("abc".map(_.toInt))
      |  print("abc".map(c => "$c$c").join("-"))
      |  vl m = MtMap("a" -> 1); vl ks = m.keys; m["b"] = 2; print("$ks ${m.values}")
      |}
      |""".stripMargin
  )(
    "Vector(Ann, Bob)", "Vector(5, 31)", "3", "32", "Vector(Ann 31, Bob 5)", "Map(Ann -> 31)", "List(3, 7)", "2", "Ann",
    "HelloWorld", "HÉLLO", "Vector(97, 98, 99)", "aa-bb-cc", "Set(a) Vector(1, 2)"
  )

  testProgram(
    "a '?' that ends the function early frees everything",
    """class Item(vl name: String)
      |fn pick(xs: MtVector[Item], i: Int): Item+ = if (i < xs.size) Some(xs[i]) else None
      |fn joined(xs: MtVector[Item], from: Int): String+ = {
      |  mt text = "start"
      |  vl kept = Item("kept $from")
      |  for (i : from to 3, twice : 0 until 2) {
      |    vl item = pick(xs, i)?
      |    vl longer = { vl own = "${item.name}$twice"; own + pick(xs, i + 1)?.name }
      |    text += longer
      |  }
      |  Some(text + kept.name)
      |}
      |fn main(): Unit = {
      |  vl xs = MtVector[Item]()
      |  for (i : 0 to 4) {
      |    print(joined(xs, 2))
      |    xs.add(Item("<$i>"))
      |  }
      |  print(joined(xs, 2))
      |}
      |""".stripMargin
  )("None", "None", "None", "None", "None", "Some(start<2>0<3><2>1<3><3>0<4><3>1<4>kept 2)")

  testProgram(
    "the methods of results that look at the value",
    """fn main(): Unit = {
      |  vl ok: Result[Int, String] = Ok(1)
      |  vl err: Result[Int, String] = Err("e")
      |  ok.foreach(x => print(x))
      |  err.foreach(x => print(x))
      |  print(ok.orElse({ print("not needed"); Ok(2) }))
      |  print(err.orElse({ print("needed"); Ok(2) }))
      |  print("${ok.exists(_ == 1)} ${err.exists(_ == 1)} ${ok.forall(_ == 2)} ${err.forall(_ == 2)} ${ok.contains(1)} ${err.contains(1)}")
      |}
      |""".stripMargin
  )("1", "Ok(1)", "needed", "Ok(2)", "true false false true true false")
