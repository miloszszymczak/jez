package jez.syntax

import jez.syntax.Expr.*

class ParserSuite extends munit.FunSuite:

  /** Spans don't take part in comparisons, so expected trees use any span. */
  private given Span = Span(0, 0)

  private def parsed(source: String)(using munit.Location): SourceFile =
    Parser.parse(source) match
      case Right(file) => file
      case Left(error) => fail("\n" + error.render("test.jez", source))

  private def statementsIn(body: String)(using munit.Location): List[Statement] =
    // The first statement keeps `{ x => ... }` from being read as a function.
    parsed(s"fn test(): Unit = {\n()\n$body\n}").statements match
      case List(Definition.Function(_, _, _, _, _, Some(Block(_ :: statements)), _)) => statements
      case other => fail(s"unexpected tree: $other")

  private def only[T](items: List[T])(using munit.Location): T = items match
    case List(item) => item
    case _          => fail(s"expected one item, found ${items.length}: $items")

  private def testExpr(source: String, expected: Statement)(using munit.Location): Unit =
    test(source)(assertEquals(only(statementsIn(source)), expected))

  /** Checks grouping: both sources must give the same tree. */
  private def testSame(source: String, explicit: String)(using munit.Location): Unit =
    test(s"$source is $explicit")(assertEquals(statementsIn(source), statementsIn(explicit)))

  private def testDefinition(source: String, expected: Definition*)(using munit.Location): Unit =
    test(source)(assertEquals(parsed(source).statements, expected.toList))

  private def testType(source: String, expected: Type)(using munit.Location): Unit =
    test(s"type $source")(assertEquals(parsed(s"type X = $source").statements, List(Definition.Alias(Set.empty, "X", Nil, expected))))

  private def testPattern(source: String, expected: Pattern)(using munit.Location): Unit =
    test(s"case $source") {
      only(statementsIn(s"x match { case $source => 0 }")) match
        case Match(_, List(MatchCase(pattern, None, _))) => assertEquals(pattern, expected)
        case other                                       => fail(s"unexpected tree: $other")
    }

  /** The part of the source between `«` and `»` is where the error must be. */
  private def testError(marked: String, message: String)(using munit.Location): Unit =
    test(s"error: $marked") {
      val source = marked.replace("«", "").replace("»", "")
      val span = Span(marked.indexOf('«'), marked.indexOf('»') - 1)
      assertEquals(Parser.parse(source), Left(SourceError(message, span)))
    }

  private def testBodyError(marked: String, message: String)(using munit.Location): Unit =
    testError(s"fn f(): Unit = {\n$marked\n}", message)

  private val a = Name("a")
  private val b = Name("b")
  private val x = Name("x")
  private val xs = Name("xs")
  private def int(value: Int) = WholeNumber(BigInt(value), false, false)
  private def named(name: String, args: Type*) = Type.Named(List(name), args.toList)
  private def call(target: Expr, args: Expr*) = Call(target, args.toList.map(Argument(None, _, false)))
  private def param(name: String, tpe: Type, default: Option[Expr] = None, kind: ParamKind = ParamKind.Single, field: Option[Field] = None) =
    Param(name, tpe, default, kind, field)
  private def characters(value: String) = Text(List(TextPiece.Characters(value)))

  // Every program and example of the language document

  test("the sample program") {
    val file = parsed(Samples.program)
    val names = file.statements.map {
      case Import(path, List(ImportSelector.Named(name))) => (path :+ name).mkString("import ", ".", "")
      case Definition.Record(_, name, _, _, _, members, _)  => s"record $name ${members.length}"
      case Definition.Enum(_, name, _, _, members, _)       => s"enum $name ${members.length}"
      case Definition.Function(_, name, _, _, _, _, _)     => s"fn $name"
      case other                                          => other.toString
    }
    assertEquals(
      names,
      List("import jez.io.File", "record Point 2", "enum Shape 2", "fn area", "fn totalArea", "fn loadTitle", "fn main")
    )
  }

  for source <- Samples.definitions do test(s"document: $source")(parsed(source): Unit)
  for source <- Samples.statements do test(s"document: $source")(statementsIn(source): Unit)

  test("damaged programs give a result, not a crash") {
    val source = Samples.program
    for i <- source.indices do
      Parser.parse(source.take(i)): Unit
      Parser.parse(source.patch(i, "", 1)): Unit
  }

  test("deeply nested brackets stay fast") {
    parsed("vl x = " + "a[" * 300 + "a" + "]" * 300): Unit
    parsed("vl x = " + "(" * 300 + "a" + ")" * 300): Unit
  }

  // Line ends

  test("a line break ends a statement") {
    assertEquals(statementsIn("a\n-b"), List(a, Prefix("-", b)))
    assertEquals(statementsIn("a\n(b)"), List(a, b))
    assertEquals(statementsIn("a\n{ b }"), List(a, Block(List(b))))
  }
  testSame("a +\n b", "a + b")
  testSame("xs.\nmap(a)", "xs.map(a)")
  testSame("if (a)\n b else\n x", "if (a) b else x")
  testSame("vl y =\n a", "vl y = a")
  testSame("(a\n + b)", "a + b")
  testSame("f(\n a,\n b\n)", "f(a, b)")
  test("a block between parentheses has its own lines") {
    assertEquals(only(statementsIn("f({ a\n b })")), call(Name("f"), Block(List(a, b))))
  }
  test("a type ending in + ends the line, unlike an addition") {
    val source = "trait T {\n  fn next(): Node+\n  fn size(): Int\n}"
    only(parsed(source).statements) match
      case Definition.Trait(_, _, _, _, members) => assertEquals(members.length, 2)
      case other                                 => fail(s"unexpected tree: $other")
  }
  test("Windows line ends")(assertEquals(statementsIn("a\r\nb"), List(a, b)))
  test("comments nest and count as blanks") {
    assertEquals(statementsIn("a /* x /* y */ z */ + b // c"), List(Infix(a, "+", b)))
    assertEquals(statementsIn("a /* \n */ b"), List(a, b))
  }

  testSame("xs\n .map(a)\n // comment\n .filter(b)", "xs.map(a).filter(b)")
  testSame("if (a) {\n b\n}\nelse x", "if (a) {\n b\n} else x")
  testSame("a; b;; x;", "a\nb\nx")
  testSame("f(\n a,\n b,\n)", "f(a, b)")

  // Operators

  testSame("0 until n + 1", "0 until (n + 1)")
  testSame("a + b * x - 1", "(a + (b * x)) - 1")
  testSame("a < b && x == 1 || b", "((a < b) && (x == 1)) || b")
  testSame("a | b ^ x & 1", "a | (b ^ (x & 1))")
  testSame("a << b + 1", "a << (b + 1)")
  testSame("a :: b :: xs", "a :: (b :: xs)")
  testSame("a - b - x", "(a - b) - x")
  testSame("-a.b + !x", "(-(a.b)) + (!x)")
  testSame("a.f()?.b", "((a.f())?).b")
  testExpr("0 to 5", Infix(int(0), "to", int(5)))
  testExpr("a between b and 5", Between(a, Bound(b, true), Bound(int(5), true)))
  testExpr("a between +b and b- && a", Infix(Between(a, Bound(b, true), Bound(b, false)), "&&", a))
  testExpr("a between b- and (a - b)-", Between(a, Bound(b, false), Bound(Infix(a, "-", b), false)))
  testExpr("a between b-1 and b - 1", Between(a, Bound(Infix(b, "-", int(1)), true), Bound(Infix(b, "-", int(1)), true)))
  testExpr("-5.abs", Select(int(-5), "abs"))
  testExpr("- 5", Prefix("-", int(5)))
  testExpr("a-1", Infix(a, "-", int(1)))
  testExpr("5.seconds", Select(int(5), "seconds"))
  testExpr("1.50", DecimalNumber(BigDecimal("1.5"), None))
  testExpr("99999999999999999999", WholeNumber(BigInt("99999999999999999999"), false, false))

  // Assignment

  testExpr("x = 1", Assign(x, None, int(1)))
  testExpr("x += 1", Assign(x, Some("+"), int(1)))
  testExpr("xs[0] = a.b", Assign(Brackets(xs, Some(int(0)), None), None, Select(a, "b")))

  // Calls, brackets and functions

  testExpr("f(a, x = 1)", Call(Name("f"), List(Argument(None, a, false), Argument(Some("x"), int(1), false))))
  testExpr("f(a)(b)", call(call(Name("f"), a), b))
  testExpr("xs[a]", Brackets(xs, Some(a), Some(List(named("a")))))
  testExpr("xs[a + 1]", Brackets(xs, Some(Infix(a, "+", int(1))), None))
  testExpr("xs[a+]", Brackets(xs, None, Some(List(Type.Optional(named("a"))))))
  testExpr("M[A, B]()", call(Brackets(Name("M"), None, Some(List(named("A"), named("B"))))))
  testExpr("xs.f { a }", call(Select(xs, "f"), Block(List(a))))
  testExpr("x => a", Lambda(List(LambdaParam(Some("x"), None)), a))
  testExpr("() => a", Lambda(Nil, a))
  testExpr("(x: A => B, a) => b", Lambda(List(LambdaParam(Some("x"), Some(Type.Function(List(named("A")), named("B")))), LambdaParam(Some("a"), None)), b))
  testExpr("{ x => a\n b }", Lambda(List(LambdaParam(Some("x"), None)), Block(List(a, b))))
  testExpr("f(_ * 2)", call(Name("f"), ShortLambda(1, Infix(Placeholder(0), "*", int(2)))))
  testExpr("f(_)", ShortLambda(1, call(Name("f"), Placeholder(0))))
  testExpr("f(_, a, _)", ShortLambda(2, call(Name("f"), Placeholder(0), a, Placeholder(1))))
  testExpr("_ + f(_ + 1)", ShortLambda(1, Infix(Placeholder(0), "+", call(Name("f"), ShortLambda(1, Infix(Placeholder(0), "+", int(1)))))))
  testExpr("()", UnitValue())
  testExpr("(a, b)", Tuple(List(a, b)))
  testExpr("{}", Block(Nil))

  testExpr("this.a", Select(This(), "a"))
  testExpr("f(a) { b }", call(Name("f"), a, Block(List(b))))
  testExpr("f(a)(b) { x }", call(call(Name("f"), a), b, Block(List(x))))
  testExpr("f(a).b { x }", call(Select(call(Name("f"), a), "b"), Block(List(x))))
  testExpr("f(a)? { x }", call(PassUp(call(Name("f"), a)), Block(List(x))))
  testExpr("_ => a", Lambda(List(LambdaParam(None, None)), a))
  testExpr("(_, x) => a", Lambda(List(LambdaParam(None, None), LambdaParam(Some("x"), None)), a))
  testExpr(
    "f { case (a, b) => a\n case _ => b }",
    call(
      Name("f"),
      MatchLambda(
        List(
          MatchCase(Pattern.Tuple(List(Pattern.Bind("a"), Pattern.Bind("b"))), None, a),
          MatchCase(Pattern.Wildcard(), None, b)
        )
      )
    )
  )
  testExpr("f(a, xs*)", Call(Name("f"), List(Argument(None, a, false), Argument(None, xs, true))))
  testExpr("fn g: Int = 1", Definition.Function(Set.empty, "g", Nil, None, named("Int"), Some(int(1))))
  testExpr("record P(a: Int)", Definition.Record(Set.empty, "P", Nil, List(param("a", named("Int"))), Nil, Nil))

  // Numbers and characters

  testExpr("1_000", int(1000))
  testExpr("0xFFL", WholeNumber(BigInt(255), true, true))
  testExpr("0x1f", WholeNumber(BigInt(31), true, false))
  testExpr("5L", WholeNumber(BigInt(5), false, true))
  testExpr("-0.0", Prefix("-", DecimalNumber(BigDecimal(0), None)))
  testExpr("1.5f", DecimalNumber(BigDecimal("1.5"), Some(Precision.Single)))
  testExpr("1d", DecimalNumber(BigDecimal(1), Some(Precision.Double)))
  testExpr("1e9", DecimalNumber(BigDecimal("1e9"), None))
  testExpr("2.5E-3", DecimalNumber(BigDecimal("0.0025"), None))
  testExpr("'a'", Character('a'))
  testExpr("'😀'", Character("😀".codePointAt(0)))
  testExpr("'\\''", Character('\''))
  testExpr("\"\\n\\t\\\"\\\\\\u0041\"", characters("\n\t\"\\A"))

  // Control flow

  testExpr("if (a) b", If(a, b, None))
  testExpr("if (a) b else if (b) x else 1", If(a, b, Some(If(b, x, Some(int(1))))))
  testExpr("while (a) x -= 1", While(a, Assign(x, Some("-"), int(1))))
  testExpr(
    "for (a : xs if a < 1 if a > 0, b : a) yield b",
    For(List(ForSource(Pattern.Bind("a"), xs, List(Infix(a, "<", int(1)), Infix(a, ">", int(0)))), ForSource(Pattern.Bind("b"), a, Nil)), true, b)
  )
  testExpr("for ((a, _) : xs) {}", For(List(ForSource(Pattern.Tuple(List(Pattern.Bind("a"), Pattern.Wildcard())), xs, Nil)), false, Block(Nil)))
  testExpr("for (a : xs) {}", For(List(ForSource(Pattern.Bind("a"), xs, Nil)), false, Block(Nil)))
  testExpr(
    "x match {\n case a if a > 0 => a\n b\n case _ =>\n}",
    Match(
      x,
      List(
        MatchCase(Pattern.Bind("a"), Some(Infix(a, ">", int(0))), Block(List(a, b))),
        MatchCase(Pattern.Wildcard(), None, Block(Nil))
      )
    )
  )
  testExpr(
    "x match { case a if b => 1 case _ => 2 }",
    Match(x, List(MatchCase(Pattern.Bind("a"), Some(b), int(1)), MatchCase(Pattern.Wildcard(), None, int(2))))
  )

  testPattern("Nil", Pattern.Reference(List("Nil")))
  testPattern("Shape.Circle(_, r)", Pattern.Constructor(List("Shape", "Circle"), List(Pattern.Wildcard(), Pattern.Bind("r"))))
  testPattern("a :: b :: Nil", Pattern.Cons(Pattern.Bind("a"), Pattern.Cons(Pattern.Bind("b"), Pattern.Reference(List("Nil")))))
  testPattern("List(a, rest*)", Pattern.Constructor(List("List"), List(Pattern.Bind("a"), Pattern.Rest(Some("rest")))))
  testPattern("1 | -2", Pattern.Either(List(Pattern.Literal(int(1)), Pattern.Literal(int(-2)))))
  testPattern("(a, \"b\")", Pattern.Tuple(List(Pattern.Bind("a"), Pattern.Literal(characters("b")))))
  testPattern("a: User+", Pattern.Typed(Some("a"), Type.Optional(named("User"))))
  testPattern("a @ Some(_)", Pattern.Alias("a", Pattern.Constructor(List("Some"), List(Pattern.Wildcard()))))

  // Types

  testType("Int+", Type.Optional(named("Int")))
  testType("Int++", Type.Optional(Type.Optional(named("Int"))))
  testType("Map[String, a.B+]", named("Map", named("String"), Type.Optional(Type.Named(List("a", "B"), Nil))))
  testType("(A, B) => C", Type.Function(List(named("A"), named("B")), named("C")))
  testType("(A, B)", Type.Tuple(List(named("A"), named("B"))))
  testType("() => A", Type.Function(Nil, named("A")))
  testType("A+ => B => C+", Type.Function(List(Type.Optional(named("A"))), Type.Function(List(named("B")), Type.Optional(named("C")))))
  testType("(A => B)+", Type.Optional(Type.Function(List(named("A")), named("B"))))
  testType("A+=>B", Type.Function(List(Type.Optional(named("A"))), named("B")))

  testDefinition("mt x: Int+=1", Definition.Value(Set.empty, true, Pattern.Bind("x"), Some(Type.Optional(named("Int"))), int(1)))

  // Definitions

  testDefinition(
    "vl (a, (_, b)) = x",
    Definition.Value(
      Set.empty,
      false,
      Pattern.Tuple(List(Pattern.Bind("a"), Pattern.Tuple(List(Pattern.Wildcard(), Pattern.Bind("b"))))),
      None,
      x
    )
  )
  testDefinition(
    "private fn f[T: Ordered](a: T, b: Int = 1): T = a",
    Definition.Function(
      Set(Modifier.Private),
      "f",
      List(TypeParam("T", Variance.Exact, Some(named("Ordered")))),
      Some(List(param("a", named("T")), param("b", named("Int"), Some(int(1))))),
      named("T"),
      Some(a)
    )
  )
  testDefinition(
    "record Box[out T, in](value: T)",
    Definition.Record(
      Set.empty,
      "Box",
      List(TypeParam("T", Variance.Out, None), TypeParam("in", Variance.Exact, None)),
      List(param("value", named("T"))),
      Nil,
      Nil
    )
  )
  testDefinition(
    "class C(vl a: Int, b: Int) extends A, B[Int] {\n weak mt x: C+ = None\n object { vl y = 1 }\n}",
    Definition.Class(
      Set.empty,
      "C",
      Nil,
      List(param("a", named("Int"), field = Some(Field(false, false))), param("b", named("Int"))),
      List(named("A"), named("B", named("Int"))),
      List(
        Definition.Value(Set(Modifier.Weak), true, Pattern.Bind("x"), Some(Type.Optional(named("C"))), Name("None")),
        Definition.Companion(List(Definition.Value(Set.empty, false, Pattern.Bind("y"), None, int(1))))
      )
    )
  )
  testDefinition(
    "enum E {\n case A, B\n case C(a: Int)\n fn f(): Int = 1\n}",
    Definition.Enum(
      Set.empty,
      "E",
      Nil,
      Nil,
      List(
        Definition.EnumCase("A", None),
        Definition.EnumCase("B", None),
        Definition.EnumCase("C", Some(List(param("a", named("Int"))))),
        Definition.Function(Set.empty, "f", Nil, Some(Nil), named("Int"), Some(int(1)))
      )
    )
  )
  testDefinition(
    "vl P(a, b) = x\nvl a :: b = x\nvl X = 1",
    Definition.Value(Set.empty, false, Pattern.Constructor(List("P"), List(Pattern.Bind("a"), Pattern.Bind("b"))), None, x),
    Definition.Value(Set.empty, false, Pattern.Cons(Pattern.Bind("a"), Pattern.Bind("b")), None, x),
    Definition.Value(Set.empty, false, Pattern.Bind("X"), None, int(1))
  )
  testDefinition(
    "class C(mt a: Int, private vl b: Int)",
    Definition.Class(
      Set.empty,
      "C",
      Nil,
      List(
        param("a", named("Int"), field = Some(Field(true, false))),
        param("b", named("Int"), field = Some(Field(false, true)))
      ),
      Nil,
      Nil
    )
  )
  testDefinition(
    "class C {\n f(a)\n record P(a: Int)\n}",
    Definition.Class(
      Set.empty,
      "C",
      Nil,
      Nil,
      Nil,
      List(call(Name("f"), a), Definition.Record(Set.empty, "P", Nil, List(param("a", named("Int"))), Nil, Nil))
    )
  )
  testDefinition(
    "extension [T](a: List[T]) {}",
    Definition.Extension(List(TypeParam("T", Variance.Exact, None)), param("a", named("List", named("T"))), Nil, Nil)
  )
  testDefinition(
    "fn f(a: => Int, b: Int*): Int = a",
    Definition.Function(
      Set.empty,
      "f",
      Nil,
      Some(List(param("a", named("Int"), kind = ParamKind.OnDemand), param("b", named("Int"), kind = ParamKind.Repeated))),
      named("Int"),
      Some(a)
    )
  )
  test("operators with other parameter counts") {
    val source = "record V(x: Int) {\n vl y = 1\n fn -(): V = this\n fn []=(i: Int, value: Int): Unit = ()\n}"
    only(parsed(source).statements) match
      case Definition.Record(_, _, _, _, _, members, _) =>
        assertEquals(members.collect { case f: Definition.Function => f.name }, List("-", "[]="))
      case other => fail(s"unexpected tree: $other")
  }

  test("definable operators") {
    val operators = List("+", "-", "*", "/", "%", "==", "<", ">", "<=", ">=", "[]")
    val source = operators.map(o => s"fn $o(a: Int): Int = a").mkString("record V(x: Int) {\n", "\n", "\n}")
    only(parsed(source).statements) match
      case Definition.Record(_, _, _, _, _, members, _) =>
        assertEquals(members.collect { case f: Definition.Function => f.name }, operators)
      case other => fail(s"unexpected tree: $other")
  }

  test("imports") {
    assertEquals(
      parsed("import a.b.C\nimport a.*\nimport a.b.{C, D as E, F as _, *}\nimport a.b as c").statements,
      List(
        Import(List("a", "b"), List(ImportSelector.Named("C"))),
        Import(List("a"), List(ImportSelector.All())),
        Import(
          List("a", "b"),
          List(ImportSelector.Named("C"), ImportSelector.Renamed("D", "E"), ImportSelector.Hidden("F"), ImportSelector.All())
        ),
        Import(List("a"), List(ImportSelector.Renamed("b", "c")))
      )
    )
  }

  // Strings

  testExpr("\"\"", Text(Nil))
  testExpr("\"cost: \\$5\"", characters("cost: $5"))
  testExpr(
    "\"Hi $a.b ${f(\"}\") + 1}!\"",
    Text(
      List(
        TextPiece.Characters("Hi "),
        TextPiece.Value(a),
        TextPiece.Characters(".b "),
        TextPiece.Value(Infix(call(Name("f"), characters("}")), "+", int(1))),
        TextPiece.Characters("!")
      )
    )
  )
  testExpr("\"${xs.map { x => x }}\"", Text(List(TextPiece.Value(call(Select(xs, "map"), Lambda(List(LambdaParam(Some("x"), None)), Block(List(x))))))))
  testExpr("\"\"\"one line\"\"\"", characters("one line"))
  testExpr("\"\"\"\n    a\n\n      \"b\"\n    \"\"\"", characters("a\n\n  \"b\""))
  testExpr("\"\"\"\n    $a\n      b\"\"\"", Text(List(TextPiece.Value(a), TextPiece.Characters("\n  b"))))
  testExpr("\"\"\"\"a\"\"\"\"", characters("\"a\""))

  testExpr("\"\"\"C:\\new \\$a\\\"\"\"", characters("C:\\new $a\\"))

  // Positions

  test("nodes know where they are") {
    val source = "vl y = a + f(b)"
    only(parsed(source).statements) match
      case Definition.Value(_, _, _, _, sum @ Infix(_, _, call @ Call(_, List(arg)))) =>
        def text(node: Node) = source.substring(node.span.start, node.span.end)
        assertEquals(List(sum, call, arg).map(text), List("a + f(b)", "f(b)", "b"))
      case other => fail(s"unexpected tree: $other")
  }
  test("an error shows its line") {
    val source = "vl a = 1\n\tvl b = )\n"
    val error = Parser.parse(source).left.toOption.get
    assertEquals(error.render("x.jez", source), "x.jez:2:9: expected an expression, found ')'\n\tvl b = )\n\t       ^")
  }

  // What the decisions rule out

  testError("fn f(a«)»: Int = 1", "expected ':' and the type of 'a', found ')'")
  testError("fn f(«)» = 1", "'f' needs a result type, such as ': Unit'")
  testError("fn f(): Unit «{» }", "a function body needs '=' before it")
  testError("class A {\n fn «f»(): Int\n}", "'f' needs '=' and a body. Only traits can leave it out")
  testError("trait A {\n «vl» x = 1\n}", "a trait can't have stored fields")
  testError("record A(«vl» x: Int)", "record fields can always be read and never changed, so they don't take 'vl'")
  testError("class A extends B«(»1)", "only traits can be extended, and they take no arguments")
  testError("class A {\n object {}\n «object» {}\n}", "a type can have only one companion 'object'")
  testError("«object» {}", "an 'object' needs a name here, because it is not inside a type")
  testError("record A(x: Int) {\n fn «!=»(a: A): Bool = true\n}", "'!=' can't be defined, because it follows from '=='")
  testError("record A(x: Int) {\n fn «::»(a: A): A = a\n}", "'::' can't be defined")
  testError("«case» class A(x: Int)", "jez has no 'case class'. Use 'record'")
  testError("«val» x = 1", "jez has no 'val'. Use 'vl'")
  testBodyError("count«++»", "jez has no '++'. Use '+' to join and '+= 1' to count")
  testBodyError("for (i : Int «:» xs) {}", "a loop variable can't have a written type, because ':' means \"in\" here")
  testBodyError("a «1»", "expected the end of the line, found a number")
  testBodyError("«f(1)» = 2", "only a name, a field or an indexed element can be assigned to")
  testBodyError("vl y = «_»", "'_' has no expression around it here. Write a function such as 'x => x'")
  testBodyError("print(«\"»a)", "this string is never closed")
  testBodyError("\"«$»5\"", "'$' must be followed by a name or '{'. For a dollar sign, write '\\$'")
  testError("«/*» a /* b */", "this comment is never closed")

  testBodyError("f(a«,»)", "a comma after the last item needs a line break before the ')'")
  testBodyError("a = «1x»", "'1x' is not a number")
  testBodyError("1«_»", "a number can't end with '_'")
  testBodyError("\"«\\d»\"", "'\\d' has no meaning. For a backslash, write '\\\\'")
  testBodyError("\"«\\u»00g1\"", "'\\u' needs four hexadecimal digits after it")
  testBodyError("«'a»b'", "expected one character and a closing single quote. Strings use double quotes")
  testError("fn f(«a: Int*», b: Int): Int = 1", "only the last parameter can take any number of arguments")
  testError("record A(a: «=>» Int)", "a field can't be evaluated only when used")
  testError("class A(«private» a: Int)", "'private' needs a 'vl' or 'mt' after it. Unmarked parameters are private already")
  testError("record A(a: Int) {\n fn «[»]=(a: Int): Unit = a\n}", "'[]=' must have two parameters, the index and the new value")
  testError("record A(a: Int) {\n fn «+»(): A = a\n}", "'+' must have one parameter")
  testError("record A(a: Int) {\n «mt» b = 1\n}", "a record can't be changed, so it can't have a 'mt'")

  // Not decided, so not accepted

  private def testUndecided(marked: String, what: String)(using munit.Location): Unit =
    testError(marked, s"$what: not part of jez yet")
  private def testBodyUndecided(marked: String, what: String)(using munit.Location): Unit =
    testBodyError(marked, s"$what: not part of jez yet")

  testUndecided("fn f(a: Int)«(»b: Int): Int = 1", "a second list of parameters")
  testBodyUndecided("f { a } «{» b }", "a second block after a call")
  testBodyError("«`»a", "this name is never closed")
  testBodyError("`a«.»b`", "a name in backticks can only have letters, digits, '_', '-' and spaces")
  testBodyError("«`a `»", "a name can't be empty, and can't start or end with a space")
  testError("enum E(a: Int) { «case A» }", "'A' needs a value for 'a', as in 'case A extends E(a)'")
  testError("enum E(a: Int) { case A extends E(1, «2») }", "'E' has 1 shared field")
  testError("enum E(a: Int) { case A extends E(«b = 2») }", "'E' has no shared field 'b'")
  testError("enum E(a: Int) { case A extends E(1, «a = 2») }", "'a' has two values")
  testError("enum E(a: Int) { case A extends E(«a + 1») }", "'a' needs itself here")
  testError("enum E(a: Int) { case A extends «F(1)» }", "a case can only extend its own enum, 'E'")
  testError("enum E { case A extends «E(1)» }", "'E' has no fields for its cases. Write them after its name, as in 'enum E(size: Int)'")
  testError("enum E(a: Int) { case A, «B extends E(1)» }", "a 'case' with fields or 'extends' needs its own line and its own 'case'")
  testError("enum E { case A«[»T](x: T) }", "a 'case' can't have type parameters of its own. Give them to the enum, or use a trait and a record for each case")
  testUndecided("record A(«private» a: Int)", "'private' on a record field")
  testUndecided("record A(a: Int) {\n «record» B(b: Int)\n}", "'record' in a record")

  test("numbers and names") {
    def problem(source: String) = Parser.parse(s"vl x = $source").left.toOption.map(_.message)
    for right <- List("1_000_000", "0xFF_FF", "1_0.2_5e1_0", "0", "zażółć", "名前", "x٣", "`a-b`") do assertEquals(problem(right), None, right)
    for wrong <- List("1__000", "0xF__F", "1.0__1") do assertEquals(problem(wrong), Some("a number can only have one '_' between two digits"), wrong)
    for wrong <- List("1_", "0x1_") do assertEquals(problem(wrong), Some("a number can't end with '_'"), wrong)
    // Digits of other scripts could look like others, so they only stand in names.
    for wrong <- List("٣", "１２", "1٣") do assert(problem(wrong).exists(_.startsWith("unexpected character")), problem(wrong))
    assertEquals(problem("cafe\u0301"), Some("a name can't have a mark that belongs to the letter before it (U+0301). Write both as one character, such as 'é'"))
    assertEquals(problem("\"cafe\u0301\""), None)
  }
