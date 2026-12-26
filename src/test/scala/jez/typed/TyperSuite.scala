package jez.typed

import jez.syntax.Parser

/** Checks the errors. `ProgramSuite` covers programs without any. */
class TyperSuite extends munit.FunSuite:

  /** The error must start at the `«` in the source. */
  private def testError(marked: String, message: String)(using munit.Location): Unit =
    test(s"error: $marked") {
      val source = marked.replace("«", "")
      val errors = Parser.parse(source).left.map(List(_)).flatMap(Typer.check).left.getOrElse(Nil)
      assertEquals(errors.map(e => e.span.start -> e.message), List(marked.indexOf('«') -> message))
    }

  /** The code becomes the body of `main`, next to a few functions to call. */
  private def testBodyError(marked: String, message: String)(using munit.Location): Unit =
    testError(
      s"""fn main(): Unit = {
         |  $marked
         |}
         |fn one(a: Int): Int = a
         |fn two(a: Int, b: Int = 0): Int = a
         |fn seven: Int = 7
         |fn wide(n: Long): Long = n
         |""".stripMargin,
      message
    )

  private val twoTypes = "Convert one of them, for example with '.toDouble'"

  // Priority queues
  testBodyError("vl x = «MtPriorityQueue[Int => Int]()", "Int => Int doesn't extend Ordered[Int => Int]. Add a function that gives what to sort by")
  testBodyError("vl x = «MtPriorityQueue[Int](n => one(_))", "'MtPriorityQueue' doesn't work here, because Int => Int doesn't extend Ordered[Int => Int]")
  testBodyError("vl x = MtPriorityQueue(«_.size)", "can't tell the type of this parameter. Write it, as in '(x: Int) => ...'")
  testBodyError("vl x = MtPriorityQueue[Int](); print(«x.indexOf(1))", "MtPriorityQueue[Int] has no member 'indexOf'")

  // Names
  testBodyError("«x", "'x' is not defined")
  testBodyError("«x()", "'x' is not defined")
  testBodyError("vl x = «y; vl y = 1", "'y' is used before it is defined")
  testBodyError("vl x = 1; { vl y = «x; vl x = 2 }", "'x' is used before it is defined")
  testBodyError("vl x = «x", "'x' is used before it is defined")
  testBodyError("vl x = 1; «vl x = 2", "'x' is defined twice in this block")
  testBodyError("{ vl x = 1 }; «x", "'x' is not defined")
  testBodyError("vl m = Map(1 -> 2); «m.updated(2, 3); vl n = m", "'updated' gives a new Map and leaves this one as it is, but nothing uses the result")
  testBodyError("vl s = MtSet(1); for (i : 1 to 3) «s.append(i)", "'append' gives a new MtSet and leaves this one as it is, but nothing uses the result")
  testBodyError("vl v = Vector(1); if (v.isEmpty) «v.append(2)", "'append' gives a new Vector and leaves this one as it is, but nothing uses the result")
  testBodyError("vl t = \"a\"; «t.replace(\"a\", \"b\"); vl u = t", "'replace' gives a new String and leaves this one as it is, but nothing uses the result")
  testBodyError("«one", "'one' is a function. Call it with parentheses")
  testBodyError("«seven()", "'seven' is called without parentheses")
  testBodyError("vl x = 1; «x()", "'x' is a value, not a function")
  testError("fn main(): Unit = ()\nfn f(): Int = 1\n«fn f(a: Int): Int = 1", "'f' is defined twice")
  testError("fn main(): Unit = ()\nfn f(a: Int, «a: Int): Int = 1", "the parameter 'a' is defined twice")
  testError("fn main(): Unit = ()\nfn f(a: «Itn): Int = 1", "there is no type 'Itn'")
  testError("fn main(): Unit = ()\nfn f(a: «Boolean): Int = 1", "there is no type 'Boolean', but 'Bool' for true and false")
  testError("fn main(): Unit = ()\nfn f(a: Int, b: Int = «a): Int = 1", "'a' is not defined")

  // Calls
  testBodyError("«one()", "this call of 'one' needs a value for 'a'")
  testBodyError("one(1, «2)", "'one' takes 1 argument, not 2")
  testBodyError("one(«c = 1)", "'one' has no parameter 'c'")
  testBodyError("two(1, «a = 2)", "the parameter 'a' is given twice")
  testBodyError("two(b = 1, «2)", "an argument without a name can't follow one with a name")
  testBodyError("one(«true)", "expected Int, found Bool")
  testBodyError("«print(1, 2)", "'print' takes one value")
  testBodyError("«printch()", "'printch' takes one value")
  testBodyError("print(«())", "this has no value to print")

  // Arrays, strings and loops
  testBodyError("vl x = «Array", "'Array' is a type. Create a value with parentheses")
  testBodyError("vl x = «Array()", "can't tell which type 'T' stands for here. Write the type of the value")
  testBodyError("vl x = «Array(1, true)", "the elements of this collection have different types, Int and Bool")
  testBodyError("vl x: Array[Int] = Array(1, «true)", "expected Int, found Bool")
  testBodyError("vl x = «Array.of(1)", "'Array' has no 'of'")
  testBodyError("vl x = Array.fill(«1.5, 0)", "expected Int, found Double. Convert it with '.toInt'")
  testBodyError("vl x = «Array.fill(3)", "this call of 'fill' needs a value for 'value'")
  testBodyError("vl x = Array(1); x[«true]", "expected Int, found Bool")
  testBodyError("vl x = Array(1); x[0] = «true", "expected Int, found Bool")
  testBodyError("vl x = Array(1); «x.size()", "'size' is called without parentheses")
  testBodyError("vl x = Array(1); «x.length", "Array[Int] has no member 'length'")
  testBodyError("vl x = \"a\"; «x[0] = 'b'", "the characters of a String can't be changed")
  testBodyError(
    "vl x = «\"a\" + 1",
    "'+' joins a String only with another String, but has String and Int. Write the value inside the string, as in \"Total: $n\""
  )
  testBodyError("vl x = «\"a\" * 2", "'*' doesn't work on String")
  testBodyError("vl x = («(a: Int) => a).toString", "a function can't be printed")
  testBodyError("for (i : «5) print(i)", "'for' can't go through Int")
  testBodyError("for (i : «0.5 to 2) print(i)", "'to' doesn't work on Double")
  testBodyError("vl n = 1L; for (i : «0.toInt to n) print(i)", s"'to' needs the same type on both sides, but has Int and Long. ${twoTypes.replace("Double", "Long")}")
  testBodyError("for (i : 0 to 5 if «i) print(i)", "expected Bool, found Int")
  testBodyError("for (i : 0 to 5) «i = 1", "'i' can't be changed. Only an 'mt' can")
  testError("«record Array(x: Int)\nfn main(): Unit = ()", "'Array' is already a type of jez")

  // Types
  testBodyError("vl x: Int = «true", "expected Int, found Bool")
  testBodyError("vl x = 1; vl y: Double = «x", "expected Double, found Int. Convert it with '.toDouble'")
  testBodyError("vl x: Int = «2.5", "expected Int, found Double. Convert it with '.toInt'")
  testBodyError("vl x: Double = «5L", "expected Double, found Long. Convert it with '.toDouble'")
  testBodyError("vl x: Int = «if (true) 1", "expected Int, found Unit. An 'if' without 'else' has no value")
  testBodyError("vl x: Int = «{ vl y = 1 }", "expected Int, but this block doesn't end with a value")
  testBodyError("vl x: Int = if (true) 1 else «false", "expected Int, found Bool")
  testBodyError("vl x = «if (true) 1 else false", "the branches of this 'if' have different types, Int and Bool")
  testBodyError("if («1) ()", "expected Bool, found Int")
  testBodyError("while («1) ()", "expected Bool, found Int")
  testBodyError("vl x = 1; «x + 2.5", s"'+' needs the same type on both sides, but has Int and Double. $twoTypes")
  testBodyError("«wide(1) == one(1)", s"'==' needs the same type on both sides, but has Long and Int. ${twoTypes.replace("Double", "Long")}")
  testBodyError("«true + 1", "'+' doesn't work on Bool")
  testBodyError("«true < false", "'<' doesn't work on Bool")
  testBodyError("«1.5 & 1", "'&' doesn't work on Double")
  testBodyError("«~1.5", "'~' doesn't work on Double")
  testBodyError("«-true", "'-' doesn't work on Bool")
  testBodyError("!«1", "expected Bool, found Int")
  testBodyError("1 < 2 && «3", "expected Bool, found Int")
  testBodyError("vl x = 1; «x.size", "Int has no member 'size'")
  testBodyError("vl x = 1; «x.toLong()", "'toLong' is called without parentheses")

  // Written numbers
  testBodyError("vl x = «3000000000", "this number doesn't fit in Int. Write an 'L' after it to make it a Long")
  testBodyError("vl x = «9223372036854775808L", "this number doesn't fit in Long. It fits in ULong")
  testBodyError("vl x = «0x1FFFFFFFF", "this number doesn't fit in Int. Write an 'L' after it to make it a Long")
  testBodyError("vl x = «1e999", "this number is too large for Double")
  testBodyError("vl x: Float = «1e-60", "this number is too close to 0 for Float")

  // Assignment
  testBodyError("vl x = 1; «x = 2", "'x' can't be changed. Only an 'mt' can")
  testBodyError("vl x = 1; «x += 2", "'x' can't be changed. Only an 'mt' can")
  testBodyError("mt x = 1; x = «true", "expected Int, found Bool")
  testBodyError("mt x = 1; «x += 2.5", s"'+' needs the same type on both sides, but has Int and Double. $twoTypes")
  testBodyError("«one = 2", "'one' is a function, so it can't be assigned to")
  testError("fn main(): Unit = ()\nfn f(a: Int): Unit = «a = 2", "'a' can't be changed. Only an 'mt' can")

  // The start of the program
  testError("«fn f(): Unit = ()", "the program needs a 'fn main(): Unit' to start from")
  testError("«fn main: Unit = ()", "'main' needs parentheses: 'fn main(): Unit'")
  testError("«fn main(a: Int): Unit = ()", "'main' can only have one parameter, an 'Array[String]' with the arguments of the program")

  // Functions inside functions
  testBodyError("mt n = 0; fn f(): Unit = «n += 1", "a function can't change 'n', because it is defined outside it")
  testBodyError("«f(); fn f(): Int = 1", "'f' is used before it is defined")
  testBodyError("fn f(): Int = «n; vl n = 1", "'n' is used before it is defined")
  testBodyError("fn f(): Int = 1; «fn f(): Int = 2", "'f' is defined twice in this block")
  testBodyError("vl f = 1; «fn f(): Int = 2", "'f' is defined twice in this block")
  testBodyError("fn f(): Int = 1; «f = 2", "'f' is a function, so it can't be assigned to")
  testBodyError("fn f[T](x: T): T = «1", "expected T, found Int")
  testBodyError("fn f(): Int+ = None; fn g(): Int = «f()?; g()", "'?' can end this function with None, but its result type is Int. It could be Int+")
  testError("fn main(): Unit = ()\nfn f(): Unit = { fn «+(x: Int): Int = x }", "an operator must be defined inside a type or an extension")

  // Parameters with '*' and '=>'
  testBodyError("fn f(xs: Int*): Int = 1; f(1, «true)", "expected Int, found Bool")
  testBodyError("fn f(xs: Int*): Int = 1; f(«3*)", "only a collection can be passed with '*', and Int isn't one")
  testBodyError("fn f(xs: Int*): Int = 1; f(«List(true)*)", "expected elements of the type Int, found Bool")
  testBodyError("one(«List(1)*)", "only a parameter with '*' takes an argument with '*'")
  testBodyError("fn f(x: Int, xs: Int*): Int = 1; «f()", "this call of 'f' needs a value for 'x'")
  testBodyError("fn f(x: => Int): Int = { «x = 1; x }", "'x' can't be changed. Only an 'mt' can")
  testBodyError("mt n = 0; fn f(x: => Unit): Unit = x; f { «n = 1 }", "a function can't change 'n', because it is defined outside it")
  testError("fn main(): Unit = ()\nclass C(«x: => Int)", "a class parameter can't be evaluated only when used")
  testError("fn main(): Unit = ()\ntrait V { fn f(xs: Int*): Int }\nrecord W() extends V { «fn f(xs: Vector[Int]): Int = 1 }", "'f' doesn't fit 'V', which has 'fn f(xs: Int*): Int'")
  testError("fn main(): Unit = ()\ntrait V { fn f(x: => Int): Int }\nrecord W() extends V { «fn f(x: Int): Int = 1 }", "'f' doesn't fit 'V', which has 'fn f(x: => Int): Int'")

  // 'main' and the values of an enum
  testError("fn main(): «Int = 1", "'main' must have the result type 'Unit' or a 'Result[Unit, ...]'")
  testError("fn main(): «Result[Unit, Int => Int] = Ok(())", "'main' can't end with Int => Int, because it can't be printed")
  testError("enum E { case A; case B(n: Int) }\nfn main(): Unit = print(«E.values)", "'E' has no 'values', because 'B' has fields")

  /** The code becomes the body of `main`, next to a few types. */
  private def testDataError(marked: String, message: String)(using munit.Location): Unit =
    testError(
      s"""fn main(): Unit = {
         |  $marked
         |}
         |record Point(x: Double, y: Double = 0) {
         |  fn +(other: Point): Point = other
         |  fn half: Point = this
         |  fn dot(other: Point): Double = 1
         |  private fn secret(): Int = 1
         |  object { fn origin(): Point = Point(0) }
         |}
         |enum Shape { case Circle(center: Point, r: Double); case Rect(w: Double, h: Double); case Empty }
         |enum Color { case Red, Green }
         |enum Opt[T] { case Some(value: T); case None }
         |record Pair[A, B](first: A, second: B)
         |fn same[T](a: T, b: T): T = a
         |fn shape(): Shape = Shape.Empty
         |fn some(): Opt[Color] = Opt.None
         |""".stripMargin,
      message
    )

  // Records and enums
  testDataError("«Point()", "this call of 'Point' needs a value for 'x'")
  testDataError("Point(«true)", "expected Double, found Bool")
  testDataError("Point(1, 2, «3)", "'Point' takes 2 arguments, not 3")
  testDataError("vl p = «Point", "'Point' is a type. Create a value with parentheses")
  testDataError("vl p = «Shape", "'Shape' is a type, not a value")
  testDataError("vl p = «Shape.Circle", "'Circle' is a case with fields. Create a value with parentheses")
  testDataError("«Color.Red()", "'Red' is called without parentheses")
  testDataError("«Color.Blue", "'Color' has no 'Blue'")
  testDataError("«Point.middle()", "'Point' has no 'middle'")
  testDataError("«Red", "'Red' needs the name of its enum here. Write 'Color.Red'")
  testDataError("vl x = «None", "'None' needs the name of its enum here. Write 'Opt.None'")
  testDataError("print(«Some(1))", "'Some' needs the name of its enum here. Write 'Opt.Some'")
  testDataError("vl x: Opt[Int] = Some(«true)", "expected Int, found Bool")
  testDataError("vl x: Opt[Int] = «Some", "'Some' is a case with fields. Create a value with parentheses")
  testDataError("vl x: Color = «Empty", "'Empty' needs the name of its enum here. Write 'Shape.Empty'")
  testDataError("vl None = 1; vl x: Opt[Int] = «None", "expected Opt[Int], found Int")
  testDataError("«wrong(Red, None)", "'wrong' is not defined")
  testDataError("vl x: «Wrong = None", "there is no type 'Wrong'")
  testDataError("«Point(1).z", "Point has no member 'z'")
  testDataError("«Point(1).half()", "'half' is called without parentheses")
  testDataError("«Point(1).dot", "'dot' is a function. Call it with parentheses")
  testDataError("«Point(1).secret()", "'secret' is private")
  testDataError("mt p = Point(1); «p.x = 2", "'x' can't be changed, because it is a field of a record. Use 'copy'")
  testDataError("Point(1).copy(«z = 2)", "'copy' has no parameter 'z'")
  testDataError("«Point(1) - Point(2)", "'-' doesn't work on Point")
  testDataError("«-Point(1)", "'-' doesn't work on Point")
  testDataError("«Point(1) < Point(2)", "'<' doesn't work on Point")
  testDataError("«Point(1) dot Point(2)", "'dot' needs a dot and parentheses, because it is not marked 'infix'")
  testDataError("Point(1) + «2", "expected Point, found Int")
  testDataError("«Point(1) == Color.Red", "'==' needs the same type on both sides, but has Point and Color")
  testDataError("«Point(1)[0]", "'[]' doesn't work on Point")
  testDataError("«this", "'this' can only be used in a method")
  testError("fn main(): Unit = ()\nrecord P(x: Int) {}\n«record P(y: Int) {}", "'P' is defined twice")
  testError("fn main(): Unit = ()\n«record Int(x: Double)", "'Int' is already a type of jez")
  testError("fn main(): Unit = ()\nrecord P(x: Int)\n«fn P(): Int = 1", "'P' is defined twice")
  testError("fn main(): Unit = ()\nrecord P(x: Int) { «fn x: Int = 1 }", "'x' is defined twice")
  testError("fn main(): Unit = ()\nenum E { case A; «case A }", "the case 'A' is defined twice")
  testError("fn main(): Unit = ()\nrecord P(x: Int) { «fn ==(other: Int): Bool = true }", "'==' must take one P and return Bool")
  testError("fn main(): Unit = ()\nrecord P(x: Int) extends «Q", "there is no type 'Q'")
  testError("fn main(): Unit = ()\nrecord P(x: Int) { object { fn f(): Int = «x } }", "'x' is not defined")

  // Matching
  testDataError("«shape() match { case Shape.Empty => 1 }", "this 'match' has no case for Shape.Circle(_, _)")
  testDataError(
    "«shape() match { case Shape.Circle(Point(0, _), _) => 1; case Shape.Rect(_, _) => 2; case Shape.Empty => 3 }",
    "this 'match' has no case for Shape.Circle(Point(_, _), _)"
  )
  testDataError("«some() match { case Opt.None => 1; case Opt.Some(Color.Red) => 2 }", "this 'match' has no case for Opt.Some(Color.Green)")
  testDataError("«some() match { case Opt.None => 1; case Opt.Some(c) if c == Color.Red => 2 }", "this 'match' has no case for Opt.Some(_)")
  testDataError("«true match { case true => 1 }", "this 'match' has no case for false")
  testDataError("«5 match { case 1 => 1; case 5 => 2 }", "this 'match' doesn't cover every value. Add a 'case _'")
  private val unreachable = "this case can never be reached, because the ones above it cover everything it does"

  // Collections of all lengths
  testDataError("«Vector(1) match { case Vector() => 1 }", "this 'match' has no case for Vector(_, _*)")
  testDataError("«Vector(1) match { case Vector() => 1; case Vector(_) => 2 }", "this 'match' has no case for Vector(_, _, _*)")
  testDataError("«Vector(1) match { case Vector(a, _*) => a }", "this 'match' has no case for Vector()")
  testDataError("«Vector(true) match { case Vector() => 1; case Vector(true, _*) => 2 }", "this 'match' has no case for Vector(false)")
  testDataError("«Vector(1) match { case Vector() => 1; case Vector(x, _*) if x > 1 => 2 }", "this 'match' has no case for Vector(_, _*)")
  testDataError("«Array(1) match { case Array() => 1; case Array(_, _, _*) => 2 }", "this 'match' has no case for Array(_)")
  testDataError("«List(1) match { case List() => 1; case List(_, _, _*) => 2 }", "this 'match' has no case for _ :: Nil")
  testDataError("«(Vector(1), true) match { case (Vector(), _) => 1; case (Vector(_, _*), true) => 2 }", "this 'match' has no case for (Vector(_), false)")
  testDataError("Vector(1) match { case Vector(_, _*) => 1; case «Vector(_, _) => 2; case _ => 3 }", unreachable)
  testDataError("Vector(1) match { case Vector() => 1; case Vector(_, _*) => 2; case «_ => 3 }", unreachable)
  testDataError("Array(1) match { case Array(_*) => 1; case «Array(1) => 2 }", unreachable)

  testDataError("5 match { case _ => 1; case «1 => 2 }", unreachable)
  testDataError("5 match { case 1 | 2 => 1; case «2 => 2; case _ => 3 }", unreachable)
  testDataError("some() match { case Opt.None => 1; case Opt.Some(Color.Red | Color.Green) => 2; case «_ => 3 }", unreachable)
  testDataError("shape() match { case Shape.Rect(_, _) => 1; case «Shape.Rect(1, _) => 2; case _ => 3 }", unreachable)
  testDataError("shape() match { case «Red => 1; case _ => 2 }", "'Shape' has no case 'Red'")
  testDataError("5 match { case «Red => 1; case _ => 2 }", "'Red' needs the name of its enum here. Write 'Color.Red'")
  testDataError("«wrong() match { case Red => 1; case Some(None) => 2 }", "'wrong' is not defined")
  testDataError("shape() match { case «Circle(_) => 1; case _ => 2 }", "'Circle' has 2 fields, but this pattern has 1")
  testDataError("«shape() match { case Circle(_, _) => 1; case Empty => 2 }", "this 'match' has no case for Shape.Rect(_, _)")
  testDataError("shape() match { case «Shape.Circle(_) => 1; case _ => 2 }", "'Shape.Circle' has 2 fields, but this pattern has 1")
  testDataError("shape() match { case «Shape.Circle => 1; case _ => 2 }", "'Shape.Circle' has fields, so its pattern needs parentheses")
  testDataError("shape() match { case «Shape.Empty() => 1; case _ => 2 }", "'Shape.Empty' has no fields, so its pattern has no parentheses")
  testDataError("shape() match { case «Color.Red => 1; case _ => 2 }", "this pattern fits Color, but the value is Shape")
  testDataError("shape() match { case «5 => 1; case _ => 2 }", "this pattern fits Int, but the value is Shape")
  testDataError("shape() match { case Shape.Rect(a, «a) => 1; case _ => 2 }", "'a' is defined twice in this pattern")
  testDataError("some() match { case «Opt.Some(x) | Opt.None => 1 }", "a pattern with '|' can't give names to values")
  testDataError("vl x = «shape() match { case Shape.Empty => 1; case _ => true }", "the cases of this 'match' have different types, Int and Bool")
  testDataError("vl x: Int = shape() match { case Shape.Empty => 1; case _ => «true }", "expected Int, found Bool")
  testDataError("vl «Shape.Rect(w, h) = shape()", "this pattern doesn't fit every value. Use 'match'")
  testDataError("shape() match { case «(a, b) => 1; case _ => 2 }", "this pattern fits (_, _), but the value is Shape")

  // Generics
  testDataError("vl x = «Opt.None", "can't tell which type 'T' stands for here. Write the type of the value")
  testDataError("same(«1, true)", "expected Bool, found Int")
  testDataError("same(Color.Red, «1)", "expected Color, found Int")
  testDataError("«same[Int, Int](1, 2)", "'same' takes 1 type argument, not 2")
  testDataError("vl x: Pair[Int, Int] = Pair(1, «true)", "expected Int, found Bool")
  testDataError("vl y = Pair(1, true); vl x: Pair[Int, Int] = «y", "expected Pair[Int, Int], found Pair[Int, Bool]")
  testDataError("vl x: «Pair[Int] = Pair(1, 2)", "'Pair' takes 2 type arguments, not 1")
  testDataError("vl x: Opt[Int] = Opt.Some(«2.5)", "expected Int, found Double. Convert it with '.toInt'")
  testError("fn main(): Unit = ()\nfn f[T](a: T): T = «1", "expected T, found Int")
  testError("fn main(): Unit = ()\nfn f[T](a: T): T = «a + a", "'+' doesn't work on T")
  testError("fn main(): Unit = ()\nfn f[T, «T](a: T): T = a", "the type parameter 'T' is defined twice")
  testError("fn main[«T](): Unit = ()", "'main' can't have type parameters")

  // Variance
  private val out = "'T' is marked 'out', so it can only be the type of what comes out"
  private val in = "'T' is marked 'in', so it can only be the type of what goes in"
  testError("fn main(): Unit = ()\nrecord B[out T](v: T) { fn or(other: «T): T = v }", out)
  testError("fn main(): Unit = ()\nrecord B[in T](v: «T)", in)
  testError("fn main(): Unit = ()\nrecord C[T](v: T)\nrecord B[out T](v: C[«T])", out)
  testError("fn main(): Unit = ()\nrecord B[in T]() { fn f(v: T): Int = 1; fn g(): «T = g() }", in)

  // Function values
  testDataError("vl f = «x => x", "can't tell the type of 'x'. Write it, as in '(x: Int) => ...'")
  testDataError("vl f: Int => Int = «(a, b) => a", "expected a function with 1 parameter, but this one has 2")
  testDataError("vl f: Int => Int = «(x: Double) => 1", "expected Int => Int, found Double => Int")
  testDataError("vl f: Int => Int = x => «true", "expected Int, found Bool")
  testDataError("vl f = (x: Int) => x; «f(1, 2)", "this function takes 1 argument, not 2")
  testDataError("vl f = (x: Int) => x; f(«x = 1)", "the arguments of a function value have no names")
  testDataError("vl f = (x: Int, «x: Int) => x", "the parameter 'x' is defined twice")
  testDataError("«same", "'same' is a function. Call it with parentheses")
  testDataError("vl f = «same", "can't tell which type 'T' stands for here. Write the type of the value")
  testDataError("vl f = () => 1; print(«f)", "a function can't be printed")
  testDataError("vl f = () => 1; print(«Pair(f, 1))", "a function can't be printed")
  testDataError("vl f = () => 1; print(«f == f)", "functions can't be compared")

  testDataError("mt n = 0; vl f = () => «n += 1", "a function can't change 'n', because it is defined outside it")
  testDataError("vl f = (x: Int) => { mt n = x; vl g = () => «n = 1; n }", "a function can't change 'n', because it is defined outside it")

  // Classes and traits
  private val named = "trait Named { fn id: Int }\ntrait Loud { fn hi(n: Int): Int = n }\nclass User(vl id: Int, age: Int, mt level: Int, private mt pin: Int = 0) extends Named, Loud"

  /** The code becomes the body of `main`, next to a class with two traits. */
  private def testObjectError(marked: String, message: String)(using munit.Location): Unit =
    testError(s"fn main(): Unit = {\n$marked\n}\nfn need[T: Loud](x: T): Int = x.hi(1)\nclass Other\nrecord Box[out T](value: T)\nfn boxed(b: Box[Named]): Int = 1\n$named", message)

  testObjectError("vl u = User(1, 2, 3); u.level = 5; «u.id = 5", "'id' can't be changed. Only an 'mt' can")
  testObjectError("vl u = User(1, 2, 3); u.level = «true", "expected Int, found Bool")
  testObjectError("print(«User(1, 2, 3).age)", "'age' can only be used inside 'User', because it isn't marked 'vl' or 'mt'")
  testObjectError("print(«User(1, 2, 3).pin)", "'pin' is private")
  testObjectError("vl n: Named = User(1, 2, 3); «n.level", "Named has no member 'level'")
  testObjectError("vl n: Named = «Other()", "expected Named, found Other")
  testObjectError("vl n: Named = User(1, 2, 3); vl u: User = «n", "expected User, found Named")
  testObjectError("«Named()", "'Named' is a type, not a value")
  testObjectError("«need(5)", "Int doesn't extend Loud, which 'T' requires")
  testObjectError("«User(1, 2, 3) == Other()", "'==' needs the same type on both sides, but has User and Other")
  testObjectError("vl n: Named = User(1, 2, 3); «n match { case u: User => 1 }", "this 'match' doesn't cover every value. Add a 'case _'")
  testObjectError("vl n: Named = User(1, 2, 3); n match { case o: «Other => 1; case _ => 2 }", "this pattern fits Other, but the value is Named")
  testObjectError("vl n: Named = User(1, 2, 3); n match { case u: User => 1; case «u: User => 1; case _ => 2 }", unreachable)
  testObjectError("Other() match { case «Other() => 1; case _ => 2 }", "'Other' can't be taken apart, because it isn't a record or a case. Write 'case x: Other'")
  testObjectError("vl o = Other(); «o[0] = 1", "'[]=' doesn't work on Other")

  private def testDefinitionError(marked: String, message: String)(using munit.Location): Unit =
    testError(s"fn main(): Unit = ()\ntrait A { fn f(x: Int): Int = x }\ntrait B { fn f(x: Int): Int = 1 }\ntrait C { fn g: Double }\n$marked", message)

  testDefinitionError("«class X extends A, B", "'A' and 'B' both define 'f', so 'X' needs its own")
  testDefinitionError("«class X extends C", "'X' has to define 'fn g: Double'")
  testDefinitionError("«class X(g: Double) extends C", "'X' has to define 'fn g: Double'")
  testDefinitionError("«class X(vl g: Int) extends C", "'g' doesn't fit 'C', which has 'fn g: Double'")
  testDefinitionError("class X extends A { «fn f(x: Int): Int = 1 }", "'f' replaces the one of 'A', so it needs 'override'")
  testDefinitionError("class X extends A { «override fn f(x: Double): Int = 1 }", "'f' doesn't fit 'A', which has 'fn f(x: Int): Int'")
  testDefinitionError("class X { «override fn f(x: Int): Int = 1 }", "there is nothing to override")
  testDefinitionError("class X extends C { «private fn g: Double = 1 }", "'g' can't be private, because 'C' has it")
  testDefinitionError("class X\nclass Y extends «X", "'X' is not a trait")
  testDefinitionError("class X(a: Int) { «vl a = 1 }", "'a' is defined twice")
  testDefinitionError("class X { vl a = «b; vl b = 1 }", "'b' is used before it is defined")
  testDefinitionError("class X { «f(); vl b = 1; fn f(): Int = b }", "'f' can't be used before every field has a value")
  testDefinitionError("class X { vl a = «this }", "'this' can't be used before every field has a value")
  testDefinitionError("class X { mt a = 1; vl f = () => «a }", "'a' can change, so a function can't use it before every field has a value")
  testDefinitionError("class X { «weak mt a = 1 }", "a 'weak' field needs an optional type, because the object can be gone. Use Int+")
  testDefinitionError("class X { «weak mt a: Int+ = None }", "a 'weak' field needs an object of a class, but Int isn't one")
  testDefinitionError("class X { vl a = Y().b }\nclass Y { vl b = «X().a }", "the type of 'a' depends on itself here. Write it after the name")
  testDefinitionError("class X extends A, B { override fn f(x: Int): Int = «super.f(x) }", "several traits have a finished 'f'. Write 'super[A].f' or 'super[B].f'")
  testDefinitionError("class X extends C { fn g: Double = «super.g }", "no trait of 'X' has a finished 'g'")
  testDefinitionError("class X extends A { fn g: Int = «super[B].f(1) }", "'X' doesn't extend 'B' directly")
  testDefinitionError("fn h(): Int = «super.f(1)", "'super' can only be used in a method")
  testDefinitionError("class X[out T](mt x: «T)", out)
  testDefinitionError("trait X[out T] { fn f(g: T => Int): Int; fn h(x: «T): Int }", out)

  // 'between'
  testBodyError("vl x = 1; vl b = «x between 1.5 and 2", "'between' needs the same type on both sides, but has Int and Double. Convert one of them, for example with '.toDouble'")
  testBodyError("vl b = «true between 1 and 2", "'between' doesn't work on Bool")
  testBodyError("vl b = 1 between «y and 2", "'y' is not defined")

  // Datasets
  private def testRowsError(marked: String, message: String)(using munit.Location): Unit =
    testError(s"record P(name: String, age: Int, tags: List[Int])\nrecord Q(name: String)\nfn main(): Unit = {\nvl ds = Dataset(P(\"a\", 1, Nil))\n$marked\n}", message)

  testRowsError("ds.filter(«agee > 1)", "'agee' is not defined")
  testRowsError("ds.filter(«age)", "expected Bool, found Int")
  testRowsError("ds.filter(«_.age)", "expected Bool, found Int")
  testRowsError("mt n = 0; ds.map { «n = age; age }", "a function can't change 'n', because it is defined outside it")
  testRowsError("«ds.filter(age > 1, age < 2)", "'filter' takes 1 argument, not 2")
  testRowsError("«ds.filter", "'filter' is a function. Call it with parentheses")
  testRowsError("«ds.zip(ds)", "Dataset[P] has no member 'zip'")
  testRowsError("ds.sorted(«tags)", "List[Int] doesn't extend Ordered[List[Int]]")
  testRowsError("ds.groupBy(name).agg(«age)", "a group has many values of 'age'. Use a function such as 'max(age)', or put 'age' in 'groupBy'")
  testRowsError("ds.groupBy(name).agg(name, «sum(name))", "'sum' doesn't work here, because String is not a number")
  testRowsError("ds.groupBy(name).agg(«max(tags))", "'max' doesn't work here, because List[Int] doesn't extend Ordered[List[Int]]")
  testRowsError("ds.groupBy(name).agg(«max())", "'max' takes 1 argument, not 0")
  testRowsError("ds.groupBy(name).agg(«rank())", "'rank' needs a window, so it can't be used in 'agg'")
  testRowsError("«ds.toMap", "'toMap' doesn't work here, because P is not a pair")
  testRowsError("ds.map(«max(age))", "'max' needs a window here, as in 'max(...).over(Window.partitionBy(...))'")
  testRowsError("ds.map(«rowNumber().over(Window.partitionBy(name)))", "'rowNumber' needs a window with 'orderBy'")
  testRowsError("ds.map(rowNumber().over(«5))", "'over' needs a window, such as 'Window.partitionBy(...).orderBy(...)'")
  testRowsError("vl w = Window.partitionBy(name); print(«w)", "'w' is a window, which can only be used in 'over'")
  testRowsError("ds.filter(«rank().over(Window.orderBy(age)) == 1)", "a window can only be used in the 'map' of a Dataset")
  testRowsError("ds.join(«5, _.age == _)", "expected a Dataset, found Int")
  testRowsError("ds.join(ds, «_.age == _.name)", "'==' needs the same type on both sides, but has Int and String")
  testRowsError("ds.join(ds, _.age == _.age).filter(«name == \"a\")", "several columns are called 'name'. Write a function, such as '_[0].name' for the first one")
  testRowsError("vl x = «Dataset.readCsv[P](\"a\")", "'readCsv' can't read the field 'tags' of P. It can read numbers, Decimal, Bool, Char, String, types of jez.time, enums without fields and optional ones of these")
  testRowsError("vl x = «ds.map((tags, age)).writeCsv(\"a\")", "'writeCsv' can't write the column 'tags', because it is a List[Int]. It can write numbers, Decimal, Bool, Char, String, types of jez.time, enums without fields and optional ones of these. Choose the columns with 'map'")
  testRowsError("vl q = Dataset(Q(\"a\")); vl x = «q.join(q, _.name == _.name).writeCsv(\"a\")", "several columns are called 'name'. Choose the columns with 'map', as in 'map((a, b as c))'")
  testRowsError("vl x = «ds.map((name, age, name)).writeJsonl(\"a\")", "several columns are called 'name'. Choose the columns with 'map', as in 'map((a, b as c))'")
  testRowsError("vl x = «ds.map(_ => (a: Int) => a).writeJsonl(\"a\")", "Int => Int can't be turned into JSON, because it is a function")
  testRowsError("vl x = «ds.top(3)", "'top' takes how many rows, and what to sort them by, as in 'top(10, desc(price))'")
  testRowsError("vl x = ds.top(3, «tags)", "List[Int] doesn't extend Ordered[List[Int]]")

  private def testChunksError(marked: String, message: String)(using munit.Location): Unit =
    testRowsError(s"vl q = Dataset.readCsv[Q](\"a\", inChunks = true); q match { case Ok(chunks) => $marked; case Err(_) => () }", message)

  testChunksError("print(«chunks.sorted(name))", "'sorted' needs all rows at once, which a ChunkedDataset doesn't have. Use 'top(n, ...)', or 'collect()' first")
  testChunksError("print(«chunks.toVector)", "'toVector' needs all rows at once, which a ChunkedDataset doesn't have. Use 'collect()' first, or 'take(n).collect()' for the first rows")
  testChunksError("print(«chunks.head)", "'head' needs all rows at once, which a ChunkedDataset doesn't have. Use 'take(1).collect()' first")
  testChunksError("print(«chunks.groupBy(name).toMap)", "'toMap' needs all rows at once, which a ChunkedDataset doesn't have. Use 'agg', or 'collect()' before 'groupBy'")
  testChunksError("print(«chunks)", "a ChunkedDataset can't be printed. Use 'collect()' first, or 'take(n).collect()' for the first rows")
  testChunksError("print(«q)", "a ChunkedDataset can't be printed. Use 'collect()' first, or 'take(n).collect()' for the first rows")
  testChunksError("vl x = ds.join(«chunks, _.name == _.name)", "the right side of a join has to fit in memory. Change the sides, or use 'collect()' first")
  testChunksError("vl x = chunks.map(«(name, rowNumber().over(Window.orderBy(name))))", "a window needs all rows at once, which a ChunkedDataset doesn't have. Use 'groupBy', or 'collect()' first")
  testChunksError("vl x = «chunks.other", "ChunkedDataset[Q] has no member 'other'")
  testRowsError("vl yes = true; vl x = Dataset.readCsv[Q](\"a\", inChunks = «yes)", "'inChunks' has to be written as 'true' or 'false', once")
  testRowsError("vl x = «Dataset.readJsonl(\"a\")", "'readJsonl' needs the type of the rows, as in 'Dataset.readJsonl[Event](\"events.jsonl\")'")
  testRowsError("vl x = ds.map(name).writeCsv(\"a\", «sep = \",\")", "'writeCsv' has no parameter 'sep'")
  testRowsError("vl x = «Dataset.readCsv[Int](\"a\")", "'readCsv' needs a record for the rows, but Int isn't one")
  testRowsError("vl x = «Dataset.readCsv(\"a\")", "'readCsv' needs the type of the rows, as in 'Dataset.readCsv[Person](\"people.csv\")'")
  testRowsError("vl x = Dataset.readCsv[Q](\"a\", «sep = \",\")", "'readCsv' has no parameter 'sep'")

  test("one mistake gives one error, and separate mistakes are all reported") {
    val source = "fn main(): Unit = {\nvl a = x + 1\nvl b: Int = a * 2\nprint(b)\nprint(y)\n}"
    val errors = Parser.parse(source).left.map(List(_)).flatMap(Typer.check).left.getOrElse(Nil)
    assertEquals(errors.map(_.message), List("'x' is not defined", "'y' is not defined"))
  }

  // '?'

  private def testPassUpError(marked: String, message: String)(using munit.Location): Unit =
    testError(s"fn main(): Unit = ()\nfn some(n: Int): Int+ = Some(n)\nfn ok(n: Int): Result[Int, String] = Ok(n)\n$marked", message)

  testPassUpError("fn f(): Int = «some(1)?", "'?' can end this function with None, but its result type is Int. It could be Int+")
  testPassUpError(
    "fn f(): Unit = print(«ok(1)?)",
    "'?' can end this function with an error, but its result type is Unit. It could be Result[Unit, String]"
  )
  testPassUpError("fn f(): Int+ = Some(«1?)", "'?' needs a value that can be missing or an error, such as Int+ or Result[Int, String], but this is Int")
  testPassUpError(
    "fn f(): Result[Int, Int] = Ok(«ok(1)?)",
    "'?' can end this function with the error String, but its errors are Int"
  )
  testPassUpError(
    "fn f(): Int+ = Some(«ok(1)?)",
    "'?' can end this function with an error, but its result type is Int+. It could be Result[Int+, String]"
  )
  testPassUpError("fn f(a: Int = «some(1)?): Int = a", "'?' can only be used in a function, because it can end it")
  testPassUpError("fn f(xs: List[Int]): List[Int+] = xs.map(x => «some(x)? + 1)", "expected Int+, found Int")
  testPassUpError("fn f(xs: List[Int]): List[Int] = xs.filter(x => «some(x)? > 1)", "'?' can end this function with None, but its result type is Bool. It could be Bool+")
