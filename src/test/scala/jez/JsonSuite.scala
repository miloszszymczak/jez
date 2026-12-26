package jez

import scala.util.Random

class JsonSuite extends ProgramChecks:

  private def literal(text: String): String =
    val escaped = text.flatMap {
      case '"'  => "\\\""
      case '\\' => "\\\\"
      case '$'  => "\\$"
      case c if c < ' ' => f"\\u${c.toInt}%04x"
      case c => c.toString
    }
    "\"" + escaped + "\""

  private val syntaxCases = List(
    "y_top_scalars" -> List("null", "true", "false", "0", "\"text\""),
    "y_arrays_and_objects" -> List("[]", "{}", "[[]]", "{\"\":{}}", " [ \t{},\r\n [] ] "),
    "y_numbers" -> List("-0", "-0.0", "0e+1", "5E-0", "0.001", "-123.45e-67", "9223372036854775807", "-9223372036854775808"),
    "y_texts" -> List(
      "\"\\\"\\\\\\/\\b\\f\\n\\r\\t\"", "\"\\u0000\\u001f\\u007F\"", "\"\\uD83D\\uDC22\"", "\"🐢é\"", "\"\\uFFFF\"",
      "\"\u2028\u2029\"", "\"a very long unescaped text before \\u0061 and another long one after it\""
    ),
    "i_big_numbers" -> List("1e400", "1e-400", "-1e9999999999999999999999", "9223372036854775808", "1.234567890123456789012345", "1e-323"),
    "n_arrays" -> List("[", "[,]", "[1,]", "[1,,2]", "[1 2]", "[1}", "[1:2]", "[[]", "[{}]]", "[\u0000]", "[\u000b0]"),
    "n_objects" -> List("{", "{1:2}", "{true:1}", "{'a':1}", "{a:1}", "{\"a\"}", "{\"a\",1}", "{\"a\":}",
      "{\"a\":1,}", "{\"a\":1 \"b\":2}", "{\"a\":[}", "{\"a\":1]", "{,\"a\":1}", "{\"a\"::1}"),
    "n_numbers" -> List("+1", "00", "-01", "0x12", "0X1", "-", "--2", "- 2", ".1", "1.", "1.e2", "1e", "1E+",
      "1e--1", "1e+-1", "1e 1", "1,2", "1 2", "1_000", "NaN", "nan", "Infinity", "-Infinity", "Inf", "１２", "[0e+]"),
    "n_texts" -> List("\"", "\"abc", "\"a\n\"", "\"a\r\"", "\"a\t\"", "\"\u0000\"", "\"\u001f\"", "\"\\", "\"\\q\"",
      "\"\\'\"", "\"\\x20\"", "\"\\u\"", "\"\\u000\"", "\"\\u12x4\"", "\"\\u12 4\"", "\"\\\n\"", "\"\\\u0000\""),
    "i_surrogates" -> List("\"\\uD800\"", "\"\\uDC00\"", "\"\\uDC00\\uD800\"", "\"\\uD800\\uD801\"", "\"\\uD800\\u0000\"", "\"\\uD800x\""),
    "n_literals_and_trailing_text" -> List("", " ", "\r\n", "nul", "nulL", "tru", "fals", "False", "NULL", "nullx", "truefalse",
      "[]{}", "[1] null", "{}\u0000", "\u0000", "/**/[]", "[]//comment", "[(1)]", "undefined", "\ufeff{}", "\u00a0[]")
  )

  private val syntaxRows = for
    (group, texts) <- syntaxCases
    (text, index) <- texts.zipWithIndex
  yield
    val isValid = group.startsWith("y_") || group == "i_big_numbers"
    s"(${literal(s"${group}_$index")}, ${literal(text)}, $isValid)"

  testProgram(
    "strict syntax, scalar roots, Unicode, and large inputs",
    s"""import jez.json.*
       |fn main(): Unit = {
       |  vl cases = Array(${syntaxRows.mkString(",\n    ")})
       |  for ((name, text, valid) : cases) if (Json.parse(text).isOk != valid) print(name)
       |  mt deep = ""
       |  for (_ : 0 until 100000) deep += "["
       |  Json.parse(deep) match { case Ok(_) => print("accepted"); case Err(error) => print(error.reason) }
       |  print(cases.size)
       |}""".stripMargin
  )("nested more than 128 deep", syntaxRows.size.toString)

  private def randomValue(random: Random, depth: Int): String =
    def quoted(text: String): String = "\"" + text + "\""
    random.nextInt(if depth == 0 then 6 else 8) match
      case 0 => "null"
      case 1 => random.nextBoolean().toString
      case 2 => random.nextLong().toString
      case 3 => s"${random.nextInt(2000) - 1000}.${random.nextInt(10000000)}e${random.nextInt(59) - 29}"
      case 4 => quoted(List("hello", "żółw 🐢", "a\\u0000b", "\\r\\n\\t\\\"\\\\", "\\uD83D\\uDC22")(random.nextInt(5)))
      case 5 => s"${random.nextLong().toString}123456789"
      case 6 => List.fill(random.nextInt(5))(randomValue(random, depth - 1)).mkString("[", ",", "]")
      case _ =>
        List.tabulate(random.nextInt(5))(i => s"${quoted(s"k-${i}é")}: ${randomValue(random, depth - 1)}").mkString("{", ",", "}")

  private val randomTexts =
    val random = Random(23172L)
    List.fill(120)(randomValue(random, 4)).map(literal).mkString(",\n    ")

  testProgram(
    "random values survive compact and pretty round trips",
    s"""import jez.json.*
       |fn check(text: String): Result[Bool, JsonError] = {
       |  vl value = Json.parse(text)?
       |  vl compact = Json.parse(value.toJson())?
       |  vl pretty = Json.parse(value.toJson(pretty = true))?
       |  Ok(value == compact && compact == pretty && value.toJson() == pretty.toJson())
       |}
       |fn main(): Unit = {
       |  mt passed = 0
       |  for (text : Array($randomTexts)) check(text) match {
       |    case Ok(true) => passed += 1
       |    case result => print("$$text: $$result")
       |  }
       |  print(passed)
       |}""".stripMargin
  )("120")

  testProgram(
    "numbers keep their value and large numbers keep their spelling",
    """import jez.json.*
      |fn show(text: String): Unit = Json.parse(text) match {
      |  case Ok(Json.Whole(value)) => print("whole: $value")
      |  case Ok(Json.Decimal(value)) => print("decimal: $value")
      |  case Ok(Json.Number(digits)) => print("number: $digits")
      |  case other => print(other)
      |}
      |fn main(): Unit = for (text : Array(
      |  "9223372036854775807", "-9223372036854775808", "9223372036854775808", "-9223372036854775809",
      |  "-0", "0.000", "1e3", "1.25000000000000000000", "1.2345678901234567", "1.23456789012345678",
      |  "1e9999999999999999999999", "1e-9999", "1e-324", "-0e99999"
      |)) show(text)""".stripMargin
  )(
    "whole: 9223372036854775807", "whole: -9223372036854775808",
    "number: 9223372036854775808", "number: -9223372036854775809",
    "decimal: -0.0", "decimal: 0.0", "decimal: 1000.0", "decimal: 1.25", "decimal: 1.2345678901234567",
    "number: 1.23456789012345678", "number: 1e9999999999999999999999", "number: 1e-9999", "number: 1e-324", "decimal: -0.0"
  )

  testProgram(
    "numbers that a program makes are always right",
    """import jez.json.*
      |fn main(): Unit = {
      |  for (text : Array("01", "abc", "", "-", "1.", ".5", "1e", "1e+", "+1", " 1", "1 ", "0x1", "NaN", "1,2", "--1")) if (Json.number(text).isOk) print("wrong: $text")
      |  print(Json.number("01").mapErr(e => e.message))
      |  for (text : Array("0", "-0", "10", "1.5e+3", "123456789012345678901234567890", "-0.1234567890123456789012", "1E400")) print(Json.number(text).map(j => j.toJson))
      |  Json.number("123456789012345678901234567890") match {
      |    case Ok(Json.Number(digits)) => print("$digits ${Json.List(Vector(Json.Number(digits))).toJsonBytes.toText}")
      |    case other                   => print(other)
      |  }
      |}""".stripMargin
  )(
    "Err('01' is not a number of JSON)",
    "Ok(0)", "Ok(-0.0)", "Ok(10)", "Ok(1500.0)", "Ok(123456789012345678901234567890)", "Ok(-0.1234567890123456789012)", "Ok(1E400)",
    "123456789012345678901234567890 Ok([123456789012345678901234567890])"
  )

  testMistakes(
    "digits only come from a number",
    "import jez.json.*\nfn main(): Unit = print(Json.Number(\"01\"))"
  )("test.jez:2:37: expected JsonDigits, found String")

  testProgram(
    "equality of values, and of what they mean",
    """import jez.json.*
      |fn main(): Unit = {
      |  vl (one, same) = (Json.parse("{\"a\":1,\"b\":2}").getOrElse(Json.Null), Json.parse("{\"b\":2.0,\"a\":1}").getOrElse(Json.Null))
      |  print("${one == same} ${one.diff(same)} ${Json.Whole(1) == Json.Decimal(1.0)}")
      |}""".stripMargin
  )("false [] false")

  testProgram(
    "errors name the first failure and duplicate keys keep their first position",
    """import jez.json.*
      |fn show(result: Result[Json, JsonError]): Unit = result match {
      |  case Ok(value) => print(value.toJson())
      |  case Err(error) => print(error.message)
      |}
      |fn main(): Unit = {
      |  show(Json.parse("{\"orders\":[0,1,\n{\"label\":\"é🐢\",\"price\":x}]}"))
      |  show(Json.parse("{\"orders\":[{\"unit-price\": \"\\ud800\"}]}"))
      |  show(Json.parse("{\"orders\":[{\"price\":1 x}]}"))
      |  show(Json.parse("{\"a\":1,\"\\u0061\":2,\"b\":}"))
      |  show(Json.parse("{\"a\":1,\"b\":2,\"\\u0061\":3}", lastWins = true))
      |  show(Json.parse("[1 }"))
      |  show(Json.parse("[\"line\nbreak\"]"))
      |  show(Json.parse("[01]"))
      |  show(Json.parse("[] 0"))
      |  show(Json.parse("\ufeff[]"))
      |  show(Json.parse("\"🐢\"", limits = JsonLimits(bytes = 5)))
      |  show(Json.parse("\"🐢\"", limits = JsonLimits(bytes = 6)))
      |  show(Json.parse("[[]]", limits = JsonLimits(depth = 1)))
      |  show(Json.parse("[[]]", limits = JsonLimits(depth = 2)))
      |  mt big = "{\"0\":0"
      |  for (i : 1 until 1000) big += ",\"$i\":$i"
      |  show(Json.parse(big + ",\"12\":false}"))
      |  Json.parse(big + ",\"12\":false}", lastWins = true) match {
      |    case Ok(Json.Object(fields)) => print("${fields.size} ${fields[12][0]} ${fields[12][1].toJson()}")
      |    case _ => print("wrong object")
      |  }
      |}""".stripMargin
  )(
    "orders[2].price: expected a number, found 'x' (line 2, column 23)",
    "orders[0][\"unit-price\"]: a Unicode surrogate needs its partner (line 1, column 28)",
    "orders[0]: expected ',' or '}', found 'x' (line 1, column 23)",
    "a: the key 'a' is there twice (line 1, column 8)", "{\"a\":3,\"b\":2}",
    "expected ',' or ']', found '}' (line 1, column 4)",
    "[0]: a text can't have a line break in it (line 1, column 7)",
    "[0]: a number can't start with 0 (line 1, column 2)",
    "expected the end, found 0 (line 1, column 4)",
    "JSON can't start with a byte order mark (line 1, column 1)",
    "the text has 6 bytes, and 5 are allowed (line 1, column 1)", "\"🐢\"",
    "[0]: nested more than 1 deep (line 1, column 2)", "[[]]",
    "[\"12\"]: the key '12' is there twice (line 1, column 9782)", "1000 12 false"
  )

  testProgram(
    "writing escapes, pretty printing and writing inside another text",
    """import jez.json.*
      |fn main(): Result[Unit, JsonError] = {
      |  vl value = Json.parse("{\"k\":[{},[],\"a\\u001f\\n\\t\\f\\r\\b\\\\\\\"/🐢\"],\"x\":false}")?
      |  print("compact ${value.toJson()}")
      |  print(value.toJson(pretty = true))
      |  print(value.toJson())
      |  Ok(())
      |}""".stripMargin
  )(
    "compact {\"k\":[{},[],\"a\\u001f\\n\\t\\f\\r\\b\\\\\\\"/🐢\"],\"x\":false}",
    "{", "  \"k\": [", "    {},", "    [],", "    \"a\\u001f\\n\\t\\f\\r\\b\\\\\\\"/🐢\"", "  ],", "  \"x\": false", "}",
    "{\"k\":[{},[],\"a\\u001f\\n\\t\\f\\r\\b\\\\\\\"/🐢\"],\"x\":false}"
  )
