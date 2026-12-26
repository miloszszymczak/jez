package jez

import jez.lower.BuildMode

/** `ULong` and `Half`. */
class NumberSuite extends ProgramChecks:

  testProgram(
    "ULong and Half",
    """import jez.json.*
      |import jez.math.*
      |record All(a: ULong, b: ULong+, c: Half, m: Map[ULong, Half])
      |fn twice[T](x: T): List[T] = List(x, x)
      |fn main(): Unit = {
      |  vl big: ULong = 18446744073709551615
      |  vl one: ULong = 1
      |  vl hex: ULong = 0xFFFFFFFFFFFFFFFF
      |  print("$big ${big == hex} ${big - one} ${big / 10} ${big % 10} ${big >> 60} ${big >>> 60} ${one << 63} ${~one} ${big & 255} ${big ^ big}")
      |  print("${big > one} ${one < big} ${big >= hex} ${big <= one} ${big between one and big}")
      |  print("${big.toDouble} ${big.toFloat} ${1e19.toULong} ${big.toDecimal} ${200.toULong} ${(big / 2).toLong} ${Decimal("18446744073709551615").toULong == big}")
      |  print("18446744073709551615".toULong)
      |  print("18446744073709551616".toULong)
      |  print("-1".toULong)
      |  print(List[ULong](big, 1, 9223372036854775808, 5).sorted)
      |  print(Array[ULong](big, 1, 9223372036854775808, 5).sorted.toList)
      |  print(List[ULong](3, 4, 9223372036854775808).sum)
      |  print("${List[ULong](big, 1).max} ${List[ULong](big, 1).min} ${Set[ULong](big, 1).contains(big)}")
      |  print(big match { case 1 => "one"; case 18446744073709551615 => "last"; case _ => "other" })
      |  print("${abs(big)} ${min(big, one)} ${max(big, one)} ${sign(big)}")
      |  mt h: ULong = 14695981039346656037
      |  for (c : List(97, 98)) h = (h ^ c.toULong) & 0xFFFFFFFF
      |  print(h)
      |
      |  vl h1: Half = 0.1
      |  vl h2: Half = 2
      |  print("$h1 $h2 ${h1.toDouble} ${h1 + h2} ${h1 * 2} ${-h2} ${h1 < h2} ${h1 == h1} ${3 * h2}")
      |  print("${65504.toHalf} ${65520.0.toHalf} ${70000.toHalf} ${1e-7.toHalf} ${6e-8.toHalf} ${0.333333.toHalf} ${1024.5.toHalf} ${(0.0/0.0).toHalf} ${(-1.5f).toHalf.toInt}")
      |  print(List[Half](3, 0.5, -1.25).sorted)
      |  print(Array[Half](3, 0.5, -1.25).sorted.toList)
      |  print(Set[Half](1, 1, 2).size)
      |  print(twice(h1))
      |  print("${h2.toInt} ${h2.toByte} ${h2.toULong} ${h1.toDecimal}")
      |  vl xs = Array.tabulate[Half](5, i => i.toHalf)
      |  xs[2] = 0.25
      |  print(xs.toList)
      |  vl all = All(big, Some(big), 0.1, Map(big -> 0.5))
      |  print(all.toJson())
      |  print(Json.read[All](all.toJson()) == Ok(all))
      |  print(all.toJsonValue.as[All]() == Ok(all))
      |  print(Json.read[ULong]("18446744073709551616"))
      |  print(Json.read[ULong]("28446744073709551615"))
      |  print(Json.read[ULong]("-1"))
      |  print(Json.read[Half]("70000"))
      |  print(Json.read[List[ULong]]("[0, 10000000000000000000, 9999999999999999999]"))
      |}""".stripMargin
  )(
    "18446744073709551615 true 18446744073709551614 1844674407370955161 5 15 15 9223372036854775808 18446744073709551614 255 0",
    "true true true false true",
    "1.8446744073709552E19 1.8446744E19 10000000000000000000 18446744073709551615 200 9223372036854775807 true",
    "Some(18446744073709551615)",
    "None",
    "None",
    "List(1, 5, 9223372036854775808, 18446744073709551615)",
    "List(1, 5, 9223372036854775808, 18446744073709551615)",
    "9223372036854775815",
    "18446744073709551615 1 true",
    "last",
    "18446744073709551615 1 18446744073709551615 1",
    "2216829734",
    "0.1 2.0 0.0999755859375 2.0999756 0.19995117 -2.0 true true 6.0",
    "65500.0 Infinity Infinity 1.0E-7 6.0E-8 0.3333 1024.0 NaN -1",
    "List(-1.25, 0.5, 3.0)",
    "List(-1.25, 0.5, 3.0)",
    "2",
    "List(0.1, 0.1)",
    "2 2 2 0.1",
    "List(0.0, 1.0, 0.25, 3.0, 4.0)",
    "{\"a\":18446744073709551615,\"b\":18446744073709551615,\"c\":0.1,\"m\":{\"18446744073709551615\":0.5}}",
    "true",
    "true",
    "Err(JsonError(18446744073709551616 doesn't fit in 64 bits without a sign, , 1, 1))",
    "Err(JsonError(28446744073709551615 doesn't fit in 64 bits without a sign, , 1, 1))",
    "Err(JsonError(-1 doesn't fit in 64 bits without a sign, , 1, 1))",
    "Err(JsonError(70000.0 doesn't fit in a Half, which ends at 65504, , 1, 1))",
    "Ok(List(0, 10000000000000000000, 9999999999999999999))"
  )

  testProgram(
    "Half in arrays, YAML and Avro",
    """import jez.math.vector.*
      |import jez.yaml.*
      |import jez.avro.*
      |import jez.hocon.*
      |record Row(id: ULong, size: Half, more: Half+)
      |record Small(size: Half, all: List[Half])
      |fn main(): Unit = {
      |  vl floats = Array.tabulate[Float](1000, i => i.toFloat / 8)
      |  vl halves = toHalves(floats)
      |  print(halves[999])
      |  print(toFloats(halves).toList == floats.toList)
      |  print("${sumHalves(halves)} ${dotHalves(halves, halves)} ${sum(floats)}")
      |  vl rows = List(Row(18446744073709551615, 0.1, None), Row(3, -2, Some(0.5)))
      |  print(rows[0].toYaml())
      |  print(Yaml.read[Row](rows[0].toYaml()) == Ok(rows[0]))
      |  vl bytes = Small(0.1, List(1, 2.5)).toAvro
      |  print(Avro.read[Small](bytes))
      |}""".stripMargin
  )(
    "124.9",
    "true",
    "62437.5 5200523.5 62437.5",
    "id: 18446744073709551615",
    "size: 0.1",
    "",
    "true",
    "Ok(Small(0.1, List(1.0, 2.5)))"
  )

  testMistakes(
    "wrong uses of ULong and Half",
    """import jez.math.gcd
      |import jez.avro.*
      |record R(a: ULong)
      |fn main(): Unit = {
      |  vl a: ULong = -1
      |  vl b: ULong = 18446744073709551616
      |  print(-b)
      |  vl c = 5000000000000000000000
      |  vl d = 9999999999999999999
      |  for (i : 0 until b) print(i)
      |  print(b + 1L)
      |  print(gcd(b, b))
      |  vl h: Half = 1
      |  print(h & 1)
      |  vl k: Half = 100000.0
      |  vl m: Half = 1e-9
      |  print(h.toDouble + h)
      |  print(List[Half](1).sum)
      |  print(gcd(1.0, 2.0))
      |  print(Avro.write(List(R(1))))
      |  print(Decimal(h))
      |}""".stripMargin
  )(
    "test.jez:5:17: this number doesn't fit in ULong, which goes from 0 to 18446744073709551615",
    "test.jez:6:17: this number doesn't fit in ULong, which goes from 0 to 18446744073709551615",
    "test.jez:7:9: '-' doesn't work on ULong",
    "test.jez:8:10: this number doesn't fit in Int",
    "test.jez:9:10: this number doesn't fit in Int. It fits in ULong",
    "test.jez:10:12: 'until' doesn't work on ULong",
    "test.jez:11:9: '+' needs the same type on both sides, but has ULong and Long. Convert one of them, for example with '.toULong'",
    "test.jez:12:9: this needs an Int or a Long, not ULong",
    "test.jez:14:9: '&' doesn't work on Float",
    "test.jez:15:16: this number is too large for Half",
    "test.jez:16:16: this number is too close to 0 for Half",
    "test.jez:17:9: '+' needs the same type on both sides, but has Double and Float. Convert one of them, for example with '.toDouble'",
    "test.jez:18:9: 'sum' doesn't work here, because Half only stores numbers. Use 'map(_.toFloat)' first",
    "test.jez:19:9: this needs a whole number, not Double",
    "test.jez:20:9: Avro has no member 'write'",
    "test.jez:21:17: a Half is not exact. Convert it with '.toDecimal'"
  )

  for (code, problem) <- List(
      "b + a" -> "the result doesn't fit in ULong",
      "a - b" -> "the result doesn't fit in ULong",
      "b * 2" -> "the result doesn't fit in ULong",
      "b / (a - a)" -> "division by zero",
      "(-1).toULong" -> "the result doesn't fit in ULong",
      "b.toLong" -> "the result doesn't fit in Long",
      "b.toInt" -> "the result doesn't fit in Int",
      "1.9e19.toULong" -> "the result doesn't fit in ULong",
      "List[ULong](a, b).sum" -> "the result doesn't fit in ULong"
    )
  do
    test(s"$code stops a development build") {
      val source = s"fn main(): Unit = {\n  vl a: ULong = 1\n  vl b: ULong = 18446744073709551615\n  print($code)\n}"
      assertEquals(run(source, BuildMode.Development).errors.linesIterator.next().dropWhile(_ != ' '), s" $problem")
    }
