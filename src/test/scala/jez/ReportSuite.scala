package jez

import java.nio.file.Files

import jez.core.{Place, Report}
import jez.lower.BuildMode

/** What `jez build --report` says. */
class ReportSuite extends munit.FunSuite:

  /** The lines about the program itself, without the file and what LLVM says, which its versions word differently. */
  private def reported(source: String): (List[String], List[String]) =
    val report = Report()
    val executable = Files.createTempFile("jez-test", "")
    try assertEquals(Compiler(report = Some(report), verifies = true).compile("test.jez", source, BuildMode.Release, executable), Right(()))
    finally Files.deleteIfExists(executable): Unit
    report.lines.map(_.stripPrefix("test.jez:")).partition(!_.contains(": LLVM "))

  test("loops and their indexes") {
    val (own, ofLlvm) = reported(
      """fn sum(values: Array[Int], places: Array[Int]): Int = {
        |  mt result = 0
        |  for (i : 0 until values.size) result += values[i]
        |  for (i : 0 until places.size) result += values[places[i]]
        |  mt i = 0
        |  while (i < values.size) {
        |    result += values[i]
        |    i += 2
        |  }
        |  result
        |}
        |fn main(): Unit = print(sum(Array(1, 2, 3), Array(0, 2)))
        |""".stripMargin
    )
    assertEquals(own, List(
      "3:8: the loop checks its indexes once, before it starts",
      "4:8: the loop checks some indexes once, before it starts",
      "4:8: the loop checks an index in each round, because what it reads there depends on more than the number of the round",
      "6:3: the loop checks an index in each round, because only a 'for' over a range with steps of 1 or over elements can check them before it starts"
    ))
    assert(ofLlvm.exists(_.matches("3:8: LLVM works on \\d+ elements at once.*")), ofLlvm)
    assert(ofLlvm.exists(_.startsWith("4:8: LLVM works on one element at a time: ")), ofLlvm)
  }

  test("a function that could change what a loop reads") {
    val (own, _) = reported(
      """fn change(rows: Array[Array[Int]], i: Int): Unit = if (i == 1) rows[0] = Array(4, 5, 6)
        |fn main(): Unit = {
        |  vl rows = Array(Array(1, 2, 3))
        |  mt sum = 0
        |  for (i : 0 until 3) {
        |    change(rows, i)
        |    sum += rows[0][i]
        |  }
        |  print(sum)
        |}""".stripMargin
    )
    assertEquals(own.filter(_.startsWith("5:8: the loop")), List("5:8: the loop checks 2 indexes in each round, because 'change' could change what it reads"))
  }

  test("steps of a chain") {
    val (own, _) = reported(
      """fn fits(n: Int): Bool = 100 / n > 3
        |fn half(n: Int): Int = 100 / n
        |fn main(): Unit = {
        |  vl numbers = (1 to 50).toVector
        |  print(numbers.map(_ * 2).filter(_ > 10).sum)
        |  print(numbers.filter(fits).map(half).sum)
        |  print(numbers.lazy.filter(fits).map(half).sum)
        |}""".stripMargin
    )
    assertEquals(own.filter(_.contains("'sum'")), List(
      "5:9: 'map', 'filter' and 'sum' share one loop",
      "6:9: 'filter', 'map' and 'sum' run one after the other and make a collection for each step, because more than one of them can stop the program or go on forever, and the first one has to do so first. 'lazy' in front of them asks for one loop"
    ))
  }

  test("references that a loop counts") {
    val (own, _) = reported(
      """fn main(): Unit = {
        |  vl counts = MtMap("a" -> 1, "b" -> 20)
        |  vl seen = MtSet[String]()
        |  for ((word, count) : counts) if (count > 10) seen.add(word)
        |  print(seen)
        |}""".stripMargin
    )
    assert(own.exists(_.matches("4:8: each round of the loop makes up to \\d new references? to data, and has to count (them|it)")), own)
  }

  test("a record of LLVM") {
    val report = Report()
    report.addRecord(
      """--- !Passed
        |Pass:            loop-vectorize
        |Name:            Vectorized
        |DebugLoc:        { File: '/a folder/it''s, here.jez', 
        |                   Line: 7, Column: 16 }
        |Function:        main
        |Args:
        |  - String:          'vectorized '
        |  - String:          'loop (vectorization width: '
        |  - VectorizationFactor: '4'
        |  - String:          ', interleaved count: '
        |  - InterleaveCount: '1'
        |  - String:          ')'
        |...
        |--- !Analysis
        |Pass:            loop-vectorize
        |DebugLoc:        { File: b.jez, Line: 2, Column: 1 }
        |Args:
        |  - String:          'loop not vectorized: '
        |  - String:          instruction cannot be vectorized
        |...
        |--- !Analysis
        |Pass:            loop-vectorize
        |DebugLoc:        { File: b.jez, Line: 2, Column: 1 }
        |Args:
        |  - String:          'loop not vectorized: '
        |  - String:          call instruction cannot be vectorized
        |...
        |--- !Analysis
        |Pass:            loop-vectorize
        |Function:        jez_free
        |Args:
        |  - String:          'loop not vectorized: '
        |...
        |""".stripMargin
    )
    assertEquals(report.lines, List(
      "/a folder/it's, here.jez:7:16: LLVM works on 4 elements at once",
      "b.jez:2:1: LLVM works on one element at a time: call instruction cannot be vectorized"
    ))
  }

  test("lines come in the order of the source") {
    val report = Report()
    for (line, note) <- List(10 -> "b", 9 -> "a", 10 -> "a", 10 -> "b") do report.add(Place("x.jez", line, 1), note)
    assertEquals(report.lines, List("x.jez:9:1: a", "x.jez:10:1: b", "x.jez:10:1: a"))
  }
