package jez.core

import scala.collection.mutable

/** Where something stands in a source file. Lines and columns start with 1. */
final case class Place(file: String, line: Int, column: Int):
  override def toString: String = s"$file:$line:$column"

object Place:
  given Ordering[Place] = Ordering.by(place => (place.file, place.line, place.column))

/** What the compiler has done to make a program faster, and why it left something as it is, for `jez build --report`. */
final class Report:
  private val notes = mutable.LinkedHashSet.empty[(Place, String)]

  def add(place: Place, note: String): Unit = notes += place -> note

  /** The notes in the order of the source. Those for the same place keep theirs. */
  def lines: List[String] = notes.toList.sortBy(_._1).map((place, note) => s"$place: $note")

  /** Looks at the finished tree for references that the innermost loops count. */
  def addCounting(program: Program): Unit =
    val most = mutable.LinkedHashMap.empty[Place, Int]
    def isLoop(expr: Expr): Boolean = expr.isInstanceOf[Expr.While] || expr.parts.exists(isLoop)
    // In a branch, only one side runs.
    def kept(expr: Expr): Int = expr match
      case Expr.Keep(value)            => 1 + kept(value)
      case Expr.If(condition, yes, no) => kept(condition) + kept(yes).max(kept(no))
      case other                       => other.parts.map(kept).sum
    def look(expr: Expr): Unit =
      expr match
        case loop @ Expr.While(_, body) if !isLoop(body) =>
          for place <- loop.place do most(place) = most.getOrElse(place, 0).max(kept(loop))
        case _ => ()
      expr.parts.foreach(look)
    program.functions.foreach(function => look(function.body))
    for case (place, count) <- most if count > 0 do
      add(place, s"each round of the loop makes up to $count new ${if count == 1 then "reference" else "references"} to data, and has to count ${if count == 1 then "it" else "them"}")

  /** Reads what LLVM says about loops, in the format of `-fsave-optimization-record`. */
  def addRecord(yaml: String): Unit =
    val vectorized = mutable.LinkedHashMap.empty[Place, String]
    val reasons = mutable.LinkedHashMap.empty[Place, mutable.LinkedHashSet[String]]
    for remark <- yaml.split("(?m)^--- ").drop(1) do
      val place = Report.location.findFirstMatchIn(remark).map(found => Place(Report.unquoted(found.group(1)), found.group(2).toInt, found.group(3).toInt))
      val text = Report.argument.findAllMatchIn(remark).map(found => Report.unquoted(found.group(1))).mkString
      for place <- place do
        if remark.startsWith("!Passed") then
          for found <- Report.widths.findFirstMatchIn(text) do
            val (width, copies) = (found.group(1).toInt, found.group(2).toInt)
            vectorized(place) = if width == 1 then s"LLVM does $copies rounds of the loop at once" else s"LLVM works on $width elements at once" + (if copies > 1 then s", in $copies groups for each round" else "")
        else if remark.startsWith("!Analysis") then
          reasons.getOrElseUpdate(place, mutable.LinkedHashSet.empty) += text.stripPrefix("loop not vectorized: ").trim
    for (place, note) <- vectorized do add(place, note)
    for (place, all) <- reasons if !vectorized.contains(place) do
      // This one only says that there is a reason.
      val useful = if all.size > 1 then all.filter(_ != "instruction cannot be vectorized") else all
      add(place, s"LLVM works on one element at a time: ${useful.mkString("; ")}")

object Report:
  private val location = """(?m)^DebugLoc:\s*\{ File: (.+?),\s+Line: (\d+),\s+Column: (\d+) \}""".r
  private val argument = """(?m)^\s+- [A-Za-z]+:\s+(.*)$""".r
  private val widths = """vectorization width: (?:vscale x )?(\d+), interleaved count: (\d+)""".r

  private def unquoted(text: String): String =
    if text.length > 1 && text.startsWith("'") && text.endsWith("'") then text.substring(1, text.length - 1).replace("''", "'")
    else if text.length > 1 && text.startsWith("\"") && text.endsWith("\"") then text.substring(1, text.length - 1)
    else text
