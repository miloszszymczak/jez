package jez.core

/** A step of the compiler that only makes programs faster. Without any of them, a program has
  * to do the same, which the tests compare.
  */
enum Pass(val word: String):
  /** One loop for several steps of a chain, such as `map` and `sum`. `lower.Lowering` does this. */
  case Fusion extends Pass("fusion")
  case Inlining extends Pass("inlining")
  case Loops extends Pass("loops")
  case Reuse extends Pass("reuse")

object Pass:
  /** Set `JEZ_WITHOUT` to words such as `fusion,loops`, or to `all`, to leave these out. This is for tests of the compiler. */
  def leftOut: Set[Pass] = sys.env.get("JEZ_WITHOUT").fold(Set.empty) { words =>
    if words == "all" then Pass.values.toSet
    else words.split(",").map(word => Pass.values.find(_.word == word).getOrElse(throw IllegalArgumentException(s"JEZ_WITHOUT: there is no '$word'"))).toSet
  }

/** Finds what a step of the compiler left behind that the next ones rely on not to be there. */
object Leftovers:
  /** `Exits` removes every `Return`. */
  def returns(program: Program): List[String] =
    def has(expr: Expr): Boolean = expr.isInstanceOf[Expr.Return] || expr.parts.exists(has)
    program.functions.filter(function => has(function.body)).map(function => s"function '${function.name}' still has a 'Return'")

  /** After `Reuse`, each way through the program uses up the memory of a room exactly once. */
  def rooms(program: Program): List[String] =
    program.functions.flatMap { function =>
      val problems = List.newBuilder[String]
      def uses(expr: Expr, room: String): Int = expr match
        case Expr.If(condition, yes, no) =>
          val (first, second) = (uses(yes, room), uses(no, room))
          if first != second then problems += s"in function '${function.name}': only one branch uses up '$room'"
          uses(condition, room) + first.max(second)
        case Expr.While(condition, body) =>
          if uses(condition, room) + uses(body, room) > 0 then problems += s"in function '${function.name}': a loop uses up '$room'"
          0
        case _ =>
          val own = expr match
            case Expr.MakeIn(`room`, _, _, _, _, _) | Expr.FreeRoom(`room`, _) | Expr.Local(`room`) => 1
            case _                                                                                  => 0
          own + expr.parts.map(uses(_, room)).sum
      def once(body: Expr, room: String): Unit =
        val count = uses(body, room)
        if count != 1 then problems += s"in function '${function.name}': '$room' is used up $count times"
      def look(expr: Expr): Unit =
        expr match
          case Expr.Open(_, _, _, body, Some(room)) => once(body, room)
          case _                                    => ()
        expr.parts.foreach(look)
      function.params.map(_.name).filter(_.startsWith("...")).foreach(once(function.body, _))
      look(function.body)
      problems.result()
    }
