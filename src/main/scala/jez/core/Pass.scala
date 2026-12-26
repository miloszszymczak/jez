package jez.core

/** A step of the compiler that only makes programs faster. Without any of them, a program has
  * to do the same, which the tests compare.
  */
enum Pass(val word: String):
  /** One loop for several steps of a chain, such as `map` and `sum`. `lower.Lowering` does this. */
  case Fusion extends Pass("fusion")
  case Inlining extends Pass("inlining")
  /** Names for parts of texts instead of copies of them. */
  case Views extends Pass("views")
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

  /** After `Counting`, a function never gives away or gives up what it only borrowed, or a part of it. */
  def borrowed(program: Program): List[String] =
    val byName = program.functions.map(function => function.name -> function).toMap
    val externals = program.externals.map(external => external.name -> external).toMap
    def takes(name: String, index: Int): Boolean = externals.get(name).fold(byName.get(name).forall(function => index >= function.params.length || !function.params(index).isLent))(_.takes(index))
    val quickTypes = QuickTypes(program)
    program.functions.flatMap { function =>
      val problems = List.newBuilder[String]
      val types = quickTypes.localsOf(function)
      /** Whether the result belongs to somebody else. Without a `Keep`, nothing can own it. */
      def isLent(expr: Expr, lent: Set[String]): Boolean = expr match
        case Expr.Local(name)           => lent(name)
        case Expr.Field(place, _, _)    => isLent(place, lent) && quickTypes.of(expr, types.get).forall(program.isCounted)
        case Expr.Let(name, value, body) => isLent(body, if isLent(value, lent) then lent + name else lent - name)
        case Expr.LetMutable(name, value, body) => isLent(body, if isLent(value, lent) then lent + name else lent - name)
        case Expr.Then(_, second)       => isLent(second, lent)
        case Expr.If(_, yes, no)        => isLent(yes, lent) || isLent(no, lent)
        case Expr.Make(layout, _, fields) if !program.layout(layout).exists(_.boxed) => fields.exists(isLent(_, lent))
        case _                          => false
      def own(expr: Expr, lent: Set[String], what: String): Unit =
        if isLent(expr, lent) then problems += s"in function '${function.name}': $what something that is only borrowed"
      def look(expr: Expr, lent: Set[String]): Unit = expr match
        case Expr.Let(name, value, body) =>
          look(value, lent)
          look(body, if isLent(value, lent) then lent + name else lent - name)
        case Expr.LetMutable(name, value, body) =>
          look(value, lent)
          look(body, if isLent(value, lent) then lent + name else lent - name)
        case _ =>
          expr match
            case Expr.Drop(value)                                                => own(value, lent, "a 'Drop' gives up")
            case Expr.Open(name, _, _, _, _)                                     => own(Expr.Local(name), lent, "an 'Open' takes apart")
            case Expr.Make(layout, _, fields) if program.layout(layout).exists(_.boxed) => fields.foreach(own(_, lent, "new data holds"))
            case Expr.Assign(name, value) if !lent(name)                         => own(value, lent, s"'$name' holds")
            case Expr.Store(_, _, _, value)                                      => own(value, lent, "an object holds")
            case Expr.SetElement(_, _, value)                                    => own(value, lent, "an array holds")
            case Expr.AppendTo(_, _, _, value)                                   => own(value, lent, "an array holds")
            case Expr.Append(_, value)                                           => own(value, lent, "an array holds")
            case Expr.Call(name, args) => for (arg, index) <- args.zipWithIndex if takes(name, index) do own(arg, lent, s"'$name' takes over")
            case _                     => ()
          expr.parts.foreach(look(_, lent))
      val lent = function.params.filter(_.isLent).map(_.name).toSet
      look(function.body, lent)
      own(function.body, lent, "it returns")
      problems.result()
    }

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
