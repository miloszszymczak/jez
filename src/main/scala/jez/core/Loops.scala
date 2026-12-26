package jez.core

import scala.collection.mutable

/** Makes loops over whole numbers check indexes once and not in every round.
  *
  * An innermost loop such as `for (j : 0 until n) row[j] += other[j]` becomes a
  * choice between two loops. If a test in front of it shows that every index
  * will be in range, a loop without checks runs. Otherwise the original loop
  * does, which stops the program at the right moment. This also reads arrays
  * inside of arrays, such as `grid[i]`, only once if the loop can't replace them.
  * LLVM can then work on several elements at the same time.
  */
object Loops:

  /** `report` gets why a loop still checks indexes. */
  def simplify(program: Program, report: Option[Report] = None): Program =
    val quickTypes = QuickTypes(program)
    val externals = program.externals.map(_.name).toSet
    val functions = program.functions.map(f => f.name -> f).toMap
    val quiet = mutable.Map.empty[String, Boolean]

    // A helper that only computes values can't invalidate a length or replace
    // a row. Do not move the call itself, even if it may fail or never return.
    def readsOnly(expr: Expr): Boolean = expr match
      case Expr.Call(name, args) => helper(name) && args.forall(readsOnly)
      case _: (Expr.Local | Expr.Global | Expr.Int32Const | Expr.IntConst | Expr.Float32Const | Expr.Float64Const | Expr.BoolConst) => true
      case _: (Expr.Binary | Expr.Checked | Expr.Convert | Expr.Let | Expr.If | Expr.Field | Expr.Element | Expr.Length) => expr.parts.forall(readsOnly)
      case _ => false

    def helper(name: String): Boolean = quiet.getOrElse(name, {
      quiet(name) = false // stop at recursive calls
      val answer = functions.get(name).exists(f => readsOnly(f.body))
      quiet(name) = answer
      answer
    })

    def allowsChecks(name: String): Boolean = externals(name) || helper(name)
    program.copy(functions = program.functions.map(f => f.copy(body = LoopChecks(program, quickTypes, allowsChecks, report, f).simplify())))

private final class LoopChecks(program: Program, quickTypes: QuickTypes, allowsChecks: String => Boolean, report: Option[Report], function: Function):

  /** Copying a longer body costs more than it gains. */
  private val longestBody = 300

  /** What is known about the types of locals. */
  private val types = mutable.Map.from(function.params.map(p => p.name -> p.tpe))

  def simplify(): Expr = simplify(function.body)

  private def simplify(expr: Expr): Expr =
    /** The names inside a value come first, because its type can depend on them. */
    def named(name: String, value: Expr): Expr =
      val simple = simplify(value)
      for tpe <- typeOf(simple) do types(name) = tpe
      simple
    expr match
      case Expr.Let(name, value, body) =>
        val simple = named(name, value)
        Expr.Let(name, simple, simplify(body))
      case Expr.LetMutable(counter, start, loop) =>
        val first = named(counter, start)
        val inner = loop match
          case one: Expr.While => one.mapParts(simplify)
          case other           => simplify(other)
        val checked = Expr.LetMutable(counter, first, inner)
        roundOf(counter, inner) match
          case Some(round) => withoutChecks(counter, first, round, checked).getOrElse(checked)
          case None =>
            inner match
              case loop: Expr.While => noteOther(loop)
              case _                => ()
            checked
      case loop: Expr.While =>
        noteOther(loop)
        loop.mapParts(simplify)
      case other => other.mapParts(simplify)

  /** Reports about a loop that isn't one over a range with steps of 1 or over elements. */
  private def noteOther(loop: Expr.While): Unit =
    if report.isDefined && !hasLoop(loop.condition) && !hasLoop(loop.body) then
      noteChecks(loop.place, checksIn(loop), "only a 'for' over a range with steps of 1 or over elements can check them before it starts")

  private def noteChecks(place: Option[Place], count: Int, reason: => String): Unit =
    for report <- report; place <- place if count > 0 do
      report.add(place, s"the loop checks ${if count == 1 then "an index" else s"$count indexes"} in each round, because $reason")

  /** How many indexes an expression checks itself. */
  private def checksIn(expr: Expr): Int =
    val own = expr match
      case Expr.Let(_, Expr.If(Expr.Binary(BinaryOp.UnsignedLess, index, Expr.Length(_)), same, _), _) if same == index => 1
      case _                                                                                                          => 0
    own + expr.parts.map(checksIn).sum

  /** One round of a loop. `last` is the largest value of the counter, as an `Int64`,
    * and `rebuild` makes the loop from another body.
    */
  private final case class Round(name: String, body: Expr, last: Expr, place: Option[Place], rebuild: Expr => Expr)

  /** Recognizes the loops that `jez.lower` makes for ranges with a step of 1 and for elements. */
  private def roundOf(counter: String, loop: Expr): Option[Round] =
    val one = Expr.Int32Const(1)
    val next = Expr.Assign(counter, Expr.Binary(BinaryOp.WrappingAdd, Expr.Local(counter), one))
    loop match
      case loop @ Expr.While(test @ Expr.Binary(BinaryOp.SignedLess, Expr.Local(`counter`), end), Expr.Then(Expr.Let(name, Expr.Local(`counter`), body), `next`))
          if isInt32(end) =>
        val last = Expr.Binary(BinaryOp.WrappingSub, wide(end), Expr.IntConst(1))
        Some(Round(name, body, last, loop.place, changed => Expr.While(test, Expr.Then(Expr.Let(name, Expr.Local(counter), changed), next))(loop.place)))
      case loop @ Expr.While(
            Expr.Then(Expr.Let(name, Expr.Local(`counter`), body), rest @ Expr.If(Expr.Binary(BinaryOp.Equal, Expr.Local(`counter`), last), _, Expr.Then(`next`, _))),
            Expr.UnitConst
          ) if isInt32(last) =>
        Some(Round(name, body, wide(last), loop.place, changed => Expr.While(Expr.Then(Expr.Let(name, Expr.Local(counter), changed), rest), Expr.UnitConst)(loop.place)))
      case _ => None

  private def isInt32(expr: Expr): Boolean = expr match
    case Expr.Int32Const(_) => true
    case Expr.Global(_, tpe) => tpe == Type.Int32
    case Expr.Local(name)   => types.get(name).contains(Type.Int32)
    case _                  => false

  private def wide(value: Expr): Expr = Expr.Convert(value, Type.Int64)

  private enum Index:
    /** Has the same value in every round. */
    case Fixed(value: Expr)

    /** The counter plus an `Int32` that is the same in every round. Too large sums wrap around. */
    case Moving(offset: Expr)

  /** Something to do before the loop: a test, or reading an array that the loop then uses. */
  private enum Step:
    case Test(condition: Expr)
    case Read(name: String, value: Expr)

  private def withoutChecks(counter: String, start: Expr, round: Round, checked: Expr): Option[Expr] =
    val body = round.body
    // The end of the loop is a local or a constant, but a mutable local could change in the body.
    val changed = assignedIn(body) ++ boundIn(body)
    def problem: Option[String] =
      if hasLoop(body) then Some("another loop is inside of it")
      else if !isInt32(start) then Some("it doesn't count in 'Int'")
      else if sizeOf(body) > longestBody then Some("a second copy of its long body would cost more than that")
      else if changed.exists(readsLocal(round.last, _)) then Some("its end can change")
      else Option.when(!isQuiet(body))(s"${changing(body).fold("its body")(name => s"'$name'")} could change what it reads")
    if problem.isDefined then
      if report.isDefined && !hasLoop(body) then noteChecks(round.place, checksIn(body), problem.get)
      None
    else
      val steps = mutable.ListBuffer.empty[Step]
      val fast = removing(body, round.name, wide(start), round.last, changed, steps)
      for report <- report; place <- round.place if steps.nonEmpty do 
        report.add(place, s"the loop checks ${if checksIn(fast) == 0 then "its" else "some"} indexes once, before it starts")
      if report.isDefined then noteChecks(round.place, checksIn(fast), "what it reads there depends on more than the number of the round")
      Option.when(steps.nonEmpty) {
        // Names of data must be unique in a function, so each copy gets its own.
        val test = renamed(testing(steps.toList), "?")
        val loop = Expr.LetMutable(counter, start, round.rebuild(fast))
        val reads = steps.collect { case Step.Read(name, value) => (name, value) }
        val unchecked = renamed(reads.foldRight(loop: Expr) { case ((name, value), rest) => Expr.Let(name, value, rest) }, "!")
        Expr.If(test, unchecked, checked)
      }

  private def testing(steps: List[Step]): Expr = steps match
    case Nil                              => Expr.BoolConst(true)
    case Step.Test(condition) :: Nil      => condition
    case Step.Test(condition) :: rest     => Expr.If(condition, testing(rest), Expr.BoolConst(false))
    case Step.Read(name, value) :: rest   => Expr.Let(name, value, testing(rest))

  /** Removes the checks that `steps` can do before the loop. */
  private def removing(body: Expr, counter: String, first: Expr, last: Expr, changed: Set[String], steps: mutable.ListBuffer[Step]): Expr =
    val indexes = mutable.Map[String, Index](counter -> Index.Moving(Expr.Int32Const(0)))
    val before = mutable.Set.empty[String]

    def isFixedLocal(name: String): Boolean = before(name) || !changed(name)
    def isFixedPlace(place: Expr): Boolean = place match
      case Expr.Local(name)        => isFixedLocal(name)
      case Expr.Global(_, _)       => true
      case Expr.Field(inner, _, _) => isFixedPlace(inner)
      case _                       => false

    def indexOf(expr: Expr): Option[Index] = expr match
      case Expr.Int32Const(_) | Expr.Global(_, Type.Int32)                        => Some(Index.Fixed(expr))
      case Expr.Local(name) if indexes.contains(name)                             => indexes.get(name)
      case Expr.Local(name) if !changed(name) && types.get(name).contains(Type.Int32) => Some(Index.Fixed(expr))
      case Expr.Length(place) if isFixedPlace(place)                              => Some(Index.Fixed(expr))
      case Expr.Binary(op, left, right) =>
        (op, indexOf(left), indexOf(right)) match
          case (BinaryOp.WrappingAdd | BinaryOp.WrappingSub | BinaryOp.WrappingMul, Some(Index.Fixed(a)), Some(Index.Fixed(b))) =>
            Some(Index.Fixed(Expr.Binary(op, a, b)))
          case (BinaryOp.WrappingAdd | BinaryOp.WrappingSub, Some(Index.Moving(a)), Some(Index.Fixed(b))) => Some(Index.Moving(Expr.Binary(op, a, b)))
          case (BinaryOp.WrappingAdd, Some(Index.Fixed(a)), Some(Index.Moving(b))) => Some(Index.Moving(Expr.Binary(op, a, b)))
          case _                                                                   => None
      case _ => None

    def test(condition: Expr): Unit = if !steps.contains(Step.Test(condition)) then steps += Step.Test(condition)

    def remove(expr: Expr): Expr = expr match
      // The other branch is for an index that counts from the end, and stops the program if there is no such element.
      case Expr.Let(name, Expr.If(Expr.Binary(BinaryOp.UnsignedLess, index, length @ Expr.Length(place)), same, _), rest)
          if same == index && isFixedPlace(place) && indexOf(index).isDefined =>
        indexOf(index).get match
          case Index.Fixed(value) => test(Expr.Binary(BinaryOp.UnsignedLess, value, length))
          case Index.Moving(offset) =>
            def shifted(value: Expr) = Expr.Binary(BinaryOp.WrappingAdd, value, wide(offset))
            test(Expr.Binary(BinaryOp.SignedGreaterOrEqual, shifted(first), Expr.IntConst(0)))
            test(Expr.Binary(BinaryOp.SignedLess, shifted(last), wide(length)))
        remove(Expr.Let(name, index, rest))
      case Expr.Let(name, value @ Expr.Element(place, index), rest) if isFixedPlace(place) && typeOf(value).exists(program.isCounted) =>
        indexOf(index) match
          case Some(Index.Fixed(fixed)) if steps.contains(Step.Test(Expr.Binary(BinaryOp.UnsignedLess, fixed, Expr.Length(place)))) =>
            before += name
            steps += Step.Read(name, Expr.Element(place, fixed)(value.isSteady))
            remove(rest)
          case _ => Expr.Let(name, remove(value), remove(rest))
      case Expr.Let(name, value, rest) =>
        for index <- indexOf(value) do indexes(name) = index
        Expr.Let(name, remove(value), remove(rest))
      case other => other.mapParts(remove)

    remove(body)

  // Looking at expressions

  private def exists(expr: Expr)(test: Expr => Boolean): Boolean = test(expr) || expr.parts.exists(exists(_)(test))

  private def sizeOf(expr: Expr): Int = 1 + expr.parts.map(sizeOf).sum

  private def hasLoop(expr: Expr): Boolean = exists(expr) { case Expr.While(_, _) => true; case _ => false }

  private def readsLocal(expr: Expr, name: String): Boolean = exists(expr)(_ == Expr.Local(name))

  private def assignedIn(expr: Expr): Set[String] = expr match
    case Expr.Assign(name, value) => assignedIn(value) + name
    case other                    => other.parts.flatMap(assignedIn).toSet

  private def boundIn(expr: Expr): Set[String] = expr match
    case Expr.Let(name, value, body)        => boundIn(value) ++ boundIn(body) + name
    case Expr.LetMutable(name, value, body) => boundIn(value) ++ boundIn(body) + name
    case other                              => other.parts.flatMap(boundIn).toSet

  /** Whether an expression surely gives no array or object another reference than before. */
  private def isQuiet(expr: Expr): Boolean = !exists(expr) {
    case Expr.Call(name, _)           => !allowsChecks(name)
    case _: (Expr.Append | Expr.AppendTo | Expr.Take | Expr.Put | Expr.Resize) => true
    case Expr.Assign(name, _)         => !types.get(name).exists(!program.isCounted(_))
    case Expr.SetElement(place, _, _) => !typeOf(Expr.Element(place, Expr.Int32Const(0))()).exists(!program.isCounted(_))
    case Expr.Store(place, caseIndex, index, _) => !typeOf(Expr.Field(place, caseIndex, index)).exists(!program.isCounted(_))
    case _                            => false
  }

  /** A function that keeps an expression from being quiet, with the name that it has in the source. */
  private def changing(expr: Expr): Option[String] = expr match
    case Expr.Call(name, _) if !allowsChecks(name) => Some(name.takeWhile(c => c != ' ' && c != '['))
    case other                                     => other.parts.view.flatMap(changing).headOption

  private def typeOf(expr: Expr): Option[Type] = quickTypes.of(expr, types.get)

  /** Adds `mark` to all names that the expression binds. */
  private def renamed(expr: Expr, mark: String): Expr =
    val bound = boundIn(expr)
    def name(old: String): String = if bound(old) then old + mark else old
    def change(part: Expr): Expr = part match
      case Expr.Local(old)                   => Expr.Local(name(old))
      case Expr.Let(old, value, body)        => Expr.Let(name(old), change(value), change(body))
      case Expr.LetMutable(old, value, body) => Expr.LetMutable(name(old), change(value), change(body))
      case Expr.Assign(old, value)           => Expr.Assign(name(old), change(value))
      case Expr.Append(old, value)           => Expr.Append(name(old), change(value))
      case other                             => other.mapParts(change)
    change(expr)
