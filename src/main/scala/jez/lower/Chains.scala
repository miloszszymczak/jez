package jez.lower

import scala.collection.mutable

import jez.core
import jez.core.Effect
import jez.core.Expr as Core
import jez.typed.*

/** Finds out which methods of `_Collection` can work without a collection. Such
  * a method goes through `this` exactly once, from the first element on, and
  * needs it for nothing else. So the elements can come from the steps of a
  * chain, such as `map` and `filter`, one after the other.
  */
private object Chains:
  enum Passing:
    case Never

    /** Goes through all elements. */
    case Whole

    /** Can stop before the last element. */
    case Early

  /** Methods that call a function for each element. */
  val applying = Set("map", "filter", "flatMap", "takeWhile", "dropWhile")

  /** Methods that take a number of elements. */
  val counting = Set("take", "drop")

  val numbering = "zipWithIndex"

  /** Remembers the answers for one program. */
  final class Methods:
    private val known = mutable.Map.empty[Signature, Passing]

    def passing(method: Signature): Passing =
      if !known.contains(method) then
        known(method) = Passing.Never // for a method that calls itself
        known(method) = if isInTrait(method) then find(method) else Passing.Never
      known(method)

    private def isInTrait(method: Signature): Boolean = method.isFinished && method.isLibrary && (method.place match
      case Place.Method(owner) => owner eq DataType.Collection
      case _                   => false)

    private def find(method: Signature): Passing =
      val self = method.self.get
      var passes = 0
      var isEarly = false
      var isOther = false

      def pass(mayEnd: Boolean, isRepeated: Boolean): Unit =
        passes += 1
        if mayEnd then isEarly = true
        if isRepeated then isOther = true

      /** `isRepeated` is set for code that may run several times or later, and `mayEnd` for code that may not run. */
      def visit(part: Any, mayEnd: Boolean, isRepeated: Boolean): Unit =
        def go(parts: Any*): Unit = parts.foreach(visit(_, mayEnd, isRepeated))
        def repeated(parts: Any*): Unit = parts.foreach(visit(_, mayEnd, isRepeated = true))
        def maybe(parts: Any*): Unit = parts.foreach(visit(_, mayEnd = true, isRepeated))
        part match
          case Expr.Call(function, _, Some(Expr.Read(`self`)), args, _) =>
            if function.name != "_expected" then
              passing(function) match
                case Passing.Never => isOther = true
                case found         => pass(mayEnd || found == Passing.Early, isRepeated)
            go(args)
          case Expr.ForEach(_, values, body, goesOn) =>
            values match
              case Expr.Read(`self`) => pass(mayEnd || goesOn.isDefined, isRepeated)
              case other             => go(other)
            repeated(body, goesOn)
          case Expr.Read(`self`)                 => isOther = true
          case Expr.While(condition, body)       => repeated(condition, body)
          case Expr.Lambda(_, body)              => repeated(body)
          case Expr.FillArray(_, size, _, value) =>
            go(size)
            repeated(value)
          case Expr.If(condition, thenBranch, elseBranch) =>
            go(condition)
            maybe(thenBranch, elseBranch)
          case Expr.Match(value, cases) =>
            go(value)
            maybe(cases)
          case Expr.Both(left, right) =>
            go(left)
            maybe(right)
          case Expr.Either(left, right) =>
            go(left)
            maybe(right)
          case _: (Type | Signature | DataCase | Parameter | Variable) => ()
          case parts: Iterable[?] => parts.foreach(go(_))
          case part: Product      => part.productIterator.foreach(go(_))
          case _                  => ()

      visit(method.body, mayEnd = false, isRepeated = false)
      if isOther || passes != 1 then Passing.Never else if isEarly then Passing.Early else Passing.Whole

/** What functions do besides giving a result. */
private final class Effects(functions: List[core.Function], externals: List[core.External]):
  private val inC = externals.map(function => function.name -> function.effects).toMap
  private def has(name: String, effects: Effect*): Boolean = inC.get(name).exists(found => effects.exists(found))
  private val byName = functions.map(function => function.name -> function).toMap
  private val changing = mutable.Map.empty[String, Boolean]
  private val ending = mutable.Map.empty[String, Boolean]

  /** Whether a function itself changes data that exists outside of it, or asks whether data still exists. */
  def changesData(name: String): Boolean = byName.get(name).exists(function => changing.getOrElseUpdate(name, {
    val own = mutable.Set.empty[String]
    def isOwn(place: Core): Boolean = place match
      case Core.Local(array) => own(array)
      case _                 => false
    def look(expr: Core): Boolean =
      expr match
        case Core.Let(array, _: Core.NewArray, _) => own += array
        case _                                    => ()
      (expr match
        case Core.SetElement(place, _, _) => !isOwn(place)
        case Core.Put(place, _, _)        => !isOwn(place)
        case Core.Take(place, _)          => !isOwn(place)
        case Core.Resize(place, _)        => !isOwn(place)
        case _: (Core.Store | Core.AppendTo | Core.Share | Core.Exists) => true
        case _ => false
      ) || expr.parts.exists(look)
    look(function.body)
  }))

  /** Whether a function surely ends and gives a result. */
  def alwaysEnds(name: String): Boolean = ending.get(name) match
    case Some(answer) => answer
    case None =>
      ending(name) = false // for a function that calls itself
      val answer = byName.get(name).fold(has(name, Effect.Ends))(function => ends(function.body))
      ending(name) = answer
      answer

  /** Whether a function of the library can stop the program. Its own loops end. The functions in
    * `written` are those of the program, so they can also go on forever. `except` are known already.
    */
  def canStop(name: String, written: collection.Set[String], except: Set[String]): Boolean =
    val seen = mutable.Set.from(except)
    def isStopping(name: String): Boolean = seen.add(name) && {
      if written(name) then !alwaysEnds(name)
      else byName.get(name).fold(!has(name, Effect.Ends, Effect.Runs))(function => look(function.body))
    }
    def look(expr: Core): Boolean = (expr match
      case _: (Core.Checked | Core.Stop | Core.StopAtIndex) => true
      case Core.Call(name, _)                               => isStopping(name)
      case _                                                => false
    ) || expr.parts.exists(look)
    isStopping(name)

  private def ends(expr: Core): Boolean =
    (expr match
      case _: (Core.While | Core.Checked | Core.Stop | Core.StopAtIndex) => false
      case Core.Call(name, _) => alwaysEnds(name)
      case _                  => true
    ) && expr.parts.forall(ends)
