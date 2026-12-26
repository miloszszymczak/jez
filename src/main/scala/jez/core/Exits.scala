package jez.core

import java.util.IdentityHashMap

import scala.collection.mutable

/** Rewrites functions so that no `Return` is left, and each function ends at its end.
  *
  * What would run after an expression that can return moves into the branches
  * that go on. If several branches go on, they first give a value that tells
  * whether to go on. A loop keeps such a value in a variable, and stops when it
  * is set. LLVM turns all of this into jumps again. Counting references then
  * needs no rules for leaving a function early.
  */
object Exits:

  def remove(program: Program): Program =
    val layouts = mutable.LinkedHashMap.empty[(Type, Type), Layout]

    /** Data that holds either a value to go on with or the result of the function. */
    def outcome(value: Type, result: Type): String =
      layouts.getOrElseUpdate((value, result), Layout(s".outcome ${layouts.size}", List(List(value), List(result)), boxed = false)).name

    lazy val quickTypes = QuickTypes(program)
    val functions = program.functions.map { function =>
      if FunctionExits.returns(function.body) then FunctionExits(quickTypes, function, outcome).remove() else function
    }
    program.copy(functions = functions, layouts = program.layouts ++ layouts.values)

private object FunctionExits:
  def returns(expr: Expr): Boolean = expr.isInstanceOf[Expr.Return] || expr.parts.exists(returns)

  /** What to do with the value of an expression. If `isCopyable` is set, `use` can
    * be called for several values, because it binds no names and makes little code.
    */
  private final case class Next(use: Expr => Expr, isCopyable: Boolean = false)

  /** For an expression whose value is also that of the function. */
  private val done = Next(identity, isCopyable = true)

private final class FunctionExits(quickTypes: QuickTypes, function: Function, outcome: (Type, Type) => String):
  import FunctionExits.{Next, done}

  private val locals = quickTypes.localsOf(function)
  private val newTypes = mutable.Map.empty[String, Type]
  private val mutableLocals = mutable.Set.empty[String]
  private val returning = IdentityHashMap[Expr, Boolean]()
  private var names = 0

  def remove(): Function =
    findMutable(function.body)
    function.copy(body = continue(function.body, function.result)(done))

  private def findMutable(expr: Expr): Unit =
    expr match
      case Expr.LetMutable(name, _, _) => mutableLocals += name
      case _                           => ()
    expr.parts.foreach(findMutable)

  private def returns(expr: Expr): Boolean =
    if returning.containsKey(expr) then returning.get(expr)
    else
      val result = expr.isInstanceOf[Expr.Return] || expr.parts.exists(returns)
      returning.put(expr, result)
      result

  /** Whether the evaluation surely ends in a `Return`. */
  private def alwaysReturns(expr: Expr): Boolean = returns(expr) && (expr match
    case Expr.Return(_, _)           => true
    case Expr.If(condition, yes, no) => alwaysReturns(condition) || alwaysReturns(yes) && alwaysReturns(no)
    case Expr.While(_, _)            => false
    case other                       => other.parts.exists(alwaysReturns)
  )

  /** Evaluates `expr` and gives its value to `next`, unless the evaluation
    * returns before. `result` is the type of what `next` and a `Return` give.
    */
  private def continue(expr: Expr, result: Type)(next: Next): Expr =
    if !returns(expr) then next.use(expr)
    else
      expr match
        case Expr.Return(value, _) => continue(value, result)(done)
        // What a variable refers to may only live until the end of its block.
        case (_: Expr.Let | _: Expr.LetMutable) if !next.isCopyable && isVariable(expr) => separately(expr, result)(next)
        case Expr.Let(name, value, body) =>
          continue(value, result)(Next(found => Expr.Let(name, found, continue(body, result)(next))))
        case Expr.LetMutable(name, value, body) =>
          continue(value, result)(Next(found => Expr.LetMutable(name, found, continue(body, result)(next))))
        case Expr.Then(first, second) =>
          continue(first, result)(Next(found => Expr.Then(found, continue(second, result)(next))))
        case Expr.If(condition, yes, no) =>
          continue(condition, result)(Next { test =>
            if !returns(yes) && !returns(no) then next.use(Expr.If(test, yes, no))
            else if next.isCopyable || alwaysReturns(yes) || alwaysReturns(no) then
              Expr.If(test, continue(yes, result)(next), continue(no, result)(next))
            else separately(Expr.If(test, yes, no), result)(next)
          })
        case original @ Expr.While(condition, body) => loop(original, condition, body, result)(next)
        case other                       => inOrder(other, result)(next)

  /** Whether an expression names a value whose name comes from the source, and can return after that. */
  private def isVariable(expr: Expr): Boolean = expr match
    case Expr.Let(name, _, body)        => !name.startsWith(".") && returns(body)
    case Expr.LetMutable(name, _, body) => !name.startsWith(".") && returns(body)
    case _                              => false

  /** Finishes an expression before `next` runs. */
  private def separately(expr: Expr, result: Type)(next: Next): Expr =
    val layout = outcome(typeOf(expr), result)
    val name = newName(Type.Data(layout))
    val finished =
      continue(wrapping(expr, layout), Type.Data(layout))(Next(found => Expr.Make(layout, 0, List(found)), isCopyable = true))
    val local = Expr.Local(name)
    Expr.Let(name, finished, Expr.If(goesOn(local), next.use(Expr.Field(local, 0, 0)), Expr.Field(local, 1, 0)))

  private def loop(original: Expr.While, condition: Expr, body: Expr, result: Type)(next: Next): Expr =
    val layout = outcome(Type.Unit, result)
    val name = newName(Type.Data(layout))
    val local = Expr.Local(name)
    mutableLocals += name

    /** Runs a part of the loop, which stops the loop instead of returning. */
    def inside(expr: Expr): Expr =
      def change(part: Expr): Expr = part match
        case Expr.Return(value, tpe) => Expr.Return(Expr.Assign(name, Expr.Make(layout, 1, List(change(value)))), tpe)
        case other                   => if returns(other) then other.mapParts(change) else other
      continue(change(expr), Type.Unit)(done)

    val running =
      if !returns(condition) then
        Expr.While(Expr.If(goesOn(local), condition, Expr.BoolConst(false)), inside(Expr.Then(body, Expr.UnitConst)))(original.place)
      else
        val goes = newName(Type.Bool)
        mutableLocals += goes
        val round = Expr.If(condition, Expr.Then(body, Expr.UnitConst), Expr.Assign(goes, Expr.BoolConst(false)))
        Expr.LetMutable(goes, Expr.BoolConst(true), Expr.While(Expr.If(goesOn(local), Expr.Local(goes), Expr.BoolConst(false)), inside(round))(original.place))
    Expr.LetMutable(
      name,
      Expr.Make(layout, 0, List(Expr.UnitConst)),
      Expr.Then(running, Expr.If(goesOn(local), next.use(Expr.UnitConst), Expr.Field(local, 1, 0)))
    )

  /** Makes each `Return` give an outcome. */
  private def wrapping(expr: Expr, layout: String): Expr = expr match
    case Expr.Return(value, tpe) => Expr.Return(Expr.Make(layout, 1, List(wrapping(value, layout))), tpe)
    case other                   => if returns(other) then other.mapParts(wrapping(_, layout)) else other

  private def goesOn(outcome: Expr): Expr = Expr.Binary(BinaryOp.Equal, Expr.CaseOf(outcome), Expr.Int32Const(0))

  /** An expression that evaluates its parts from first to last. Those before the
    * last one that can return get names, so that they still come first.
    */
  private def inOrder(expr: Expr, result: Type)(next: Next): Expr =
    val parts = expr.parts
    val last = parts.lastIndexWhere(returns)
    def evaluate(index: Int, before: Vector[Expr]): Expr =
      if index > last then
        val changed = (before ++ parts.drop(index)).iterator
        next.use(expr.mapParts(_ => changed.next()))
      else
        continue(parts(index), result)(Next { found =>
          if isStable(found) then evaluate(index + 1, before :+ found)
          else
            val name = newName(typeOf(parts(index)))
            Expr.Let(name, found, evaluate(index + 1, before :+ Expr.Local(name)))
        })
    evaluate(0, Vector.empty)

  /** Whether an expression has the same value later. */
  private def isStable(expr: Expr): Boolean = expr match
    case Expr.Local(name)        => !mutableLocals(name)
    case Expr.Field(place, _, _) => isStable(place)
    case _: Expr.Global          => true
    case Expr.UnitConst | Expr.BoolConst(_) | Expr.Int32Const(_) | Expr.IntConst(_) | Expr.Float32Const(_) | Expr.Float64Const(_) |
        Expr.TextConst(_) =>
      true
    case _ => false

  private def typeOf(expr: Expr): Type =
    quickTypes.of(expr, name => newTypes.get(name).orElse(locals.get(name))).getOrElse(Type.Unit)

  private def newName(tpe: Type): String =
    names += 1
    val name = s".exit.$names"
    newTypes(name) = tpe
    name
