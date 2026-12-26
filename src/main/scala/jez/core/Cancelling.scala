package jez.core

import scala.collection.mutable

/** Makes the work of a cancelled `Future` end wherever it waits.
  *
  * A function that can wait gives back either its result or that it was
  * cancelled. Its callers then return at once too, so the work ends like a
  * function with a `Return`, and everything that it holds is freed.
  *
  * Some functions of the library move elements out of an array for a while, or
  * make room for some that come later. Nothing can free such an array in
  * between, so they hold off the cancelling until they are done.
  */
object Cancelling:

  val isCancelled = "jez_is_cancelled"
  val hold = "jez_hold_cancel"
  val release = "jez_release_cancel"

  def insert(program: Program): Program =
    if program.taskRunner.isEmpty then program else ProgramCancelling(program).insert()

private final class ProgramCancelling(program: Program):
  import Cancelling.*

  private val byName = program.functions.map(f => f.name -> f).toMap
  private val externals = program.externals.filter(_.waits).map(_.name).toSet
  private val quickTypes = QuickTypes(program)
  private val callees = program.functions.map(f => f.name -> Ownership.callees(f.body)).toMap

  /** The functions that something else than the program's own code calls. They have to keep their results. */
  private val roots = program.taskRunner.toSet + program.entry ++ program.globals.map(_.start)

  /** The functions that wait or that call one that does, with those that hold off the cancelling. */
  private val (waiting, holding) =
    val callers = callees.toList.flatMap((name, all) => all.map(_ -> name)).groupMap(_._1)(_._2)
    val found = mutable.Set.empty[String]
    val holding = mutable.Set.empty[String]
    val queue = mutable.Queue.from(externals)
    while queue.nonEmpty do
      for caller <- callers.getOrElse(queue.dequeue(), Nil) if !found(caller) && !holding(caller) do
        if hasGaps(byName(caller)) then holding += caller
        else
          found += caller
          queue += caller
    (found.toSet, holding.toSet)

  private val layouts = mutable.LinkedHashMap.empty[Type, Layout]
  private var names = 0

  def insert(): Program =
    val functions = program.functions.flatMap { function =>
      if holding(function.name) then List(function.copy(body = held(function)))
      else if !waiting(function.name) then List(function)
      else
        val outcome = outcomeOf(function.result)
        val changed = Function(inner(function.name), function.params, Type.Data(outcome), Expr.Make(outcome, 0, List(change(function.body, Some(outcome)))))
        val args = function.params.map(p => Expr.Local(p.name))
        if !roots(function.name) then List(changed)
        // This is where cancelled work ends.
        else if program.taskRunner.contains(function.name) then List(changed, function.copy(body = Expr.Then(Expr.Call(changed.name, args), Expr.UnitConst)))
        else List(changed, function.copy(body = change(Expr.Call(function.name, args), None)))
    }
    program.copy(
      functions = functions,
      layouts = program.layouts ++ layouts.values,
      externals = program.externals ++ List(External(isCancelled, Nil, Type.Bool), External(hold, Nil, Type.Unit), External(release, Nil, Type.Unit))
    )

  private def inner(name: String): String = if roots(name) then s"$name (waits)" else name

  /** Whether an array can have elements that are not set while the function runs. */
  private def hasGaps(function: Function): Boolean =
    val locals = quickTypes.localsOf(function)
    def isCounted(array: Expr) = !quickTypes.of(Expr.Element(array, Expr.Int32Const(0))(), locals.get).exists(!program.isCounted(_))
    def find(expr: Expr): Boolean = (expr match
      case Expr.Take(place, _)   => isCounted(place)
      case Expr.Resize(place, _) => isCounted(place)
      case _                     => false
    ) || expr.parts.exists(find)
    find(function.body)

  /** Data that holds the result of a function, or nothing if it was cancelled. */
  private def outcomeOf(result: Type): String =
    layouts.getOrElseUpdate(result, Layout(s".waited ${layouts.size}", List(List(result), Nil), boxed = false)).name

  private def held(function: Function): Expr =
    def finished(value: Expr): Expr =
      val name = newName()
      Expr.Let(name, value, Expr.Then(Expr.Call(release, Nil), Expr.Local(name)))
    def releasing(expr: Expr): Expr = expr match
      case Expr.Return(value, tpe) => Expr.Return(finished(releasing(value)), tpe)
      case other                   => other.mapParts(releasing)
    Expr.Then(Expr.Call(hold, Nil), finished(releasing(change(function.body, None))))

  /** Changes the calls that can wait. `outcome` is what the function gives back, unless nothing can end it early. */
  private def change(expr: Expr, outcome: Option[String]): Expr =
    val changed = expr.mapParts(change(_, outcome))
    def cancelled(tpe: Type): Option[Expr] = outcome.map(layout => Expr.Return(Expr.Make(layout, 1, Nil), tpe))
    changed match
      case Expr.Return(value, tpe) => outcome.fold(changed)(layout => Expr.Return(Expr.Make(layout, 0, List(value)), tpe))
      case Expr.Call(name, args) if waiting(name) =>
        val tpe = byName(name).result
        val (found, value) = (newName(), newName())
        val isFinished = Expr.Binary(BinaryOp.Equal, Expr.CaseOf(Expr.Local(found)), Expr.Int32Const(0))
        val result = Expr.Let(value, Expr.Field(Expr.Local(found), 0, 0), Expr.Local(value))
        val goesOn = cancelled(tpe).fold(Expr.Then(Expr.If(isFinished, Expr.UnitConst, Expr.Stop("jez has a mistake: this can't be cancelled")), result))(Expr.If(isFinished, result, _))
        Expr.Let(found, Expr.Call(inner(name), args), goesOn)
      case Expr.Call(name, _) if externals(name) =>
        val tpe = program.externals.find(_.name == name).get.result
        cancelled(tpe).fold(changed) { result =>
          val value = newName()
          Expr.Let(value, changed, Expr.If(Expr.Call(isCancelled, Nil), result, Expr.Local(value)))
        }
      case _ => changed

  private def newName(): String =
    names += 1
    s".wait.$names"
