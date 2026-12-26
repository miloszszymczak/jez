package jez.core

import scala.collection.mutable

/** Reads the fields of a record before a new record of the same type is made from them.
  *
  * `state.copy(items = state.items.append(1))` reads the fields of `state` one by
  * one, and until the last one, `state` still refers to all of them. So `append`
  * would have to copy the items. With names for all fields that come first,
  * `Counting` can take `state` apart: each field moves to its name, and `append`
  * gets the only reference.
  *
  * `isObserved` says for which types a program can notice how long a local keeps its value.
  */
private final class Parting(program: Program, isObserved: Type => Boolean):
  private val quickTypes = QuickTypes(program)
  private var names = 0

  /** Changes a function. What gives a variable a new value from its old one waits until `Counting` has taken the old value out. */
  def change(function: Function): Function =
    val types = quickTypes.localsOf(function)
    val fixed = Parting.fixedIn(function)
    function.copy(body = change(function.body, types.get, fixed, isWaiting = (name, value) => types.get(name).exists(program.isCounted) && Parting.reads(value, name)))

  /** `fixed` says which locals never change. */
  def change(expr: Expr, types: String => Option[Type], fixed: String => Boolean, isWaiting: (String, Expr) => Boolean = (_, _) => false): Expr =
    val own = mutable.Map.empty[String, Type]
    def typeOf(name: String): Option[Type] = own.get(name).orElse(types(name))
    def isFixed(name: String): Boolean = own.contains(name) || fixed(name)

    /** The layouts of the records that `expr` surely makes, one step after the other. */
    def made(expr: Expr): List[String] = expr match
      case Expr.Let(_, value, body)   => made(value) ++ made(body)
      case Expr.Then(first, second)   => made(first) ++ made(second)
      case Expr.Make(name, _, fields) => name :: fields.flatMap(made)
      case _                          => Nil

    def fieldsOf(expr: Expr, name: String): Set[Int] = expr match
      case Expr.Field(Expr.Local(`name`), 0, index) => Set(index)
      case other                                    => other.parts.flatMap(fieldsOf(_, name)).toSet
    /** Whether something reads the local, but not only a field of it. */
    def isReadWhole(expr: Expr, name: String): Boolean = expr match
      case Expr.Field(Expr.Local(`name`), 0, _) => false
      case Expr.Local(other)                    => other == name
      case other                                => other.parts.exists(isReadWhole(_, name))
    def isBound(expr: Expr, name: String): Boolean = expr match
      case Expr.Let(`name`, _, _) => true
      case other                  => other.parts.exists(isBound(_, name))

    def localsRead(expr: Expr): Set[String] = expr match
      case Expr.Field(Expr.Local(name), 0, _) => Set(name)
      case other                              => other.parts.flatMap(localsRead).toSet

    /** Whether values of the type are records that hold references, so that taking them apart can help. */
    def isRecord(tpe: Type): Boolean = tpe match
      case Type.Data(name) => program.isCounted(tpe) && program.layout(name).exists(_.cases.length == 1)
      case _               => false

    /** Names the fields of the records that `expr` makes others of the same type from. `isStart` is false in the middle of its steps. */
    def visit(expr: Expr, isStart: Boolean): Expr =
      val sources =
        for
          tpe <- if isStart then made(expr).distinct else Nil
          layout <- program.layout(tpe).toList if isRecord(Type.Data(tpe))
          name <- localsRead(expr).toList.sorted
          if isFixed(name) && typeOf(name).contains(Type.Data(tpe)) && !isBound(expr, name) && !isReadWhole(expr, name)
        yield name -> layout
      sources match
        case (name, layout) :: _ =>
          val fields = fieldsOf(expr, name).toList.sorted.map { index =>
            names += 1
            val field = s".field.$names"
            own(field) = layout.cases.head(index)
            index -> field
          }
          val known = fields.toMap
          def named(part: Expr): Expr = part match
            case Expr.Field(Expr.Local(`name`), 0, index) => Expr.Local(known(index))
            case other                                    => other.mapParts(named)
          val body = visit(withoutCopies(named(expr)), isStart = true)
          fields.foldRight(body) { case ((index, field), rest) => Expr.Let(field, Expr.Field(Expr.Local(name), 0, index), rest) }
        case Nil =>
          expr match
            case Expr.Let(name, value, body) =>
              // From here on, the steps can use the new name too.
              Expr.Let(name, visit(value, isStart = true), visit(body, isStart = typeOf(name).exists(tpe => isRecord(tpe) && made(body).exists(name => tpe == Type.Data(name)))))
            case Expr.Then(first, second)                         => Expr.Then(visit(first, isStart = true), visit(second, isStart = false))
            case Expr.Assign(name, value) if isWaiting(name, value) => expr
            case other                                            => other.mapParts(visit(_, isStart = true))

    /** Leaves out names that only stand for another local. */
    def withoutCopies(expr: Expr): Expr = expr match
      case Expr.Let(name, value, body) =>
        withoutCopies(value) match
          case Expr.Local(other) if isFixed(other) && (name.startsWith(".") || !typeOf(other).forall(isObserved)) => withoutCopies(Parting.reading(body, name, other))
          case simple                                                      => Expr.Let(name, simple, withoutCopies(body))
      case other => other.mapParts(withoutCopies)

    visit(withoutCopies(expr), isStart = true)

private object Parting:

  /** The locals of a function that no `Assign` changes. */
  def fixedIn(function: Function): Set[String] =
    val fixed = mutable.Set.from(function.params.map(_.name))
    def visit(expr: Expr): Unit =
      expr match
        case Expr.Let(name, _, _) => fixed += name
        case _                    => ()
      expr.parts.foreach(visit)
    visit(function.body)
    fixed.toSet

  def reads(expr: Expr, name: String): Boolean =
    def visit(part: Any): Boolean = part match
      case Expr.Local(`name`) => true
      case expr: Expr         => expr.productIterator.exists(visit)
      case parts: List[?]     => parts.exists(visit)
      case _                  => false
    visit(expr)

  /** Makes an expression read the local `to` instead of `from`. */
  def reading(expr: Expr, from: String, to: String): Expr =
    def change(part: Expr): Expr = part match
      case Expr.Local(name) => Expr.Local(if name == from then to else name)
      case other            => other.mapParts(change)
    change(expr)
