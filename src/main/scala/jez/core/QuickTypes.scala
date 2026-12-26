package jez.core

import scala.collection.mutable

/** Finds the types of expressions without checking them, which is enough for most. */
private[core] final class QuickTypes(program: Program):
  private val results = (program.functions.map(f => f.name -> f.result) ++ program.externals.map(e => e.name -> e.result)).toMap

  /** The type of an expression, as far as this can tell without looking at everything. */
  def of(expr: Expr, locals: String => Option[Type]): Option[Type] = expr match
    case Expr.Local(name)             => locals(name)
    case Expr.Global(_, tpe)          => Some(tpe)
    case Expr.UnitConst               => Some(Type.Unit)
    case Expr.BoolConst(_)            => Some(Type.Bool)
    case Expr.Int32Const(_)           => Some(Type.Int32)
    case Expr.IntConst(_)             => Some(Type.Int64)
    case Expr.Float32Const(_)         => Some(Type.Float32)
    case Expr.Float64Const(_)         => Some(Type.Float64)
    case Expr.TextConst(_)            => Some(Type.Text)
    case Expr.Let(_, _, body)         => of(body, locals)
    case Expr.LetMutable(_, _, body)  => of(body, locals)
    case Expr.Then(_, second)         => of(second, locals)
    case Expr.If(_, yes, no)          => of(yes, locals).orElse(of(no, locals))
    case Expr.Binary(op, left, right) => if op.isComparison then Some(Type.Bool) else of(left, locals).orElse(of(right, locals))
    case Expr.Checked(_, left, right, _) => of(left, locals).orElse(of(right, locals))
    case Expr.Convert(_, to, _)       => Some(to)
    case _: (Expr.MatchingBytes | Expr.TrailingZeros) => Some(Type.Int32)
    case Expr.Bits(_)                 => Some(Type.Int64)
    case Expr.Call(name, _)           => results.get(name)
    case Expr.Make(layout, _, _)      => Some(Type.Data(layout))
    case Expr.NewArray(element, _, _) => Some(Type.Array(element))
    case Expr.Field(place, caseIndex, index) => fieldOf(place, caseIndex, index, locals)
    case Expr.Load(place, caseIndex, index)  => fieldOf(place, caseIndex, index, locals)
    case Expr.Element(place, _)       => of(place, locals).collect { case Type.Array(element) => element }
    case Expr.Length(_) | Expr.ByteLength(_) | Expr.ByteAt(_, _) | Expr.CaseOf(_) => Some(Type.Int32)
    case _: (Expr.Same | Expr.IsOnly) => Some(Type.Bool)
    case Expr.AddressOf(_)            => Some(Type.Int64)
    case Expr.Take(place, _)          => of(place, locals).collect { case Type.Array(element) => element }
    case Expr.WeakTo(place)           => of(place, locals).collect { case Type.Data(name) => Type.Weak(name) }
    case Expr.WeakToNothing(layout)   => Some(Type.Weak(layout))
    case Expr.Exists(_)               => Some(Type.Bool)
    case Expr.Strong(place)           => of(place, locals).collect { case Type.Weak(name) => Type.Data(name) }
    case Expr.Return(_, tpe)          => Some(tpe)
    case _                            => None

  private def fieldOf(place: Expr, caseIndex: Int, index: Int, locals: String => Option[Type]): Option[Type] =
    of(place, locals).collect { case Type.Data(name) => program.layout(name).get.cases(caseIndex)(index) }

  /** The types of the parameters and the locals of a function, as far as they can be told. */
  def localsOf(function: Function): collection.Map[String, Type] =
    val found = mutable.Map.from(function.params.map(p => p.name -> p.tpe))
    def visit(expr: Expr): Unit = expr match
      case Expr.Let(name, value, body)        => bind(name, value, body)
      case Expr.LetMutable(name, value, body) => bind(name, value, body)
      case Expr.Open(data, caseIndex, names, body, _) =>
        for (name, index) <- names; tpe <- fieldOf(Expr.Local(data), caseIndex, index, found.get) do found(name) = tpe
        visit(body)
      case _ => expr.parts.foreach(visit)
    def bind(name: String, value: Expr, body: Expr): Unit =
      visit(value)
      of(value, found.get).foreach(found(name) = _)
      visit(body)
    visit(function.body)
    found

  /** Whether an expression itself, and not one inside it, can change which references an array or an object holds. */
  def changesReferences(expr: Expr, locals: String => Option[Type]): Boolean = expr match
    case Expr.Store(place, caseIndex, index, _) => !fieldOf(place, caseIndex, index, locals).exists(!program.isCounted(_))
    case Expr.SetElement(place, _, _)           => !of(Expr.Element(place, Expr.Int32Const(0))(), locals).exists(!program.isCounted(_))
    case _: (Expr.Append | Expr.AppendTo | Expr.Take | Expr.Put | Expr.Resize) => true
    case _ => false
