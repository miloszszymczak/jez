package jez.typed

import java.util.IdentityHashMap

import jez.syntax
import jez.syntax.Span

/** What only the operations of a `Dataset` add to a `Scope`. */
private enum RowScope:
  /** In `agg`, where functions such as `max` go through the rows of a group. */
  case InAgg(aggregates: Aggregates)

  /** In `map`, where they can go through a window. */
  case InMap(windows: Windows)

  /** In `agg` of a query, where they are the database's. */
  case InQuery(groups: SqlQueries.Groups)

/** The functions that an `agg` or a window needs. `states` hold what they know about the rows so far. */
private final class Aggregates(val element: Type, val names: Datasets.Names, val scope: Scope):
  var states: List[Aggregates.State] = Nil

private object Aggregates:
  /** `first` makes a state from a row, and `next` a new one from `variable` and another row.
    * `merge` makes one from the states of some rows and of those after them, if that gives exactly the same.
    */
  final case class State(variable: Variable, first: Datasets.OnRow, next: Datasets.OnRow, merge: Option[Merge])

  /** `wraps` says that it is only the same if calculations wrap around. Others can stop the program at another row. */
  final case class Merge(wraps: Boolean, merged: (Expr, Expr) => Expr)

/** The windows in one `map`. */
private final class Windows(val element: Type, val names: Datasets.Names, val scope: Scope):
  val columns: Variable = Variable("columns", Type.Data(DataType.Columns, List(element)), mutable = false)
  val size: Variable = Variable("size", Type.Int, mutable = false)

  /** The order of each different window. */
  var orders: List[(syntax.Expr, Variable, Expr)] = Nil

  /** A variable that stands for the result in the current row, and the results of all rows. */
  var results: List[(Variable, Expr)] = Nil

private object Datasets:

  /** What columns are called, each with the fields that lead to it from a row. */
  type Names = List[(String, List[Int])]

  /** Code that uses a row. */
  final case class OnRow(row: Variable, body: Expr)

  val operations: Set[String] = Set("filter", "where", "map", "groupBy", "sorted", "join", "leftJoin", "collect", "take", "top", "agg", "toMap", "writeCsv", "writeJsonl", "writeAvro")

  /** The operations that go through the rows once. */
  val chunkedOperations: Set[String] = operations - "sorted" - "toMap"
  val aggregates: Set[String] = Set("count", "sum", "min", "max", "avg", "countDistinct", "first", "last", "approxCountDistinct", "approxQuantile", "approxTop")

  /** The package with the functions behind those that estimate. */
  val sketches: List[String] = List("jez", "sketches")
  val windowOnly: Set[String] = Set("rowNumber", "rank", "lag", "lead")

  /** What else a program can use on a `Dataset`. */
  val visible: Set[String] = operations ++ Set(
    "size", "isEmpty", "nonEmpty", "head", "headOption", "foreach", "toVector", "toList", "toArray", "toSet", "toDataset"
  )

  def isChunked(tpe: Type): Boolean = tpe.known match
    case Type.Data(DataType.ChunkedDataset | DataType.ChunkedGroups, _)       => true
    case Type.Data(DataType.Option | DataType.Result, List(value, _*)) => isChunked(value)
    case _                                                                    => false

  /** Says what to use in place of a member that needs all rows. */
  def needsAll(tpe: Type, name: String): Option[String] =
    def instead(what: String) = Some(s"'$name' needs all rows at once, which a ChunkedDataset doesn't have. $what")
    tpe.known match
      case Type.Data(DataType.ChunkedGroups, _) if name == "toMap" => instead("Use 'agg', or 'collect()' before 'groupBy'")
      case Type.Data(DataType.ChunkedDataset, _) if !chunkedOperations(name) =>
        name match
          case "sorted"                                                                  => instead("Use 'top(n, ...)', or 'collect()' first")
          case "head" | "headOption" | "isEmpty" | "nonEmpty"                            => instead("Use 'take(1).collect()' first")
          case "toMap" | "parallel"                                                      => instead("Use 'collect()' first")
          case _ if visible(name) || Members.method(DataType.Dataset.self, name).isDefined && !name.startsWith("_") => instead("Use 'collect()' first, or 'take(n).collect()' for the first rows")
          case _ => None
      case _ => None

  /** The parts of `Window.partitionBy(...).orderBy(...)`, or nothing if this is something else. */
  def window(expr: syntax.Expr): Option[(List[syntax.Argument], List[syntax.Argument])] = expr match
    case syntax.Expr.Call(syntax.Expr.Select(syntax.Expr.Name("Window"), "partitionBy"), parts) => Some((parts, Nil))
    case syntax.Expr.Call(syntax.Expr.Select(syntax.Expr.Name("Window"), "orderBy"), order)     => Some((Nil, order))
    case syntax.Expr.Call(syntax.Expr.Select(before, "orderBy"), order) => window(before).collect { case (parts, Nil) => (parts, order) }
    case _ => None

  def bare(value: syntax.Expr): syntax.Argument = syntax.Argument(None, value, spread = false)(using value.span)

/** Types the operations of a `Dataset`. In their arguments, the names of columns
  * stand for the values in a row. The library gets functions that take all
  * columns and the index of a row, so only the columns that are used are read.
  */
private final class Datasets(bodies: Bodies, typer: Typer, errors: Errors, inference: Inference):
  import Datasets.*

  /** The names that `agg` and `map` gave to the columns of a dataset, and the
    * dataset of pairs behind the result of `agg`, whose first part are the keys.
    */
  private final class Known(val names: Option[Names], val keyed: Option[Expr])
  private val known = IdentityHashMap[AnyRef, Known]()

  /** The names of the rows and the keys of the result of `groupBy`. */
  private[typed] val groups = IdentityHashMap[AnyRef, (Names, Names)]()

  private def origin(value: Expr): AnyRef = value match
    case Expr.Read(variable) => variable
    case _                   => value

  /** Lets a variable stand for a value that more is known about. Returns what to define before it, and the value. */
  def define(variable: Variable, value: Expr): (List[Statement], Expr) =
    Option(groups.get(origin(value))).foreach(groups.put(variable, _))
    Option(known.get(origin(value))) match
      case Some(found) if !variable.mutable =>
        found.keyed match
          case Some(_: Expr.Read) =>
            known.put(variable, found)
            (Nil, value)
          case Some(keyed) =>
            val hidden = Variable("keyed", keyed.tpe, mutable = false)
            known.put(variable, Known(found.names, Some(Expr.Read(hidden))))
            (List(Statement.Define(hidden, keyed)), withoutKey(Expr.Read(hidden)))
          case None =>
            known.put(variable, found)
            (Nil, value)
      case _ => (Nil, value)

  /** Lets the value inside of a `Result` have the names that are known for the `Result`. */
  def keepNames(from: Expr, to: Expr): Expr =
    if to != Expr.Invalid then
      Option(known.get(origin(from))).filter(_.keyed.isEmpty).foreach(known.put(origin(to), _))
    to

  // Names

  private[typed] def namesOf(data: Expr, element: Type): Names =
    Option(known.get(origin(data))).flatMap(_.names).getOrElse(columnNames(element))

  /** The fields of a record. The pairs that `join` makes have the fields of both records. */
  private def columnNames(element: Type): Names = element.known match
    case Type.Data(definition, args) if definition.isTuple =>
      args.zipWithIndex.flatMap((part, index) => if isRecord(part) then under(index, columnNames(part)) else Nil)
    case Type.Data(definition, _) if isRecord(element) => definition.cases.head.parameters.zipWithIndex.map((field, index) => field.name -> List(index))
    case _                                             => Nil

  private def isRecord(tpe: Type): Boolean = tpe.known match
    case Type.Data(definition, _) => definition.isRecord && !definition.isLibrary
    case _                        => false

  private[typed] def under(index: Int, names: Names): Names = names.map((name, path) => name -> (index :: path))

  private def at(value: Expr, path: List[Int]): Expr = path.foldLeft(value) { (value, index) =>
    val Type.Data(definition, args) = value.tpe.known: @unchecked
    val record = definition.cases.head
    Expr.Field(value, record, index, record.fieldTypes(args)(index))
  }

  private[typed] def entries(row: Expr, names: Names): Map[String, Entry] =
    names.groupBy(_._1).map {
      case (name, List((_, path))) => name -> Entry.Column(at(row, path))
      case (name, _)               => name -> Entry.Unusable(s"several columns are called '$name'. Write a function, such as '_[0].$name' for the first one")
    }

  /** Code in an argument can use changeable variables from outside, but not change them, just as in a function value. */
  private[typed] def inside(scope: Scope): Scope =
    val changeable = scope.names.values.collect { case Entry.Defined(variable) if variable.mutable => variable }.toSet
    scope.copy(outside = scope.outside ++ changeable, ending = None, rows = None)

  // Code on rows

  private def isFunction(expr: syntax.Expr, names: Names, scope: Scope): Boolean = expr match
    case _: (syntax.Expr.Lambda | syntax.Expr.ShortLambda | syntax.Expr.MatchLambda) => true
    case syntax.Expr.Block(List(only: syntax.Expr))                                => isFunction(only, names, scope)
    case syntax.Expr.Name(name) if !names.exists(_._1 == name) =>
      scope.names.get(name) match
        case Some(Entry.Defined(variable)) => variable.tpe.known.isInstanceOf[Type.Function]
        case Some(_: Entry.Function)       => true
        case Some(_)                       => false
        case None                          => bodies.isFunctionName(name, expr.span)
    case _ => false

  /** Types an argument that is evaluated for each row. It is an expression with columns, or a function of a row. */
  private[typed] def onRow(expr: syntax.Expr, element: Type, names: Names, needed: Option[Type], scope: Scope): OnRow =
    if isFunction(expr, names, scope) then
      val result = needed.getOrElse(inference.open(TypeParam("the result", syntax.Variance.Exact), expr.span))
      val function = bodies.infer(expr, Some(Type.Function(List(element), result)), scope.copy(rows = None))
      function match
        case Expr.Lambda(List(row), body) => OnRow(row, needed.fold(body)(bodies.conform(body, _, expr)))
        case Expr.Invalid                 => OnRow(Variable("row", element, mutable = false), Expr.Invalid)
        case _ =>
          val row = Variable("row", element, mutable = false)
          function.tpe.known match
            case Type.Function(List(input), output) if inference.same(input, element) =>
              OnRow(row, needed.fold(Expr.CallValue(function, List(Expr.Read(row)), output))(bodies.conform(Expr.CallValue(function, List(Expr.Read(row)), output), _, expr)))
            case other => OnRow(row, bodies.invalid(s"expected a function of ${element.show}, found ${other.show}", expr.span))
    else
      val row = Variable("row", element, mutable = false)
      val outer = inside(scope)
      val inner = outer.copy(names = outer.names ++ entries(Expr.Read(row), names), rows = scope.rows)
      OnRow(row, needed.fold(bodies.infer(expr, None, inner))(bodies.check(expr, _, inner)))

  private def columnsOf(element: Type): Type = Type.Data(DataType.Columns, List(element))

  private def onColumns(code: OnRow, columns: Variable, index: Variable): Expr = Expr.WithRow(code.row, columns, index, code.body)

  /** The function for the library that evaluates code on a row. */
  private def function(code: OnRow, before: List[Variable] = Nil): Expr =
    val columns = Variable("columns", columnsOf(code.row.tpe), mutable = false)
    val index = Variable("index", Type.Int, mutable = false)
    Expr.Lambda(before ++ List(columns, index), onColumns(code, columns, index))

  /** Makes one value of several pieces of code on the same kind of row. */
  private def together(codes: List[OnRow], element: Type): OnRow = codes match
    case List(only) => only
    case Nil        => OnRow(Variable("row", element, mutable = false), Expr.Bool(true))
    case _ =>
      val row = Variable("row", element, mutable = false)
      val values = codes.map(code => Bodies.renamed(code.body, code.row, row))
      OnRow(row, tuple(values))

  private def tuple(values: List[Expr]): Expr = values match
    case List(only) => only
    case _ =>
      val record = DataType.tuple(values.length).cases.head
      Expr.Create(record, values.map(_.tpe), record.parameters.zip(values).map(Argument(_, _)))

  private def part(value: Expr, index: Int, count: Int): Expr = if count == 1 then value else at(value, List(index))

  private def call(function: Signature, receiver: Option[Expr], typeArgs: List[Type], args: List[Expr], span: Span): Expr =
    val all = receiver.fold(Nil)(r => Members.ownerArguments(r.tpe, function)) ++ typeArgs
    Expr.Call(function, all, receiver, function.parameters.zip(args).map(Argument(_, _)), isExact = false)(span)

  private def method(data: Expr, name: String, typeArgs: List[Type], args: List[Expr], span: Span): Expr =
    call(data.tpe.known.asInstanceOf[Type.Data].definition.methods(name), Some(data), typeArgs, args, span)

  private def helper(name: String, typeArgs: List[Type], args: List[Expr], span: Span): Expr =
    call(Library.standard.function(name), None, typeArgs, args, span)

  private def elementOf(data: Expr): Type = data.tpe.known.asInstanceOf[Type.Data].args.head

  // Operations

  def operation(data: Expr, name: String, written: List[syntax.Argument], span: Span, hint: Option[Type], scope: Scope): Expr =
    val definition = data.tpe.known.asInstanceOf[Type.Data].definition
    val missing = needsAll(data.tpe, name)
    if missing.isDefined then return bodies.invalid(missing.get, span)
    if name == "writeCsv" then return writeCsv(data, written, span, scope)
    if name == "writeJsonl" then return writeObjects(data, name, written, span, scope)
    if name == "writeAvro" then return writeObjects(data, name, written, span, scope)
    val named = Set("reverse")
    for arg <- written do
      if arg.spread then errors.report("only a parameter with '*' takes an argument with '*'", arg.span)
      if arg.name.exists(name => !named(name)) then errors.report(s"'$name' has no parameter '${arg.name.get}'", arg.span)
    val args = written.filter(_.name.isEmpty).map(_.value)
    def one(use: syntax.Expr => Expr): Expr = args match
      case List(arg) if written.length == 1 => use(arg)
      case _                                => wrongCount(name, "1 argument", written, span)
    if name != "sorted" && written.exists(_.name.isDefined) then Expr.Invalid
    else if (definition eq DataType.Grouped) || (definition eq DataType.ChunkedGroups) then
      name match
        case "agg" => aggregate(data, args, span, scope)
        case _     => none(name, args, span)(method(data, "toMap", Nil, Nil, span))
    else
      name match
        case "filter" | "where" => one(arg => overRows(data)((rows, names, prefix) => filter(rows, arg, names, prefix, span, scope)))
        case "sorted"           => overRows(data)((rows, names, prefix) => sorted(rows, written, names, prefix, span, scope))
        case "take" => one { arg =>
            val count = bodies.check(arg, Type.Int, scope)
            overRows(data)((rows, _, _) => if count == Expr.Invalid then count else method(rows, "take", Nil, List(count), span))
          }
        case "collect" => none(name, args, span)(overRows(data)((rows, _, _) => method(rows, "collect", Nil, Nil, span)))
        case "toMap"   => none(name, args, span)(toMap(data, span))
        case "map"     => one(map(data, _, hint, span, scope))
        case "agg"     => aggregate(oneGroup(data, span), args, span, scope)
        case "top" =>
          written match
            case count :: keys if keys.nonEmpty =>
              val size = bodies.check(count.value, Type.Int, scope)
              overRows(data) { (rows, names, prefix) =>
                ordered(keys, elementOf(rows), names, prefix, "top", scope) match
                  case Some((key, isBefore, _, _)) if size != Expr.Invalid => method(rows, "_topWith", List(key.body.tpe), List(size, function(key), isBefore), span)
                  case _                                             => Expr.Invalid
              }
            case _ => bodies.invalid("'top' takes how many rows, and what to sort them by, as in 'top(10, desc(price))'", span)
        case "groupBy" => groupBy(data, args, span, scope)
        case "join" | "leftJoin" =>
          args match
            case List(other, condition) => join(data, other, condition, isLeft = name == "leftJoin", span, scope)
            case _                      => wrongCount(name, "a dataset and a condition", written, span)

  private def none(name: String, args: List[syntax.Expr], span: Span)(result: => Expr): Expr =
    if args.isEmpty then result else wrongCount(name, "no arguments", args.map(bare), span)

  private def wrongCount(name: String, needed: String, args: List[syntax.Argument], span: Span): Expr =
    errors.report(s"'$name' takes $needed, not ${args.length}", span)
    Expr.Invalid

  /** Runs an operation that keeps the rows as they are. The result of `agg`
    * keeps its keys, so `use` gets the pairs of keys and rows. It also gets the
    * names of the columns, and the fields that lead to the row itself.
    */
  private def overRows(data: Expr)(use: (Expr, Names, List[Int]) => Expr): Expr =
    val names = namesOf(data, elementOf(data))
    Option(known.get(origin(data))) match
      case Some(found) if found.keyed.isDefined =>
        val result = use(found.keyed.get, under(1, names), List(1))
        if result == Expr.Invalid then result else withNames(withoutKey(result), Some(names), Some(result))
      case found =>
        val result = use(data, names, Nil)
        if found.isDefined && result != Expr.Invalid then withNames(result, Some(names), None) else result

  private[typed] def withNames(value: Expr, names: Option[Names], keyed: Option[Expr]): Expr =
    known.put(value, Known(names, keyed))
    value

  private def withoutKey(keyed: Expr): Expr =
    val Type.Data(_, args) = elementOf(keyed).known: @unchecked
    helper("_withoutKey", args, List(keyed), Span(0, 0))

  /** Like `onRow`, where a function gets only the part of the row at `prefix`. */
  private def onPart(expr: syntax.Expr, element: Type, names: Names, prefix: List[Int], needed: Option[Type], scope: Scope): OnRow =
    val whole = Variable("row", element, mutable = false)
    if prefix.isEmpty || !isFunction(expr, names, scope) then onRow(expr, element, names, needed, scope)
    else
      val part = at(Expr.Read(whole), prefix)
      val code = onRow(expr, part.tpe, names, needed, scope)
      OnRow(whole, if code.body == Expr.Invalid then Expr.Invalid else Expr.Block(List(Statement.Define(code.row, part)), code.body))

  private def filter(data: Expr, condition: syntax.Expr, names: Names, prefix: List[Int], span: Span, scope: Scope): Expr =
    val code = onPart(condition, elementOf(data), names, prefix, Some(Type.Bool), scope)
    if code.body == Expr.Invalid then Expr.Invalid else method(data, "_filter", Nil, List(function(code)), span)

  private def toMap(data: Expr, span: Span): Expr =
    val pairs = Option(known.get(origin(data))).flatMap(_.keyed).getOrElse(data)
    pairs.tpe.known match
      case Type.Data(_, List(element)) =>
        element.known match
          case pair @ Type.Data(definition, List(key, _)) if definition eq DataType.tuple(2) =>
            typer.checkKey(key, span)
            Expr.FromArray(method(pairs, "_toArray", Nil, Nil, span), Type.Data(DataType.Map, pair.args))
          case other => bodies.invalid(s"'toMap' doesn't work here, because ${other.show} is not a pair", span)
      case _ => Expr.Invalid

  /** The keys to sort by, from first to last, and whether each one goes down. */
  private def ordered(args: List[syntax.Argument], element: Type, names: Names, prefix: List[Int], what: String, scope: Scope): Option[(OnRow, Expr.Lambda, Boolean, List[Expr])] =
    val keys = args.map { arg =>
      if arg.name.isDefined then errors.report(s"'$what' has no parameter '${arg.name.get}'", arg.span)
      val (value, goesDown) = arg.value match
        case syntax.Expr.Call(syntax.Expr.Name("desc"), List(syntax.Argument(None, value, false))) => (value, true)
        case value                                                                       => (value, false)
      val code = onPart(value, element, names, prefix, None, scope)
      if code.body != Expr.Invalid then
        typer.whenKnown {
          val tpe = code.body.tpe
          if !bodies.isOrdered(tpe) && tpe.known != Type.Unknown then errors.report(s"${tpe.show} doesn't extend Ordered[${tpe.show}]", value.span)
        }
      (code, goesDown)
    }
    Option.when(!keys.exists(_._1.body == Expr.Invalid)) {
      val code = together(keys.map(_._1), element)
      val List(left, right) = List("left", "right").map(Variable(_, code.body.tpe, mutable = false))
      def less(first: Expr, second: Expr) = Expr.Builtin(Operation.Less, List(first, second), Type.Bool)
      val tests = keys.zipWithIndex.map { case ((_, goesDown), index) =>
        val (a, b) = (part(Expr.Read(left), index, keys.length), part(Expr.Read(right), index, keys.length))
        if goesDown then (b, a) else (a, b)
      }
      val isBefore =
        if tests.isEmpty then Expr.Bool(false)
        else
          val (a, b) = tests.last
          tests.init.foldRight(less(a, b): Expr) { case ((a, b), others) =>
            Expr.If(less(a, b), Expr.Bool(true), Expr.If(less(b, a), Expr.Bool(false), others))
          }
      // Several large numbers don't fit in one, and comparing them is faster than sorting by two.
      val types = keys.map(_._1.body.tpe.known)
      def isShort(tpe: Type) = tpe == Type.Int || tpe == Type.Char || tpe.onlyStores && !tpe.isDecimal && tpe != Type.Half
      val packs = keys.length > 1 && (types.forall(isShort) || types.contains(Type.String) && (types.head.isNumeric || types.head == Type.Char || types.head == Type.String))
      (code, Expr.Lambda(List(left, right), isBefore), packs, fields(code.body.tpe, keys.map((code, goesDown) => (code.body.tpe, goesDown))))
    }

  /** What the library needs to turn several keys, or a text, into one number: how many keys there are, and functions that
    * give the kind of each one, and its value as a number or a text. A kind is negative if the order goes down.
    */
  private def fields(all: Type, keys: List[(Type, Boolean)]): List[Expr] =
    def perField(before: List[Variable], none: Expr)(value: (Type, Int) => Expr): Expr =
      val field = Variable("field", Type.Int, mutable = false)
      val body = keys.map(_._1).zipWithIndex.foldRight(none) { case ((tpe, index), others) =>
        val isThis = Expr.Builtin(Operation.SameValue, List(Expr.Read(field), Expr.WholeNumber(index, Type.Int)), Type.Bool)
        Expr.If(isThis, value(tpe, index), others)
      }
      Expr.Lambda(before :+ field, body)
    def inKey(name: String, none: Expr) =
      val key = Variable("key", all, mutable = false)
      perField(List(key), none)((tpe, index) => helper(name, List(tpe), List(part(Expr.Read(key), index, keys.length)), Span(0, 0)))
    List(
      Expr.WholeNumber(keys.length, Type.Int),
      perField(Nil, Expr.WholeNumber(0, Type.Int))((tpe, index) => helper("_keyKind", List(tpe), List(Expr.Bool(keys(index)._2)), Span(0, 0))),
      inKey("_keyNumber", Expr.WholeNumber(0, Type.Long)),
      inKey("_keyText", Expr.Text(""))
    )

  private def sorted(data: Expr, args: List[syntax.Argument], names: Names, prefix: List[Int], span: Span, scope: Scope): Expr =
    val (reversing, keys) = args.partition(_.name.contains("reverse"))
    val element = elementOf(data)
    val reverse = reversing.headOption.map(arg => bodies.check(arg.value, Type.Bool, scope))
    val order =
      if keys.nonEmpty then ordered(keys, element, names, prefix, "sorted", scope)
      else
        // Without a key, the rows need an order of their own.
        ordered(List(bare(syntax.Expr.ShortLambda(1, syntax.Expr.Placeholder(0)(using span))(using span))), element, names, prefix, "sorted", scope)
    order match
      case Some((key, isBefore, packs, fields)) if !reverse.contains(Expr.Invalid) =>
        // The library can sort faster if it knows that there is only one key.
        val direction = keys match
          case List(syntax.Argument(_, syntax.Expr.Call(syntax.Expr.Name("desc"), _), _)) => -1
          case Nil | List(_)                                                             => 1
          case _                                                                         => 0
        def number(value: Int) = Expr.WholeNumber(value, Type.Int)
        def sort(test: Expr, direction: Expr, isReversed: Expr) =
          if packs then method(data, "_sortedByFields", List(key.body.tpe), List(function(key), test, isReversed) ++ fields, span)
          else if key.body.tpe.known == Type.String then method(data, "_sortedByText", Nil, List(function(key), test, direction), span)
          else method(data, "_sortedWith", List(key.body.tpe), List(function(key), test, direction), span)
        reverse match
          case None => sort(isBefore, number(direction), Expr.Bool(false))
          case Some(value) =>
            val flag = Variable("reverse", Type.Bool, mutable = false)
            val List(a, b) = isBefore.params.map(param => Variable(param.name, param.tpe, mutable = false))
            def test(first: Variable, second: Variable) =
              Bodies.renamed(Bodies.renamed(isBefore.body, isBefore.params.head, first), isBefore.params.last, second)
            Expr.Block(List(Statement.Define(flag, value)), sort(Expr.Lambda(List(a, b), Expr.If(Expr.Read(flag), test(b, a), test(a, b))), Expr.If(Expr.Read(flag), number(-direction), number(direction)), Expr.Read(flag)))
      case _ => Expr.Invalid

  /** The parts of a tuple with the names that `as` gives them. A column keeps its own name. */
  private[typed] def items(expr: syntax.Expr): List[syntax.Expr] = expr match
    case syntax.Expr.Tuple(elements) => elements
    case other                       => List(other)

  private[typed] def unnamed(item: syntax.Expr): (syntax.Expr, Option[String]) = item match
    case syntax.Expr.Infix(value, "as", syntax.Expr.Name(name)) => (value, Some(name))
    case syntax.Expr.Infix(value, "as", other) =>
      errors.report("'as' needs a name after it", other.span)
      (value, None)
    case value @ syntax.Expr.Name(name) => (value, Some(name))
    case value                         => (value, None)

  /** The names of the columns that the items make. */
  private[typed] def itemNames(items: List[(Option[String], Type)]): Names =
    val all = items.zipWithIndex.flatMap { case ((name, tpe), index) =>
      name.map(name => List(name -> List(index))).getOrElse(if isRecord(tpe) then under(index, columnNames(tpe)) else Nil)
    }
    if items.length == 1 then
      if items.head._1.isEmpty then columnNames(items.head._2) else all.map((name, path) => name -> path.tail)
    else all

  private def map(data: Expr, arg: syntax.Expr, hint: Option[Type], span: Span, scope: Scope): Expr =
    val element = elementOf(data)
    val names = namesOf(data, element)
    val needed = hint.map(_.known).collect { case Type.Data(DataType.Dataset | DataType.ChunkedDataset, List(result)) if !result.known.isInstanceOf[Type.Open] => result }
    val windows = Windows(element, names, scope)
    val inner = scope.copy(rows = Some(RowScope.InMap(windows)))
    val (code, resultNames) =
      if isFunction(arg, names, scope) then (onRow(arg, element, names, needed, inner), None)
      else
        val parts = items(arg).map(unnamed)
        val neededParts = needed.map(_.known) match
          case Some(Type.Data(definition, args)) if definition.isTuple && args.length == parts.length => args.map(Some(_))
          case other if parts.length == 1                                                          => List(other)
          case _                                                                                   => parts.map(_ => None)
        val codes = parts.zip(neededParts).map { case ((value, _), needed) => onRow(value, element, names, needed, inner) }
        checkSize(codes.length, span)
        if codes.exists(_.body == Expr.Invalid) || codes.length > DataType.largestTuple then (codes.head.copy(body = Expr.Invalid), None)
        else (together(codes, element), Some(itemNames(parts.map(_._2).zip(codes.map(_.body.tpe)))))
    val result = code.body.tpe
    if code.body == Expr.Invalid then Expr.Invalid
    else if result.known == Type.Unit then bodies.invalid("this has no value to collect", arg.span)
    else
      val value =
        if windows.results.nonEmpty && isChunked(data.tpe) then
          bodies.invalid("a window needs all rows at once, which a ChunkedDataset doesn't have. Use 'groupBy', or 'collect()' first", arg.span)
        else if windows.results.isEmpty then method(data, "_map", List(result), List(function(code)), span)
        else withWindows(data, windows, code, span)
      if value == Expr.Invalid then value else withNames(value, resultNames, None)

  private[typed] def checkSize(count: Int, span: Span): Unit =
    if count > DataType.largestTuple then errors.report(s"a tuple can't have more than ${DataType.largestTuple} values", span)

  // Groups

  private def groupBy(data: Expr, args: List[syntax.Expr], span: Span, scope: Scope): Expr =
    val element = elementOf(data)
    val names = namesOf(data, element)
    if args.isEmpty then bodies.invalid("'groupBy' needs at least one column", span)
    else
      val codes = args.map(onRow(_, element, names, None, scope))
      checkSize(codes.length, span)
      if codes.exists(_.body == Expr.Invalid) || codes.length > DataType.largestTuple then Expr.Invalid
      else
        val key = together(codes, element)
        for (code, arg) <- codes.zip(args) do typer.whenKnown(typer.checkKey(code.body.tpe, arg.span))
        val keyNames = args.zipWithIndex.collect { case (syntax.Expr.Name(name), index) => name -> (if args.length == 1 then Nil else List(index)) }
        val result = method(data, "_groupedBy", List(key.body.tpe), List(function(key)), span)
        groups.put(result, (names, keyNames))
        result

  /** All rows as one group, for `agg` without `groupBy`. */
  private def oneGroup(data: Expr, span: Span): Expr =
    val key = OnRow(Variable("row", elementOf(data), mutable = false), Expr.Bool(true))
    val result = method(data, "_groupedBy", List(Type.Bool), List(function(key)), span)
    groups.put(result, (namesOf(data, elementOf(data)), Nil))
    result

  private def aggregate(data: Expr, args: List[syntax.Expr], span: Span, scope: Scope): Expr =
    val Type.Data(_, List(keyType, element)) = data.tpe.known: @unchecked
    val (names, keyNames) = Option(groups.get(origin(data))).getOrElse((columnNames(element), Nil))
    val key = Variable("key", keyType, mutable = false)
    val aggregates = Aggregates(element, names, scope)
    val outer = inside(scope)
    val columns = names.map { (name, _) =>
      name -> Entry.Unusable(s"a group has many values of '$name'. Use a function such as 'max($name)', or put '$name' in 'groupBy'")
    }.toMap
    val inner = outer.copy(names = outer.names ++ columns ++ entries(Expr.Read(key), keyNames), rows = Some(RowScope.InAgg(aggregates)))
    val parts = args.map(unnamed)
    val values = parts.map((value, _) => bodies.infer(value, None, inner))
    checkSize(values.length, span)
    checkSize(aggregates.states.length, span)
    for (value, (item, _)) <- values.zip(parts) if value.tpe.known == Type.Unit do errors.report("this has no value", item.span)
    if args.isEmpty then bodies.invalid("'agg' needs at least one value", span)
    else if values.exists(value => value == Expr.Invalid || value.tpe.known == Type.Unknown || value.tpe.known == Type.Unit) then Expr.Invalid
    else if values.length > DataType.largestTuple || aggregates.states.length > DataType.largestTuple then Expr.Invalid
    else
      val result = tuple(values)
      val (first, update, finish) = folding(aggregates, result, List(key))
      val state = first.asInstanceOf[Expr.Lambda].body.tpe
      val merges = aggregates.states.flatMap(_.merge)
      val keyed =
        if isChunked(data.tpe) || merges.length < aggregates.states.length then method(data, "_aggregate", List(state, result.tpe), List(first, update, finish), span)
        else
          val List(before, after) = List("before", "after").map(Variable(_, state, mutable = false))
          val merged = merges.zipWithIndex.map { (merge, index) =>
            val states = List(before, after).map(all => part(Expr.Read(all), index, merges.length))
            val variables = states.map(state => Variable("state", state.tpe, mutable = false))
            Expr.Block(variables.zip(states).map(Statement.Define(_, _)), merge.merged(Expr.Read(variables.head), Expr.Read(variables.last)))
          }
          val merging = Expr.Lambda(List(before, after), if merged.isEmpty then Expr.Bool(true) else tuple(merged))
          val canMerge = if merges.exists(_.wraps) then Expr.Builtin(Operation.Wraps, Nil, Type.Bool) else Expr.Bool(true)
          method(data, "_aggregateParts", List(state, result.tpe), List(first, update, finish, merging, canMerge), span)
      val names = Some(itemNames(parts.map(_._2).zip(values.map(_.tpe))))
      if isChunked(data.tpe) then withNames(keyed, names, None) else withNames(withoutKey(keyed), names, Some(keyed))

  /** The functions that start the states, add a row to them, and make the result, which also gets `before`. */
  private def folding(aggregates: Aggregates, result: Expr, before: List[Variable]): (Expr, Expr, Expr) =
    val states = aggregates.states
    val columns = Variable("columns", columnsOf(aggregates.element), mutable = false)
    val index = Variable("index", Type.Int, mutable = false)
    def all(values: List[Expr]): Expr = if values.isEmpty then Expr.Bool(true) else tuple(values)
    val starts = all(states.map(state => onColumns(state.first, columns, index)))
    val state = Variable("state", starts.tpe, mutable = false)
    val parts = states.zipWithIndex.map((one, index) => Statement.Define(one.variable, part(Expr.Read(state), index, states.length)))
    val updated = all(states.map(state => onColumns(state.next, columns, index)))
    (
      Expr.Lambda(List(columns, index), starts),
      Expr.Lambda(List(state, columns, index), Expr.Block(parts, updated)),
      Expr.Lambda(before :+ state, Expr.Block(parts, result))
    )

  /** Types a call of a function such as `max`, if the surroundings give it a meaning. */
  def functionCall(name: String, args: List[syntax.Argument], span: Span, scope: Scope): Option[Expr] = scope.rows match
    // `jez.math` has a `max` too, but that takes two numbers.
    case Some(_) if args.length == 2 && Set("min", "max")(name) && bodies.isFromLibrary(name, scope) => None
    case Some(RowScope.InQuery(groups)) if SqlQueries.aggregates(name) => Some(groups.call(name, args, span))
    case Some(RowScope.InAgg(aggregates)) if Datasets.aggregates(name)              => Some(aggregateCall(name, args, span, aggregates))
    case Some(RowScope.InAgg(_)) if windowOnly(name) && bodies.isFree(name, scope) => Some(bodies.invalid(s"'$name' needs a window, so it can't be used in 'agg'", span))
    case Some(RowScope.InMap(_)) if (Datasets.aggregates(name) || windowOnly(name)) && bodies.isFree(name, scope) =>
      Some(bodies.invalid(s"'$name' needs a window here, as in '$name(...).over(Window.partitionBy(...))'", span))
    case _ => None

  private def aggregateCall(name: String, args: List[syntax.Argument], span: Span, aggregates: Aggregates): Expr =
    val count = name match
      case "count"                        => 0
      case "approxQuantile" | "approxTop" => 2
      case _                              => 1
    for arg <- args do
      if arg.name.isDefined then errors.report(s"'$name' has no parameter '${arg.name.get}'", arg.span)
    if args.length != count then bodies.invalid(s"'$name' takes ${Bodies.count(count, "argument")}, not ${args.length}", span)
    else
      val element = aggregates.element
      def constant(value: Expr) = OnRow(Variable("row", element, mutable = false), value)
      def state(name: String, first: OnRow, merge: Option[Aggregates.Merge] = None)(next: Expr => OnRow): Expr =
        val variable = Variable(name, first.body.tpe, mutable = false)
        aggregates.states :+= Aggregates.State(variable, first, next(Expr.Read(variable)), merge)
        Expr.Read(variable)
      def plus(first: Expr, second: Expr) = Expr.Arithmetic(ArithmeticOp.Add, first, second)(span)
      val one = Expr.WholeNumber(1, Type.Int)
      def counted = state("count", constant(one), Some(Aggregates.Merge(wraps = false, plus)))(before => constant(plus(before, one)))
      if name == "count" then counted
      else
        val code = onRow(args.head.value, element, aggregates.names, None, aggregates.scope.copy(rows = None))
        val tpe = code.body.tpe.known
        // Decimal numbers can be rounded in another way if their order changes.
        val mergedSum = Option.when(tpe.isWhole)(Aggregates.Merge(wraps = true, plus))
        def added(code: OnRow) = state("sum", code, mergedSum.filter(_ => code.body.tpe.known == tpe))(before => code.copy(body = bodies.calculated("+", before, code.body, span)))
        def choosing(isBefore: (Expr, Expr) => Expr) =
          def choice(before: Expr, value: Expr) = Expr.If(isBefore(value, before), value, before)
          // A type of the program could have an order that isn't one.
          val merge = Option.when(tpe.isOrdered)(Aggregates.Merge(wraps = false, choice))
          state(name, code, merge) { before =>
            val value = Variable("value", tpe, mutable = false)
            code.copy(body = Expr.Block(List(Statement.Define(value, code.body)), choice(before, Expr.Read(value))))
          }
        def less(first: Expr, second: Expr) = Expr.Builtin(Operation.Less, List(first, second), Type.Bool)
        def sketch(function: String, types: List[Type], args: List[Expr]) =
          call(Library.standard.function(Datasets.sketches, function), None, types, args, span)
        def estimated(kind: String) =
          state(name, code.copy(body = sketch(s"${kind}Of", List(tpe), List(code.body)))) { before =>
            code.copy(body = sketch(s"${kind}With", List(tpe), List(before, code.body)))
          }
        /** The second argument, which is the same for all rows. */
        def option(needed: Type) = bodies.check(args(1).value, needed, aggregates.scope.copy(rows = None))
        def wrong(reason: String) = bodies.invalid(s"'$name' doesn't work here, because ${tpe.show} $reason", span)
        if code.body == Expr.Invalid || tpe == Type.Unknown then Expr.Invalid
        else if tpe == Type.Unit then bodies.invalid("this has no value", args.head.span)
        else
          name match
            case "sum" | "avg" if tpe.onlyStores              => wrong(s"only stores numbers. Add '.to${tpe.calculated.show}' to it")
            case "sum" | "avg" if !tpe.isNumber && !tpe.isExact             => wrong("is not a number")
            case "min" | "max" if !bodies.isOrdered(tpe)      => wrong(s"doesn't extend Ordered[${tpe.show}]")
            case "sum"                                        => added(code)
            case "min"                                        => choosing(less)
            case "max"                                        => choosing((value, before) => less(before, value))
            case "first"                                      => state(name, code, Some(Aggregates.Merge(wraps = false, (first, _) => first)))(constant)
            case "last"                                       => state(name, code, Some(Aggregates.Merge(wraps = false, (_, last) => last)))(_ => code)
            case "avg" if tpe.isExact => bodies.calculated("/", added(code), counted, span)
            case "avg" =>
              val total = added(if tpe == Type.Double then code else code.copy(body = Expr.Convert(code.body, Type.Double)(span)))
              Expr.Arithmetic(ArithmeticOp.Divide, total, Expr.Convert(counted, Type.Double)(span))(span)
            case "approxCountDistinct" =>
              typer.whenKnown(typer.checkKey(tpe, args.head.span))
              sketch("_hashesCount", Nil, List(estimated("_hashes")))
            case "approxQuantile" if !bodies.isOrdered(tpe) => wrong(s"doesn't extend Ordered[${tpe.show}]")
            case "approxQuantile" => sketch("_levelsQuantile", List(tpe), List(estimated("_levels"), option(Type.Double)))
            case "approxTop" =>
              typer.whenKnown(typer.checkKey(tpe, args.head.span))
              sketch("_countsTop", List(tpe), List(estimated("_counts"), option(Type.Int)))
            case _ => // countDistinct
              typer.whenKnown(typer.checkKey(tpe, args.head.span))
              val found = state(name, code.copy(body = helper("_distinctOf", List(tpe), List(code.body), span))) { before =>
                code.copy(body = helper("_distinctWith", List(tpe), List(before, code.body), span))
              }
              helper("_distinctCount", List(tpe), List(found), span)

  // Files

  /** The types whose values have one text, so that they can stand in a column of a file. */
  private def hasColumn(tpe: Type): Boolean = tpe.known match
    case Type.Data(DataType.Option, List(value)) => !JsonCode.isOption(value) && hasColumn(value)
    case data: Type.Data                         => JsonCode.hasOwnText(data) || JsonCode.hasOnlyNames(data.definition)
    case Type.Unknown                            => true
    case simple                                  => simple.isNumber || simple.onlyStores || simple == Type.Bool || simple == Type.Char || simple == Type.String

  private val columnTypes = "numbers, Decimal, Bool, Char, String, types of jez.time, enums without fields and optional ones of these"

  /** The options in a call of `readCsv` or `writeCsv`. A `File` can stand for its path. */
  private def fileOptions(function: Signature, name: String, last: String, written: List[syntax.Argument], span: Span, scope: Scope): List[Argument] =
    val options = function.parameters.takeWhile(_.name != last)
    val args = written.zipWithIndex.map { (arg, index) =>
      val isPath = !arg.spread && arg.name.fold(index == 0)(_ == "path")
      val isFile = isPath && (arg.value match
        case _: (syntax.Expr.Name | syntax.Expr.Call | syntax.Expr.Select) =>
          bodies.infer(arg.value, None, scope).tpe.known match
            case Type.Data(definition, _) => definition.isLibrary && definition.name == "File" && definition.origin == "jez.io"
            case _                        => false
        case _ => false
      )
      if isFile then arg.copy(value = syntax.Expr.Select(arg.value, "path")(using arg.value.span))(using arg.span) else arg
    }
    bodies.arguments(name, options, options.map(_.variable.tpe), args, Some(name), span, scope)

  private def texts(values: List[String]): Expr = Expr.MakeArray(Type.String, values.map(Expr.Text(_)))

  /** Calls a function with the options that the program gave, and with what the compiler knows. */
  private def callWith(function: Signature, element: Type, written: List[Argument], others: List[Expr], span: Span): Expr =
    Expr.Call(function, List(element), None, written ++ function.parameters.takeRight(others.length).zip(others).map(Argument(_, _)), isExact = false)(span)

  /** Types `Dataset.readCsv[T](...)` and `Dataset.readJsonl[T](...)`. */
  def readFile(name: String, typeArgs: Option[List[Type]], call: syntax.Expr.Call, hint: Option[Type], scope: Scope): Expr =
    // The type of the result depends on this, so it has to be known here.
    val (choice, others) = call.args.partition(_.name.contains("inChunks"))
    val inChunks = choice.map(_.value) match
      case Nil                           => false
      case List(syntax.Expr.Bool(value)) => value
      case value :: _ =>
        errors.report("'inChunks' has to be written as 'true' or 'false', once", value.span)
        false
    val fromHint = hint.map(_.known).collect { case Type.Data(DataType.Result, List(data, _)) => data.known }.collect {
      case Type.Data(DataType.Dataset | DataType.ChunkedDataset, List(element)) if !element.known.isInstanceOf[Type.Open] => List(element)
    }
    val example = Map("readCsv" -> "Dataset.readCsv[Person](\"people.csv\")", "readJsonl" -> "Dataset.readJsonl[Event](\"events.jsonl\")", "readAvro" -> "Dataset.readAvro[Event](\"events.avro\")")(name)
    typeArgs.orElse(fromHint) match
      case Some(List(element)) if element.known == Type.Unknown => Expr.Invalid
      case Some(List(element)) => if name == "readCsv" then readCsv(element, others, inChunks, call, scope) else readObjects(element, name, others, inChunks, call, scope)
      case Some(several)       => bodies.invalid(s"'$name' takes 1 type argument, not ${several.length}", call.span)
      case None                => bodies.invalid(s"'$name' needs the type of the rows, as in '$example'", call.span)

  /** Rows of JSONL or Avro, which one function adds. */
  private def readObjects(element: Type, name: String, args: List[syntax.Argument], inChunks: Boolean, call: syntax.Expr.Call, scope: Scope): Expr =
    val isAvro = name == "readAvro"
    val behind = functionFor(name, s"_$name${if inChunks then "InChunks" else ""}")
    if behind.isEmpty then return bodies.invalid(needsAvro(name), call.span)
    val function = behind.get
    val written = fileOptions(function, name, if isAvro then "schema" else "add", args, call.span, scope)
    // A Json takes what the file has.
    val isFree = isAvro && JsonCode.isOwn(element, "Json")
    if isAvro && !isFree then check(AvroSchemas.message(element, reads = true), call.span)
    else checkJson(element, "_Readable", call.span)
    val schema = Option.when(isAvro)(if isFree then Expr.Text("") else Expr.Builtin(Operation.SchemaAvro(element), Nil, Type.String))
    if written.exists(_.value == Expr.Invalid) then Expr.Invalid
    else
      val add = Library.standard.function(JsonCode.path, "_addJsonRow")
      val reader = Variable("reader", Type.array(Type.Byte), mutable = false)
      val rows = Variable("rows", add.parameters.last.variable.tpe.replace(Map(add.typeParams.head -> element)), mutable = false)
      callWith(function, element, written, schema.toList :+ Expr.Lambda(List(reader, rows), this.call(add, None, List(element), List(Expr.Read(reader), Expr.Read(rows)), call.span)), call.span)

  /** The function behind an operation. The one for Avro is in a package, which the file has to import. */
  private def functionFor(operation: String, name: String): Option[Signature] =
    if operation.endsWith("Avro") then typer.importedFunction(name) else Some(Library.standard.function(JsonCode.path, name))

  private def needsAvro(operation: String): String =
    val name = AvroSchemas.packageName
    s"'$operation' needs the package '$name'. Add it with 'jez add $name', and write 'import $name.*'"

  private def checkJson(tpe: Type, requirement: String, span: Span): Unit = typer.whenKnown {
    for message <- JsonCode.message(Library.standard.requirement(JsonCode.path, requirement), tpe) do errors.report(message, span)
  }

  private def check(message: => Option[String], span: Span): Unit = typer.whenKnown(for text <- message do errors.report(text, span))

  /** Types `data.writeJsonl(...)` and `data.writeAvro(...)`. Columns become the keys of an object, and a row that is one value stands for itself. */
  private def writeObjects(data: Expr, name: String, args: List[syntax.Argument], span: Span, scope: Scope): Expr =
    val behind = functionFor(name, s"_$name")
    if behind.isEmpty then return bodies.invalid(needsAvro(name), span)
    val function = behind.get
    val written = fileOptions(function, name, "rows", args, span, scope)
    val row = Variable("row", elementOf(data), mutable = false)
    val start = Expr.Read(row)
    checkJson(start.tpe, "_Written", span)
    def write(value: Expr) = Expr.Builtin(Operation.WriteJson(value.tpe), List(value, Expr.Bool(false)), Type.Unit)
    val isTuple = start.tpe.known match
      case Type.Data(definition, _) => definition.isTuple
      case _                        => false
    val columns = if isTuple then columnsToWrite(data, start)((value, isNamed) => isNamed || !isRecord(value.tpe)) else Nil
    val areDifferent = checkNames(columns, span)
    if !areDifferent || written.exists(_.value == Expr.Invalid) then Expr.Invalid
    else
      val body =
        if !isTuple then write(start)
        else
          val fields = columns.map { (name, value) =>
            def field(value: Expr) = JsonCode.inOrder(List(JsonCode.call("_json_put_comma"), JsonCode.raw(s"${JsonCode.quoted(name)}:"), write(value)))
            value.tpe.known match
              case Type.Data(DataType.Option, List(inner)) => JsonCode.ifPresent(value, inner)(field)(Expr.UnitValue)
              case _                                       => field(value)
          }
          JsonCode.inOrder((JsonCode.raw("{") :: fields) :+ JsonCode.raw("}"))
      val isAvro = name == "writeAvro"
      val named = columns.map((name, value) => name -> value.tpe)
      // With a schema of the program, any type is fine that has a form in JSON.
      if isAvro && !args.exists(_.name.contains("schema")) then
        check(if isTuple then AvroSchemas.columnMessage(named) else AvroSchemas.message(start.tpe, reads = false), span)
      val schema = Option.when(isAvro) {
        if args.exists(_.name.contains("schema")) then Expr.Text("") else Expr.Builtin(Operation.SchemaAvro(start.tpe, named), Nil, Type.String)
      }
      callWith(function, elementOf(data), written, (inChunks(data, span) :: schema.toList) :+ this.function(OnRow(row, body)), span)

  /** The names and values of the columns of a row. `isColumn` says whether a value is one, or a record whose fields are. */
  private def columnsToWrite(data: Expr, row: Expr)(isColumn: (Expr, Boolean) => Boolean): List[(String, Expr)] =
    // What `map` and `agg` called the columns. The fields of records have their own names.
    val known = namesOf(data, elementOf(data)).map(_.swap).toMap
    def under(value: Expr, path: List[Int]): List[(String, Expr)] = value.tpe.known match
      case Type.Data(definition, _) if isRecord(value.tpe) && !isColumn(value, known.contains(path)) =>
        definition.cases.head.parameters.zipWithIndex.filterNot(_._1.naming.isSkipped).map((field, index) => field.naming.name -> at(value, List(index)))
      case _ => List(known.getOrElse(path, path.headOption.fold("value")(index => s"column${index + 1}")) -> value)
    row.tpe.known match
      case Type.Data(definition, args) if definition.isTuple => args.indices.toList.flatMap(index => under(at(row, List(index)), List(index)))
      case _                                                 => under(row, Nil)

  /** Whether all columns have different names. */
  private def checkNames(columns: List[(String, Expr)], span: Span): Boolean =
    val twice = columns.map(_._1).diff(columns.map(_._1).distinct).distinct
    for name <- twice do errors.report(s"several columns are called '$name'. Choose the columns with 'map', as in 'map((a, b as c))'", span)
    twice.isEmpty

  /** Data for a function that takes a `ChunkedDataset`. */
  private def inChunks(data: Expr, span: Span): Expr = if isChunked(data.tpe) then data else helper("_asChunk", List(elementOf(data)), List(data), span)

  private def readCsv(element: Type, others: List[syntax.Argument], inChunks: Boolean, call: syntax.Expr.Call, scope: Scope): Expr =
    val function = Library.standard.function(if inChunks then "_readCsvInChunks" else "_readCsv")
    val written = fileOptions(function, "readCsv", "names", others, call.span, scope)
    element match
      case element if isRecord(element) =>
        val Type.Data(definition, args) = element.known: @unchecked
        val record = definition.cases.head
        // A field with '@skip' gets its default value.
        val read = record.parameters.zip(record.fieldTypes(args)).filterNot(_._1.naming.isSkipped)
        for (field, tpe) <- read if !hasColumn(tpe) do
          errors.report(s"'readCsv' can't read the field '${field.name}' of ${element.show}. It can read $columnTypes", call.span)
        if !read.forall((_, tpe) => hasColumn(tpe)) || read.isEmpty || written.exists(_.value == Expr.Invalid) then Expr.Invalid
        else
          def described(tpe: Type): String = tpe.known match
            case Type.Data(DataType.Option, List(value)) => described(value)
            case other                                   => JsonCode.article(other)
          val names = read.map(_._1.naming)
          val aliases = Expr.MakeArray(Type.array(Type.String), names.map(one => texts(one.aliases)))
          callWith(function, element, written, List(texts(names.map(_.name)), aliases, texts(read.map((_, tpe) => described(tpe))), adding(element, record, args, read, call.span)), call.span)
      case _ => bodies.invalid(s"'readCsv' needs a record for the rows, but ${element.show} isn't one", call.span)

  /** The function that makes a record of the current row and adds it, if all values fit. */
  private def adding(element: Type, record: DataCase, args: List[Type], read: List[(Parameter, Type)], span: Span): Expr =
    val add = Library.standard.function("_addCsvRow")
    val reader = Variable("reader", Type.array(Type.Byte), mutable = false)
    val places = Variable("places", Type.array(Type.Int), mutable = false)
    val rows = Variable("rows", add.parameters.head.variable.tpe.replace(Map(add.typeParams.head -> element)), mutable = false)
    val fields = read.zipWithIndex.map { case ((field, tpe), index) =>
      val place = Expr.Builtin(Operation.Get, List(Expr.Read(places), Expr.WholeNumber(index, Type.Int)), Type.Int)
      val value = readField(tpe, Expr.Read(reader), place, span)
      // Some values are optionals here, which are empty if the text doesn't fit.
      (field, tpe, Variable(field.name, value.tpe, mutable = false), value, needsCheck(tpe))
    }
    def complete(rest: List[(Parameter, Type, Variable, Expr, Boolean)], values: List[Argument]): Expr = rest match
      case Nil => helper("_addCsvRow", List(element), List(Expr.Read(rows), Expr.Create(record, args, values.reverse)), span)
      case (field, _, variable, _, false) :: others  => complete(others, Argument(field, Expr.Read(variable)) :: values)
      case (field, tpe, variable, _, true) :: others => JsonCode.ifPresent(Expr.Read(variable), tpe)(found => complete(others, Argument(field, found) :: values))(Expr.UnitValue)
    val isRight = Expr.Builtin(Operation.Less, List(helper("_csv_field_failed", Nil, List(Expr.Read(reader)), span), Expr.WholeNumber(0, Type.Int)), Type.Bool)
    val body = Expr.Block(fields.map((_, _, variable, value, _) => Statement.Define(variable, value)), Expr.If(isRight, complete(fields, Nil), Expr.UnitValue))
    Expr.Lambda(List(reader, places, rows), body)

  private def needsCheck(tpe: Type): Boolean = tpe.known match
    case Type.Data(DataType.Option, List(value)) => needsCheck(value)
    case _: Type.Data                            => true
    case _                                       => false

  /** Reads a value of the current row. It is in an optional if it `needsCheck`. */
  private def readField(tpe: Type, reader: Expr, place: Expr, span: Span): Expr =
    import JsonCode.{ifPresent, some}
    def none(tpe: Type) = JsonCode.none(tpe)
    def read(name: String, more: Expr*) = helper(s"_csv_field_$name", Nil, reader :: place :: more.toList, span)
    tpe.known match
      case Type.String                                   => read("text")
      case whole: Type.Whole =>
        val found = read("whole", Expr.WholeNumber(whole.signedBits, Type.Int))
        if whole == Type.ULong then helper("_unsigned", Nil, List(found), span) else Expr.Convert(found, whole)(span)
      case Type.Double                                   => read("decimal")
      case Type.Float                                    => read("single")
      case Type.Half                                     => Expr.Convert(read("single"), Type.Half)(span)
      case Type.Bool                                  => read("boolean")
      case Type.Char                                     => read("character")
      case Type.Data(DataType.Option, List(value)) =>
        val found = readField(value, reader, place, span)
        if needsCheck(value) then Expr.If(read("is_null"), some(none(value)), ifPresent(found, value)(found => some(some(found)))(none(tpe)))
        else Expr.If(read("is_null"), none(value), some(found))
      case data: Type.Data =>
        val failed = Expr.Block(List(Statement.Run(read("fail"))), none(data))
        if JsonCode.hasOnlyNames(data.definition) then
          Expr.Match(read("text"), data.definition.cases.map { one =>
            Branch(JsonCode.oneOf((one.naming.name :: one.naming.aliases).map(name => Pattern.Is(Expr.Text(name)))), None, some(Expr.Create(one, data.args, Nil)))
          } :+ Branch(Pattern.Anything, None, failed))
        else
          val parse = JsonCode.parserOf(data)
          val result = Expr.Call(parse, Nil, None, List(Argument(parse.parameters.head, read("text"))), isExact = false)(span)
          val value = Variable("value", data, mutable = false)
          val List(ok, err) = DataType.Result.cases: @unchecked
          Expr.Match(result, List(
            Branch(Pattern.Fits(ok, List(Pattern.Bind(value, Pattern.Anything))), None, some(Expr.Read(value))),
            Branch(Pattern.Fits(err, List(Pattern.Anything)), None, failed)
          ))
      // An error is known already.
      case Type.Unknown => Expr.Invalid
      case other => throw IllegalArgumentException(s"$other can't be in a file")

  /** Types `data.writeCsv(...)`. */
  private def writeCsv(data: Expr, args: List[syntax.Argument], span: Span, scope: Scope): Expr =
    val function = Library.standard.function("_writeCsv")
    val written = fileOptions(function, "writeCsv", "rows", args, span, scope)
    val row = Variable("row", elementOf(data), mutable = false)
    val start = Expr.Read(row)
    val columns = columnsToWrite(data, start)((value, _) => hasColumn(value.tpe))
    for (name, value) <- columns if !hasColumn(value.tpe) do
      errors.report(s"'writeCsv' can't write the column '$name', because it is ${JsonCode.article(value.tpe)}. It can write $columnTypes. Choose the columns with 'map'", span)
    val areDifferent = checkNames(columns, span)
    if columns.isEmpty then bodies.invalid("there are no columns to write", span)
    else if !areDifferent || !columns.forall((_, value) => hasColumn(value.tpe)) || written.exists(_.value == Expr.Invalid) then Expr.Invalid
    else
      val writer = Variable("writer", Type.array(Type.Byte), mutable = false)
      val body = JsonCode.inOrder(columns.map((_, value) => writeField(value, Expr.Read(writer), isOptional = false, span)))
      val isAlone = columns match
        case List((_, value)) => JsonCode.isOption(value.tpe)
        case _                => false
      callWith(function, elementOf(data), written, List(inChunks(data, span), texts(columns.map(_._1)), Expr.Bool(isAlone), this.function(OnRow(row, body), List(writer))), span)

  private def writeField(value: Expr, writer: Expr, isOptional: Boolean, span: Span): Expr =
    def write(name: String, value: Expr) = helper(s"_csv_put_$name", Nil, List(writer, value), span)
    def text(value: Expr, canMiss: Boolean = true) = helper("_csv_put_text", Nil, List(writer, value, Expr.Bool(canMiss)), span)
    value.tpe.known match
      case Type.String                                   => text(value, canMiss = isOptional)
      case Type.ULong | Type.Half                        => text(JsonCode.textOf(value))
      case _: Type.Whole                                 => write("whole", Expr.Convert(value, Type.Long)(span))
      case Type.Double                                   => write("decimal", value)
      case Type.Float                                    => write("single", value)
      case Type.Bool                                  => write("boolean", value)
      case Type.Data(DataType.Option, List(inner)) =>
        JsonCode.ifPresent(value, inner)(writeField(_, writer, isOptional = true, span))(helper("_csv_put_null", Nil, List(writer), span))
      case Type.Data(definition, _) if JsonCode.hasOnlyNames(definition) =>
        text(Expr.Match(value, definition.cases.map(one => Branch(Pattern.Fits(one, Nil), None, Expr.Text(one.naming.name)))))
      case _ => text(JsonCode.textOf(value))

  // Windows

  /** Types `function(...).over(window)`. */
  def over(name: String, args: List[syntax.Argument], written: syntax.Expr, span: Span, scope: Scope): Expr = scope.rows match
    case Some(RowScope.InMap(windows)) =>
      val (spec, specScope) = written match
        case syntax.Expr.Name(name) =>
          scope.names.get(name) match
            case Some(Entry.Window(expr, outer)) => (expr, outer)
            case _                               => (written, windows.scope)
        case _ => (written, windows.scope)
      Datasets.window(spec) match
        case None => bodies.invalid("'over' needs a window, such as 'Window.partitionBy(...).orderBy(...)'", written.span)
        case Some((parts, order)) => windowOrder(windows, spec, parts, order, specScope).fold(Expr.Invalid)(window => windowResult(windows, name, args, window, order.nonEmpty, span))
    case _ => bodies.invalid("a window can only be used in the 'map' of a Dataset", span)

  /** The variable with the order of the rows in a window. Equal windows share one. */
  private def windowOrder(
      windows: Windows,
      spec: syntax.Expr,
      parts: List[syntax.Argument],
      order: List[syntax.Argument],
      scope: Scope
  ): Option[Expr] =
    windows.orders.find(_._1 == spec).map(found => Expr.Read(found._2)).orElse {
      val element = windows.element
      val codes = parts.map(arg => onRow(arg.value, element, windows.names, None, scope.copy(rows = None)))
      for (code, arg) <- codes.zip(parts) if code.body != Expr.Invalid do typer.whenKnown(typer.checkKey(code.body.tpe, arg.span))
      val keys = ordered(order, element, windows.names, Nil, "orderBy", scope.copy(rows = None))
      keys.filter(_ => !codes.exists(_.body == Expr.Invalid)).map { (key, isBefore, _, _) =>
        val partition = together(codes, element)
        val made = helper(
          "_window",
          List(element, partition.body.tpe, key.body.tpe),
          List(Expr.Read(windows.columns), Expr.Read(windows.size), function(partition), function(key), isBefore),
          spec.span
        )
        val variable = Variable("window", made.tpe, mutable = false)
        windows.orders :+= (spec, variable, made)
        Expr.Read(variable)
      }
    }

  private def windowResult(windows: Windows, name: String, args: List[syntax.Argument], window: Expr, hasOrder: Boolean, span: Span): Expr =
    val element = windows.element
    val columns = Expr.Read(windows.columns)
    def result(values: Expr): Expr =
      val Type.Data(_, List(tpe)) = values.tpe.known: @unchecked
      val variable = Variable(name, tpe, mutable = false)
      windows.results :+= variable -> values
      Expr.Read(variable)
    if windowOnly(name) && !hasOrder then bodies.invalid(s"'$name' needs a window with 'orderBy'", span)
    else
      name match
        case "rowNumber" | "rank" =>
          if args.nonEmpty then bodies.invalid(s"'$name' takes no arguments, not ${args.length}", span)
          else result(helper(if name == "rank" then "_ranks" else "_rowNumbers", Nil, List(window), span))
        case "lag" | "lead" =>
          args match
            case List(syntax.Argument(None, value, false)) =>
              val code = onRow(value, element, windows.names, None, windows.scope.copy(rows = None))
              if code.body == Expr.Invalid then Expr.Invalid
              else result(helper("_neighbors", List(element, code.body.tpe), List(columns, window, function(code), Expr.Bool(name == "lead")), span))
            case _ => bodies.invalid(s"'$name' takes 1 argument, not ${args.length}", span)
        case _ =>
          val aggregates = Aggregates(element, windows.names, windows.scope)
          val value = aggregateCall(name, args, span, aggregates)
          if value == Expr.Invalid then value
          else
            val (first, update, finish) = folding(aggregates, value, Nil)
            val state = first.asInstanceOf[Expr.Lambda].body.tpe
            result(helper("_windowAggregate", List(element, state, value.tpe), List(columns, window, first, update, finish), span))

  private def withWindows(data: Expr, windows: Windows, code: OnRow, span: Span): Expr =
    val setup = windows.orders.map((_, variable, made) => Statement.Define(variable, made))
    val prepared = tuple(windows.results.map(_._2))
    val all = Variable("windows", prepared.tpe, mutable = false)
    val columns = Variable("columns", columnsOf(windows.element), mutable = false)
    val index = Variable("index", Type.Int, mutable = false)
    val read = windows.results.zipWithIndex.map { case ((variable, _), position) =>
      val values = part(Expr.Read(all), position, windows.results.length)
      Statement.Define(variable, Expr.Builtin(Operation.Get, List(values, Expr.Read(index)), variable.tpe))
    }
    method(
      data,
      "_mapWith",
      List(prepared.tpe, code.body.tpe),
      List(
        Expr.Lambda(List(windows.columns, windows.size), Expr.Block(setup, prepared)),
        Expr.Lambda(List(columns, index, all), Expr.Block(read, onColumns(code, columns, index)))
      ),
      span
    )

  // Joins

  private def join(data: Expr, other: syntax.Expr, condition: syntax.Expr, isLeft: Boolean, span: Span, scope: Scope): Expr =
    val right = bodies.infer(other, None, scope)
    right.tpe.known match
      case Type.Unknown => Expr.Invalid
      case Type.Data(DataType.Dataset, List(second)) =>
        val first = elementOf(data)
        bodies.infer(condition, Some(Type.Function(List(first, second), Type.Bool)), scope.copy(rows = None)) match
          case Expr.Lambda(List(a, b), body) =>
            val all = conditions(bodies.conform(body, Type.Bool, condition))
            val (keys, others) = all.partitionMap(key(_, a, b))
            val key1 = together(keys.map((left, _) => OnRow(a, left)), first)
            val key2 = together(keys.map((_, right) => OnRow(b, right)), second)
            val columns = List(first, second).map(tpe => Variable("columns", columnsOf(tpe), mutable = false))
            val indexes = List("left", "right").map(Variable(_, Type.Int, mutable = false))
            val fits = others.reduceLeftOption(Expr.Both(_, _)).getOrElse(Expr.Bool(true))
            val test = Expr.Lambda(
              List(columns.head, indexes.head, columns.last, indexes.last),
              Expr.WithRow(a, columns.head, indexes.head, Expr.WithRow(b, columns.last, indexes.last, fits))
            )
            val functions = List(function(key1), function(key2), test)
            if all.contains(Expr.Invalid) then Expr.Invalid
            else
              val name = (if isLeft then "_leftJoined" else "_joined") + (if isChunked(data.tpe) then "InChunks" else "")
              val made = helper(name, List(first, second, key1.body.tpe), data :: right :: functions, span)
              withNames(made, Some(under(0, namesOf(data, first)) ++ (if isLeft then Nil else under(1, namesOf(right, second)))), None)
          case Expr.Invalid => Expr.Invalid
          case _            => bodies.invalid("a join needs its condition here, as in '_.id == _.personId'", condition.span)
      case found if isChunked(found) =>
        bodies.invalid("the right side of a join has to fit in memory. Change the sides, or use 'collect()' first", other.span)
      case found => bodies.invalid(s"expected a Dataset, found ${found.show}", other.span)

  private def conditions(test: Expr): List[Expr] = test match
    case Expr.Both(left, right)  => conditions(left) ++ conditions(right)
    case Expr.Block(Nil, result) => conditions(result)
    case other                   => List(other)

  /** The values to compare on both sides, if the condition only says that they are equal. */
  private def key(test: Expr, a: Variable, b: Variable): Either[(Expr, Expr), Expr] = test match
    case Expr.Compare(CompareOp.Equal, left, right) if typer.canBeKey(left.tpe) =>
      def uses(value: Expr, row: Variable) = Bodies.uses(value, row)
      if !uses(left, b) && !uses(right, a) then Left((left, right))
      else if !uses(left, a) && !uses(right, b) then Left((right, left))
      else Right(test)
    case _ => Right(test)
