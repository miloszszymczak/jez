package jez.typed

import jez.syntax
import jez.syntax.Span

private object SqlQueries:

  val operations: Set[String] = Set("where", "filter", "map", "orderBy", "groupBy", "agg", "join", "leftJoin", "take", "drop", "distinct")
  val aggregates: Set[String] = Set("count", "sum", "min", "max", "avg", "countDistinct")

  private def isOwn(definition: DataType, name: String) = definition.isLibrary && definition.name == name && definition.origin == SqlCode.path.mkString(".")

  def isOperation(definition: DataType, name: String): Boolean =
    isOwn(definition, "Query") && operations(name)
      || isOwn(definition, "Table") && (operations(name) || name == "update")
      || isOwn(definition, "QueryGroups") && name == "agg"

  def operationsOf(definition: DataType): Set[String] = (operations ++ Set("update", "agg")).filter(isOperation(definition, _))

  def isQuery(tpe: Type): Boolean = tpe.known match
    case Type.Data(definition, _) => List("Query", "Table", "QueryGroups").exists(isOwn(definition, _))
    case _                        => false

  /** Types the calls of functions such as `sum` in `agg`. */
  trait Groups:
    def call(name: String, args: List[syntax.Argument], span: Span): Expr

  /** A part of a query: its text, and expressions for the values and the other queries in it. `isSimple` tells whether it
    * can stand next to an operator without parentheses.
    */
  private final case class Code(pieces: List[String | Expr], isSimple: Boolean = true)

  /** What an expression stands for. */
  private enum Found:
    /** Some columns of a query. `column` gives each of them. */
    case Columns(column: Int => Expr, start: Int, shape: SqlCode.Shape)
    case Calculated(code: Code)

  /** Something that only the program can do, and not the database. */
  private final class Impossible(val reason: String) extends Exception(reason, null, false, false)
  private def impossible(reason: String): Nothing = throw Impossible(reason)

  private val instead = "Do it with the rows that come back, or write the query as a text"

/** Types the operations of a `Query`. Their arguments are code on a row, as for a `Dataset`, and this translates that code
  * to SQL. Everything that uses no column is evaluated by the program and becomes a value of the query.
  */
private final class SqlQueries(bodies: Bodies, datasets: Datasets, errors: Errors):
  import SqlQueries.*
  import SqlCode.{Shape, call, callOf, number, shapeOf}

  // Operations

  def operation(data: Expr, name: String, written: List[syntax.Argument], span: Span, scope: Scope): Expr =
    for arg <- written do
      if arg.spread then errors.report("only a parameter with '*' takes an argument with '*'", arg.span)
      if name != "update" && arg.name.isDefined then errors.report(s"'$name' has no parameter '${arg.name.get}'", arg.span)
    val args = written.map(_.value)
    def wrongCount(needed: String) = bodies.invalid(s"'$name' takes $needed, not ${args.length}", span)
    if name != "update" && written.exists(_.name.isDefined) then Expr.Invalid
    else
      name match
        case "where" | "filter" => args match
            case List(condition) => where(data, condition, scope)
            case _               => wrongCount("1 argument")
        case "map" => args match
            case List(value) => map(data, value, scope)
            case _           => wrongCount("1 argument")
        case "orderBy" => if args.isEmpty then bodies.invalid("'orderBy' needs at least one column", span) else orderBy(data, args, scope)
        case "groupBy" => if args.isEmpty then bodies.invalid("'groupBy' needs at least one column", span) else groupBy(data, args, span, scope)
        case "agg"     => if args.isEmpty then bodies.invalid("'agg' needs at least one value", span) else aggregate(data, args, span, scope)
        case "update"  => update(data, written, span, scope)
        case "take" | "drop" => args match
            case List(count) =>
              val number = bodies.check(count, Type.Int, scope)
              if number == Expr.Invalid then number else keep(data, callOf(if name == "take" then "_taken" else "_dropped", List(elementOf(data)), rowsOf(data), number))
            case _ => wrongCount("1 argument")
        case "distinct" => if args.isEmpty then keep(data, callOf("_distinctRows", List(elementOf(data)), rowsOf(data))) else wrongCount("no arguments")
        case _ => args match
            case List(other, condition) => join(data, other, condition, isLeft = name == "leftJoin", scope)
            case _                      => wrongCount("a query and a condition")

  private def isTable(data: Expr) = SqlCode.isOwn(data.tpe, "Table")
  private def elementOf(data: Expr): Type = data.tpe.known.asInstanceOf[Type.Data].args.last

  private def rowsOf(data: Expr): Expr = if isTable(data) then callOf("_rowsOfTable", List(elementOf(data)), data) else data

  /** A query that is ready for a step, so that nothing that comes later in SQL is there yet. */
  private def ready(data: Expr, step: String): (Statement, Variable) =
    val made = callOf(step, List(elementOf(data)), rowsOf(data))
    val query = Variable("query", made.tpe, mutable = false)
    (Statement.Define(query, made), query)

  private def columnsOf(query: Variable, element: Type, start: Int = 0, count: Option[Shape] = None): Found =
    Found.Columns(index => callOf("_columnOf", List(elementOf(Expr.Read(query))), Expr.Read(query), number(index)), start, count.getOrElse(shapeOf(element)))

  private def named(data: Expr, element: Type): Datasets.Names = datasets.namesOf(data, element)

  /** Translates something that `argument` says, or reports why that doesn't work. */
  private def translated[T](argument: syntax.Expr)(work: => T): Option[T] =
    try Some(work)
    catch
      case problem: Impossible =>
        errors.report(problem.reason, argument.span)
        None

  private def where(data: Expr, condition: syntax.Expr, scope: Scope): Expr =
    val element = elementOf(data)
    val code = datasets.onRow(condition, element, named(data, element), Some(Type.Bool), scope)
    if isBroken(code.body) then Expr.Invalid
    else
      val (setup, query) = ready(data, "_forWhere")
      translated(condition)(textOf(code.body, Map(code.row -> columnsOf(query, element)))).fold(Expr.Invalid) { code =>
        val made = Expr.Block(List(setup), callOf("_where", List(element), Expr.Read(query), sqlOf(code)))
        keep(data, if isTable(data) then callOf("_tableOf", List(element), made) else made)
      }

  /** A step that doesn't change the columns keeps their names. */
  private def keep(from: Expr, to: Expr): Expr = datasets.keepNames(from, to)

  private def isBroken(value: Expr) = value == Expr.Invalid || value.tpe.known == Type.Unknown

  private def orderBy(data: Expr, args: List[syntax.Expr], scope: Scope): Expr =
    val element = elementOf(data)
    val names = named(data, element)
    val (setup, query) = ready(data, "_forOrder")
    val keys = args.map { arg =>
      val (value, isDown) = arg match
        case syntax.Expr.Call(syntax.Expr.Name("desc"), List(syntax.Argument(None, value, false))) => (value, true)
        case value                                                                       => (value, false)
      val code = datasets.onRow(value, element, names, None, scope)
      if isBroken(code.body) then None
      else translated(value) {
        val env = Map(code.row -> columnsOf(query, element))
        if isConstant(code.body, env) then impossible("this is the same for all rows, so it says nothing about their order")
        val found = textOf(code.body, env)
        if isDown then Code(found.pieces :+ " desc") else found
      }
    }
    if keys.exists(_.isEmpty) then Expr.Invalid
    else keep(data, Expr.Block(List(setup), callOf("_ordered", List(element), Expr.Read(query), sqlsOf(keys.flatten))))

  private def map(data: Expr, arg: syntax.Expr, scope: Scope): Expr =
    val element = elementOf(data)
    val names = named(data, element)
    val (setup, query) = ready(data, "_forMap")
    val isFunction = arg match
      case _: (syntax.Expr.Lambda | syntax.Expr.ShortLambda | syntax.Expr.MatchLambda) => true
      case _                                                                       => false
    val parts = if isFunction then List((arg, lastName(arg))) else datasets.items(arg).map(unnamed)
    val codes = parts.map((value, _) => datasets.onRow(value, element, names, None, scope))
    datasets.checkSize(codes.length, arg.span)
    if codes.exists(code => isBroken(code.body)) || codes.length > DataType.largestTuple then Expr.Invalid
    else
      val types = codes.map(_.body.tpe)
      val columns = codes.zip(parts).map { case (code, (value, _)) =>
        translated(value)(leavesOf(code.body, Map(code.row -> columnsOf(query, element))))
      }
      if columns.exists(_.isEmpty) || !isRow(types, arg.span) then Expr.Invalid
      else
        val made = Expr.Block(List(setup), callOf("_mapped", List(element, together(types)), Expr.Read(query), sqlsOf(columns.flatten.flatten)))
        datasets.withNames(made, Some(datasets.itemNames(parts.map(_._2).zip(types))), None)

  /** A field also gives its name to a column if a function reads it, as in `_.name`. */
  private def unnamed(item: syntax.Expr): (syntax.Expr, Option[String]) = datasets.unnamed(item) match
    case (value, None) => (value, lastName(value))
    case found         => found
  private def lastName(value: syntax.Expr): Option[String] = value match
    case syntax.Expr.ShortLambda(_, syntax.Expr.Select(_: (syntax.Expr.Placeholder | syntax.Expr.Brackets), name)) => Some(name)
    case _ => None

  private def together(types: List[Type]): Type = types match
    case List(only) => only
    case several    => Type.tuple(several)

  private def isRow(types: List[Type], span: Span): Boolean =
    val problem = types.flatMap(SqlCode.problem(_, isRow = true)).headOption
    for text <- problem do errors.report(text, span)
    problem.isEmpty

  private def groupBy(data: Expr, args: List[syntax.Expr], span: Span, scope: Scope): Expr =
    val element = elementOf(data)
    val names = named(data, element)
    val (setup, query) = ready(data, "_forGroups")
    val codes = args.map(datasets.onRow(_, element, names, None, scope))
    datasets.checkSize(codes.length, span)
    if codes.exists(code => isBroken(code.body)) || codes.length > DataType.largestTuple then Expr.Invalid
    else
      val keys = codes.zip(args).map { (code, arg) =>
        translated(arg) {
          val env = Map(code.row -> columnsOf(query, element))
          if isConstant(code.body, env) then impossible("this is the same for all rows, so it makes no groups")
          leavesOf(code.body, env)
        }
      }
      val types = codes.map(_.body.tpe)
      if keys.exists(_.isEmpty) || !isRow(types, span) then Expr.Invalid
      else
        val keyNames = args.zipWithIndex.collect {
          case (syntax.Expr.Name(name), index)                                                                    => name -> index
          case (syntax.Expr.ShortLambda(_, syntax.Expr.Select(syntax.Expr.Placeholder(_), name)), index) => name -> index
        }.map((name, index) => name -> (if args.length == 1 then Nil else List(index)))
        val made = Expr.Block(List(setup), callOf("_groupedBy", List(element, together(types)), Expr.Read(query), sqlsOf(keys.flatten.flatten)))
        datasets.groups.put(made, (names, keyNames))
        made

  private def aggregate(data: Expr, args: List[syntax.Expr], span: Span, scope: Scope): Expr =
    // Without `groupBy`, all rows are one group.
    val isGrouped = SqlCode.isOwn(data.tpe, "QueryGroups")
    val (setup, groups) =
      if isGrouped then
        val variable = Variable("groups", data.tpe, mutable = false)
        (List(Statement.Define(variable, data)), variable)
      else
        val (setup, query) = ready(data, "_forGroups")
        val made = callOf("_groupedBy", List(elementOf(data), Type.Bool), Expr.Read(query), sqlsOf(Nil))
        val variable = Variable("groups", made.tpe, mutable = false)
        (List(setup, Statement.Define(variable, made)), variable)
    val Type.Data(_, List(keyType, element)) = groups.tpe.known: @unchecked
    val (names, keyNames) = if isGrouped then Option(datasets.groups.get(origin(data))).getOrElse((named(data, element), Nil)) else (named(data, element), Nil)
    val types = List(element, keyType)
    val key = Variable("key", keyType, mutable = false)
    val calls = Aggregated(names, element, scope, Found.Columns(index => callOf("_groupColumnOf", types, Expr.Read(groups), number(index)), 0, shapeOf(element)))
    val outer = datasets.inside(scope)
    val hidden = names.map((name, _) => name -> Entry.Unusable(s"a group has many values of '$name'. Use a function such as 'max($name)', or put '$name' in 'groupBy'")).toMap
    val inner = outer.copy(names = outer.names ++ hidden ++ datasets.entries(Expr.Read(key), keyNames), rows = Some(RowScope.InQuery(calls)))
    val parts = args.map(unnamed)
    val values = parts.map((value, _) => bodies.infer(value, None, inner))
    datasets.checkSize(values.length, span)
    if values.exists(isBroken) || values.length > DataType.largestTuple then Expr.Invalid
    else
      val keys: Map[Variable, Found] =
        if isGrouped then Map(key -> Found.Columns(index => callOf("_keyColumnOf", types, Expr.Read(groups), number(index)), 0, shapeOf(keyType))) else Map.empty
      val columns = values.zip(parts).map { case (value, (written, _)) => translated(written)(leavesOf(value, keys ++ calls.found)) }
      if columns.exists(_.isEmpty) || !isRow(values.map(_.tpe), span) then Expr.Invalid
      else
        val made = Expr.Block(setup, callOf("_aggregated", types :+ together(values.map(_.tpe)), Expr.Read(groups), sqlsOf(columns.flatten.flatten)))
        datasets.withNames(made, Some(datasets.itemNames(parts.map(_._2).zip(values.map(_.tpe)))), None)

  private def origin(value: Expr): AnyRef = value match
    case Expr.Read(variable) => variable
    case _                   => value

  private final class Aggregated(names: Datasets.Names, element: Type, scope: Scope, columns: Found) extends Groups:
    /** What the variables stand for that the calls became. */
    var found: Map[Variable, Found] = Map.empty

    def call(name: String, args: List[syntax.Argument], span: Span): Expr =
      val count = if name == "count" then 0 else 1
      for arg <- args if arg.name.isDefined do errors.report(s"'$name' has no parameter '${arg.name.get}'", arg.span)
      def result(tpe: Type, pieces: (String | Expr)*): Expr =
        val variable = Variable(name, tpe, mutable = false)
        found += variable -> Found.Calculated(Code(pieces.toList))
        Expr.Read(variable)
      if args.length != count then bodies.invalid(s"'$name' takes ${Bodies.count(count, "argument")}, not ${args.length}", span)
      else if count == 0 then result(Type.Long, "count(*)")
      else
        val arg = args.head.value
        val code = datasets.onRow(arg, element, names, None, scope.copy(rows = None))
        if isBroken(code.body) then Expr.Invalid
        else
          val (inner, isOptional) = code.body.tpe.known match
            case Type.Data(DataType.Option, List(inner)) => (inner.known, true)
            case other                                   => (other, false)
          val tpe = inner.known
          def made(found: Type) = if isOptional then Type.option(found) else found
          def wrong(reason: String) = bodies.invalid(s"'$name' doesn't work here, because ${tpe.show} $reason", span)
          translated(arg)(textOf(code.body, Map(code.row -> columns))).fold(Expr.Invalid) { value =>
            val pieces = value.pieces
            name match
              case "countDistinct" => result(Type.Long, ("count(distinct " :: pieces) :+ ")"*)
              case "min" | "max" =>
                if !bodies.isOrdered(tpe) || tpe == Type.Bool then wrong(s"doesn't extend Ordered[${tpe.show}]") else result(made(tpe), (s"$name(" :: pieces) :+ ")"*)
              case _ if !tpe.isNumber && !tpe.isExact && !tpe.onlyStores => wrong("is not a number")
              case "sum" =>
                if tpe.isExact then result(made(tpe), ("sum(" :: pieces) :+ ")"*)
                else if tpe.holdsWhole then result(made(Type.Long), ("sum(" :: pieces) :+ ")::int8"*)
                else result(made(Type.Double), ("sum((" :: pieces) :+ ")::float8)"*)
              case _ =>
                if tpe.isExact then result(made(tpe), ("avg(" :: pieces) :+ ")"*) else result(made(Type.Double), ("avg((" :: pieces) :+ ")::float8)"*)
          }

  private def join(data: Expr, other: syntax.Expr, condition: syntax.Expr, isLeft: Boolean, scope: Scope): Expr =
    val right = bodies.infer(other, None, scope)
    if isBroken(right) then Expr.Invalid
    else if !SqlCode.isOwn(right.tpe, "Query") && !isTable(right) then bodies.invalid(s"expected a Query, found ${right.tpe.show}", other.span)
    else
      val (first, second) = (elementOf(data), elementOf(right))
      bodies.infer(condition, Some(Type.Function(List(first, second), Type.Bool)), scope.copy(rows = None)) match
        case Expr.Lambda(List(a, b), body) if !isBroken(body) =>
          val test = bodies.conform(body, Type.Bool, condition)
          val shape = shapeOf(first)
          val result = if isLeft && !JsonCode.isOption(second) then Type.option(second) else second
          val (setup1, query1) = ready(data, "_forJoin")
          val (setup2, query2) = ready(right, "_forMap")
          val pair = Type.tuple(List(first, result))
          val paired = callOf("_paired", List(first, second, pair), Expr.Read(query1), Expr.Read(query2), Expr.Bool(isLeft))
          val query = Variable("query", paired.tpe, mutable = false)
          if test == Expr.Invalid then Expr.Invalid
          else translated(condition)(textOf(test, Map(a -> columnsOf(query, first, 0, Some(shape)), b -> columnsOf(query, second, shape.fields.length, Some(shapeOf(second)))))).fold(Expr.Invalid) { code =>
            val made = Expr.Block(List(setup1, setup2, Statement.Define(query, paired)), callOf("_joinedOn", List(pair), Expr.Read(query), sqlOf(code)))
            val names = datasets.under(0, named(data, first)) ++ (if isLeft then Nil else datasets.under(1, named(right, second)))
            datasets.withNames(made, Some(names), None)
          }
        case Expr.Lambda(_, _) | Expr.Invalid => Expr.Invalid
        case _                                => bodies.invalid("a join needs its condition here, as in '_.id == _.userId'", condition.span)

  /** `table.where(id == 3).update(name = "Ann", visits = visits + 1)` */
  private def update(data: Expr, args: List[syntax.Argument], span: Span, scope: Scope): Expr =
    val element = elementOf(data)
    val names = named(data, element)
    val fields = SqlCode.fieldsOf(element.known.asInstanceOf[Type.Data])
    val (setup, query) = ready(data, "_forUpdate")
    val twice = args.flatMap(_.name).diff(args.flatMap(_.name).distinct).headOption
    for name <- twice do errors.report(s"'$name' gets a value twice", span)
    val set = args.map { arg =>
      arg.name match
        case None => { errors.report("'update' needs the names of the fields that change, as in 'update(name = \"Ann\")'", arg.span); None }
        case Some(name) => fields.find(_._1.name == name) match
            case None => { errors.report(s"${element.show} has no field '$name'", arg.span); None }
            case Some((field, tpe)) =>
              val code = datasets.onRow(arg.value, element, names, Some(tpe), scope)
              if isBroken(code.body) then None
              else translated(arg.value)(SqlCode.columnOf(field) -> textOf(code.body, Map(code.row -> columnsOf(query, element))))
    }
    if args.isEmpty then bodies.invalid("'update' needs the fields that change, as in 'update(name = \"Ann\")'", span)
    else if set.exists(_.isEmpty) || twice.isDefined then Expr.Invalid
    else
      val texts = Expr.MakeArray(Type.String, set.flatten.map((name, _) => Expr.Text(name)))
      Expr.Block(List(setup), callOf("_updated", List(element), Expr.Read(query), texts, sqlsOf(set.flatten.map(_._2))))

  // Translating

  /** A `Sql` that the program puts together while it runs. */
  private def sqlOf(code: Code): Expr = SqlCode.query(code.pieces.map {
    case text: String => PrintPiece.Characters(text)
    case value: Expr  => PrintPiece.Value(value)
  })

  private def sqlsOf(codes: List[Code]): Expr = Expr.MakeArray(call("_noQuery").tpe, codes.map(sqlOf))

  private def isConstant(value: Expr, env: Map[Variable, Found]): Boolean = !env.keys.exists(Bodies.uses(value, _))

  /** A value that the program has. */
  private def constant(value: Expr): Code = value match
    case Expr.WholeNumber(number, _) if number >= 0 => Code(List(number.toString))
    case Expr.Bool(flag)                            => Code(List(flag.toString))
    case _ =>
      for problem <- SqlCode.problem(value.tpe, isRow = false) do impossible(problem)
      if value.tpe.known.isInstanceOf[Type.Open] then impossible("nothing here tells the type of this value")
      Code(List(value))

  private def joined(parts: (String | Code)*): Code = Code(parts.toList.flatMap {
    case text: String => List(text)
    case code: Code   => code.pieces
  })
  private def operator(left: Code, symbol: String, right: Code): Code = joined(inParentheses(left), s" $symbol ", inParentheses(right)).copy(isSimple = false)
  private def inParentheses(code: Code): Code = if code.isSimple then code else joined("(", code, ")")

  /** With the type, where nothing else tells it to the database. */
  private def withType(value: Expr, code: Code, env: Map[Variable, Found]): Code =
    if isConstant(value, env) then joined(inParentheses(code), s"::${SqlCode.typeName(value.tpe).get}") else code

  /** The columns of a result. A record or a tuple has several. */
  private def leavesOf(value: Expr, env: Map[Variable, Found]): List[Code] = value match
    case Expr.Block(Nil, result) => leavesOf(result, env)
    case Expr.Block(Statement.Define(variable, value) :: rest, result) => leavesOf(Expr.Block(rest, result), env + (variable -> foundFor(value, env)))
    case Expr.Create(dataCase, _, args, _) =>
      shapeOf(value.tpe) match
        case Shape.Group(data, false, parts) => parts.flatMap { (parameter, _) =>
            val given_ = args.find(_.parameter eq parameter).map(_.value).getOrElse(Expr.Default(parameter, dataCase, data.args))
            leavesOf(given_, env)
          }
        case _ => List(withType(value, textOf(value, env), env))
    case _ =>
      if isConstant(value, env) then
        if value.tpe.known == Type.Unit then impossible("this has no value")
        if shapeOf(value.tpe).isInstanceOf[Shape.Group] then impossible("a record of the program can't be a part of the result of a query")
        List(withType(value, textOf(value, env), env))
      else
        foundFor(value, env) match
          case Found.Columns(column, start, shape) => shape.fields.indices.toList.map(index => Code(List(column(start + index))))
          case Found.Calculated(code)              => List(code)

  private def textOf(value: Expr, env: Map[Variable, Found]): Code = foundFor(value, env) match
    case Found.Calculated(code)                       => code
    case Found.Columns(column, start, Shape.Leaf(_)) => Code(List(column(start)))
    case Found.Columns(_, _, shape)                  => impossible(s"this is a whole ${shape.tpe.show}. Use one of its fields")

  private def isNull(value: Expr, env: Map[Variable, Found]): Code = foundFor(value, env) match
    case Found.Columns(column, start, shape) =>
      val all = shape.fields.indices.toList.map(index => Code(List(column(start + index), " is null"), isSimple = false))
      all.reduceLeft(operator(_, "and", _))
    case Found.Calculated(code) => joined(inParentheses(code), " is null").copy(isSimple = false)

  private def not(code: Code): Code = code.pieces match
    case List(column, " is null") => Code(List(column, " is not null"), isSimple = false)
    case _                        => joined("not ", inParentheses(code)).copy(isSimple = false)

  private def isNone(value: Expr): Boolean = value match
    case Expr.Create(dataCase, _, Nil, _) => (dataCase.definition eq DataType.Option) && dataCase.name == "None"
    case _                                => false

  private def foundFor(value: Expr, env: Map[Variable, Found]): Found =
    if isConstant(value, env) then Found.Calculated(constant(value))
    else
      value match
        case Expr.Read(variable) => env(variable)
        case Expr.Block(Nil, result) => foundFor(result, env)
        case Expr.Block(Statement.Define(variable, value) :: rest, result) if !variable.mutable => foundFor(Expr.Block(rest, result), env + (variable -> foundFor(value, env)))
        case Expr.Field(target, dataCase, index, _) if !dataCase.definition.isLibrary || dataCase.definition.isTuple =>
          val field = dataCase.parameters(index)
          foundFor(target, env) match
            case Found.Columns(column, start, Shape.Group(_, _, parts)) =>
              val before = parts.takeWhile(_._1 ne field)
              val part = parts.lift(before.length).getOrElse(impossible(s"'${field.name}' has '@skip', so it has no column"))
              Found.Columns(column, start + before.map(_._2.fields.length).sum, part._2)
            case _ => impossible(s"'${field.name}' is inside of a column with JSON, where a query can't look this way. Write the query as a text, with '->>'")
        // `Some(x)` is the value itself.
        case Expr.Create(dataCase, _, List(Argument(_, inner)), _) if (dataCase.definition eq DataType.Option) || (dataCase.definition eq DataType.Text) => foundFor(inner, env)
        case _ => Found.Calculated(calculated(value, env))

  private def calculated(value: Expr, env: Map[Variable, Found]): Code =
    def code(part: Expr) = textOf(part, env)
    value match
      case Expr.Both(left, right)   => operator(code(left), "and", code(right))
      case Expr.Either(left, right) => operator(code(left), "or", code(right))
      case Expr.Not(operand)        => not(code(operand))
      case Expr.Negate(operand)     => joined("-", inParentheses(code(operand))).copy(isSimple = false)
      case Expr.Compare(op, left, right) => compare(op, left, right, env)
      case Expr.Arithmetic(op, left, right) =>
        if op == ArithmeticOp.Remainder && !left.tpe.holdsWhole then impossible("a database has no '%' for a Double or a Float")
        val symbol = op match
          case ArithmeticOp.Add                => "+"
          case ArithmeticOp.Subtract           => "-"
          case ArithmeticOp.Multiply           => "*"
          // The second space tells other databases that whole numbers are divided.
          case ArithmeticOp.Divide             => if left.tpe.holdsWhole then "/ " else "/"
          case ArithmeticOp.Remainder          => "%"
          case ArithmeticOp.And                => "&"
          case ArithmeticOp.Or                 => "|"
          case ArithmeticOp.Xor                => "#"
          case ArithmeticOp.ShiftLeft          => "<<"
          case ArithmeticOp.ShiftRight         => ">>"
          case ArithmeticOp.ShiftRightUnsigned => impossible("a database has no '>>>'")
        operator(withType(left, code(left), env), symbol, withType(right, code(right), env))
      case Expr.Join(left, right) => operator(withType(left, code(left), env), "||", withType(right, code(right), env))
      case Expr.Format(pieces) =>
        val parts = pieces.map {
          case PrintPiece.Characters(text) => joined(constant(Expr.Text(text)), "::text")
          case PrintPiece.Value(part) =>
            val tpe = part.tpe.known
            if tpe != Type.String && !tpe.holdsWhole then impossible(s"a database doesn't write ${JsonCode.article(tpe)} the same way as jez. $instead")
            joined(inParentheses(code(part)), "::text")
        }
        parts.reduceLeft(operator(_, "||", _))
      case Expr.If(condition, yes, no) =>
        joined("case when ", code(condition), " then ", withType(yes, code(yes), env), " else ", withType(no, code(no), env), " end")
      case Expr.Convert(from, tpe) =>
        val name = SqlCode.typeName(tpe).getOrElse(impossible(s"a database has no ${tpe.show}"))
        val found = code(from)
        // A database would round.
        if tpe.holdsWhole && !from.tpe.holdsWhole then joined("trunc(", found, s")::$name") else joined(inParentheses(found), s"::$name")
      case Expr.Size(target) => size(target, code(target))
      case Expr.Call(function, _, receiver, args, _) if function.isLibrary => libraryCall(function, receiver, args.map(_.value), env)
      case Expr.Field(target, dataCase, index, _) => timePart(dataCase.parameters(index).name, target, env)
      case Expr.Call(function, _, _, _, _) => impossible(s"a database can't call '${function.name}'. $instead")
      case Expr.Match(value, branches)       => choice(value, branches, env)
      case _                                 => impossible(s"a database can't run this. $instead")

  /** `match` on an optional, or on values without anything in them. */
  private def choice(value: Expr, branches: List[Branch], env: Map[Variable, Found]): Code =
    def no: Nothing = impossible(s"a database can't run this 'match'. It can only have cases for whole values, 'Some(x)', 'None' and '_'. $instead")
    def result(body: Expr, env: Map[Variable, Found]) = withType(body, textOf(body, env), env)
    def test(pattern: Pattern): Option[Code] = pattern match
      case Pattern.Anything                                                                     => None
      case Pattern.Is(found)                                                                    => Some(operator(textOf(value, env), "=", constant(found)))
      case Pattern.Fits(one, _) if (one.definition eq DataType.Option) && one.name == "None" => Some(isNull(value, env))
      case Pattern.Fits(one, List(Pattern.Anything | Pattern.Bind(_, Pattern.Anything))) if one.definition eq DataType.Option => Some(not(isNull(value, env)))
      case Pattern.Fits(one, Nil) if JsonCode.hasOnlyNames(one.definition) => Some(operator(textOf(value, env), "=", Code(List(Expr.Text(one.naming.name)))))
      case Pattern.OneOf(options) => Some(options.map(test(_).getOrElse(no)).reduceLeft(operator(_, "or", _)))
      case _                      => no
    val cases = branches.map { branch =>
      if branch.guard.isDefined then no
      val inner = branch.pattern match
        case Pattern.Fits(_, List(Pattern.Bind(variable, _))) => env + (variable -> withoutOption(foundFor(value, env)))
        case Pattern.Bind(variable, Pattern.Anything)         => env + (variable -> foundFor(value, env))
        case _                                                => env
      val pattern = branch.pattern match
        case Pattern.Bind(_, Pattern.Anything) => Pattern.Anything
        case other                             => other
      (test(pattern), branch, inner)
    }
    cases match
      // What `getOrElse` becomes
      case List((_, Branch(Pattern.Fits(_, List(Pattern.Bind(variable, _))), _, Expr.Read(found)), _), (_, other, inner)) if variable eq found =>
        joined("coalesce(", textOf(value, env), ", ", result(other.body, inner), ")")
      case _ =>
        val last = cases.indexWhere(_._1.isEmpty) match
          case -1    => cases.length - 1
          case index => index
        val tested = cases.take(last).flatMap((test, branch, inner) => List(joined(" when ", test.get, " then ", result(branch.body, inner))))
        val (_, branch, inner) = cases(last)
        if tested.isEmpty then textOf(branch.body, inner) else joined(("case" :: tested) ++ List(" else ", result(branch.body, inner), " end")*)

  private def withoutOption(found: Found): Found = found match
    case Found.Columns(column, start, Shape.Group(data, _, parts)) => Found.Columns(column, start, Shape.Group(data, false, parts))
    case other                                                     => other

  private def size(target: Expr, code: Code): Code = if target.tpe.known == Type.String then joined("length(", code, ")") else joined("cardinality(", code, ")")

  private def compare(op: CompareOp, left: Expr, right: Expr, env: Map[Variable, Found]): Code =
    val isEqual = op == CompareOp.Equal
    def isJson(tpe: Type): Boolean = tpe.known match
      case Type.Data(DataType.Option, List(inner)) => isJson(inner)
      case data: Type.Data                         => SqlCode.kindOf(data).exists(_._1 == 'j')
      case _                                       => false
    if op == CompareOp.Equal || op == CompareOp.NotEqual then
      if isNone(right) then { val found = isNull(left, env); if isEqual then found else not(found) }
      else if isNone(left) then { val found = isNull(right, env); if isEqual then found else not(found) }
      else
        val (a, b) = (textOf(left, env), textOf(right, env))
        if isJson(left.tpe) then impossible("a query can't compare JSON this way. Write it as a text")
        if JsonCode.isOption(left.tpe) || JsonCode.isOption(right.tpe) then
          // `null = null` isn't true in a database, but `None == None` is.
          if isConstant(right, env) then same(a, right, isEqual)
          else if isConstant(left, env) then same(b, left, isEqual)
          else operator(a, if isEqual then "is not distinct from" else "is distinct from", b)
        else operator(a, if isEqual then "=" else "<>", b)
    else
      if JsonCode.isOption(left.tpe) then impossible("'<' and '>' need values that are there. Use 'exists', as in 'age.exists(_ > 18)'")
      val symbol = op match
        case CompareOp.Less        => "<"
        case CompareOp.LessOrEqual => "<="
        case CompareOp.Greater     => ">"
        case _                     => ">="
      operator(textOf(left, env), symbol, textOf(right, env))

  /** Compares with an optional value of the program, in a way that lets the database use an index. */
  private def same(column: Code, value: Expr, isEqual: Boolean): Code =
    Code(List(call("_sameAs", sqlOf(inParentheses(column)), sqlOf(constant(value)), Expr.Bool(isEqual))), isSimple = false)

  private def libraryCall(function: Signature, receiver: Option[Expr], args: List[Expr], env: Map[Variable, Found]): Code =
    def code(part: Expr) = textOf(part, env)
    def no: Nothing = impossible(s"a database can't call '${Bodies.shownName(function.name)}' here. $instead")
    val target = receiver.getOrElse(no)
    val owner = function.owner.getOrElse(no)

    /** The body of a function that gets what is in an optional. */
    def inside(work: Expr): (Expr, Map[Variable, Found]) = work match
      case Expr.Lambda(List(variable), body) =>
        (body, env + (variable -> withoutOption(foundFor(target, env))))
      case _ => no

    (function.name, args) match
      case (symbol @ ("+" | "-" | "*" | "/" | "%"), List(right)) if owner eq DataType.Exact => operator(code(target), symbol, code(right))
      case (Bodies.negation, Nil) if owner eq DataType.Exact => joined("-", inParentheses(code(target))).copy(isSimple = false)
      case ("isEmpty", Nil) if owner eq DataType.Option  => isNull(target, env)
      case ("nonEmpty", Nil) if owner eq DataType.Option => not(isNull(target, env))
      case ("getOrElse" | "orElse", List(other)) if owner eq DataType.Option =>
        joined("coalesce(", code(target), ", ", withType(other, code(evaluated(other)), env), ")")
      case ("contains", List(other)) if owner eq DataType.Option => joined("coalesce(", operator(code(target), "=", code(other)), ", false)")
      case ("exists", List(work)) if owner eq DataType.Option =>
        val (body, inner) = inside(work)
        operator(not(isNull(target, env)), "and", textOf(body, inner))
      case ("forall", List(work)) if owner eq DataType.Option =>
        val (body, inner) = inside(work)
        operator(isNull(target, env), "or", textOf(body, inner))
      case ("map" | "flatMap", List(work)) if owner eq DataType.Option =>
        val (body, inner) = inside(work)
        foundFor(body, inner) match
          case Found.Columns(column, start, Shape.Leaf(_)) => Code(List(column(start)))
          case _ => joined("case when ", not(isNull(target, env)), " then ", withType(body, textOf(body, inner), inner), " end")
      case ("isEmpty", Nil) if owner eq DataType.Text         => operator(code(target), "=", Code(List("''")))
      case ("nonEmpty", Nil) if owner eq DataType.Text        => operator(code(target), "<>", Code(List("''")))
      case ("size", Nil) if owner eq DataType.Text            => joined("length(", code(target), ")")
      case ("toLowerCase", Nil)                               => joined("lower(", code(target), ")")
      case ("toUpperCase", Nil)                               => joined("upper(", code(target), ")")
      case ("startsWith", List(part)) if owner eq DataType.Text => joined("starts_with(", code(target), ", ", code(part), ")")
      case ("endsWith", List(part)) if owner eq DataType.Text =>
        val end = withType(part, code(part), env)
        operator(joined("right(", code(target), ", length(", end, "))"), "=", end)
      case ("contains", List(part)) if owner eq DataType.Text => operator(joined("strpos(", code(target), ", ", code(part), ")"), ">", Code(List("0")))
      case ("replace", List(old, by)) if owner eq DataType.Text => joined("replace(", code(target), ", ", code(old), ", ", code(by), ")")
      case ("contains", List(value)) if SqlCode.kindOf(target.tpe).exists(_._2) =>
        operator(withType(value, code(value), env), "=", joined("any(", code(target), ")"))
      case ("size", Nil) if SqlCode.kindOf(target.tpe).exists(_._2)     => size(target, code(target))
      case ("isEmpty", Nil) if SqlCode.kindOf(target.tpe).exists(_._2)  => operator(size(target, code(target)), "=", Code(List("0")))
      case ("nonEmpty", Nil) if SqlCode.kindOf(target.tpe).exists(_._2) => operator(size(target, code(target)), ">", Code(List("0")))
      case (name, Nil) if times(name) => timePart(name, target, env)
      case _                          => no

  /** A value for a parameter with `=>`. */
  private def evaluated(value: Expr): Expr = value match
    case Expr.Lambda(Nil, body) => body
    case other                  => other

  private val times = Set("year", "month", "day", "hour", "minute", "date")

  private def timePart(name: String, target: Expr, env: Map[Variable, Found]): Code =
    val isTime = target.tpe.known match
      case data: Type.Data => SqlCode.kindOf(data).exists((kind, isArray) => !isArray && (kind == 'd' || kind == 't' || kind == 'u'))
      case _               => false
    if !isTime || !times(name) then impossible(s"a database can't call '$name' here. $instead")
    val found = textOf(target, env)
    if name == "date" then joined(inParentheses(found), "::date") else joined(s"extract($name from ", found, ")::int4")
