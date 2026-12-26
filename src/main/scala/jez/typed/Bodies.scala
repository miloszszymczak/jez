package jez.typed

import scala.annotation.tailrec
import scala.collection.mutable

import jez.core.Effect
import jez.syntax
import jez.syntax.{Definition, Modifier, ParamKind, Span, TextPiece, Variance}

/** What a name in a block stands for. */
private enum Entry:
  case Defined(variable: Variable)

  /** Defined further down in the block, so it hides outer names but can't be used yet. */
  case Later

  /** A function that is defined inside another one. */
  case Function(signature: Signature)

  /** A parameter with `=>`, which holds a function that gives its value. */
  case OnDemand(variable: Variable)

  /** A changeable field, in a function value that is made before the object exists. */
  case Unfinished

  /** Its definition has an error. */
  case Broken

  /** The value of a column in the current row of a `Dataset`. */
  case Column(value: Expr)

  /** A column that can't be used here, for the given reason. */
  case Unusable(reason: String)

  /** A window with a name. Its columns only get a meaning where a `Dataset` uses it. */
  case Window(expr: syntax.Expr, scope: Scope)

/** The function or function value that `?` ends. The result type of a function
  * value can be missing until a `?` in it says something about it.
  */
private final class Ending(var result: Option[Type]):
  /** What the `?` left open, and where it is. */
  var open: Option[(Type.Open, Span)] = None

/** What code can name. `owner` is the type whose body the code is in, and
  * `self` is `this`, which only methods have. `placeholders` are the
  * parameters that `_` stands for. `unfinished` is set in a class body until
  * every field has a value, and holds the variables of the changeable fields.
  * `outside` holds the changeable variables around the closest function value,
  * which can read them but not change them. `ending` is empty outside of
  * functions, such as in a default or the body of a class. `rows` is set in the
  * arguments of some operations of a `Dataset`. `typeParams` are all type
  * parameters of the code around, also those whose names something hides.
  */
private final case class Scope(
    names: Map[String, Entry],
    typeNames: Typer.TypeNames,
    owner: Option[DataType],
    self: Option[Variable],
    placeholders: List[Variable] = Nil,
    unfinished: Option[Set[Variable]] = None,
    outside: Set[Variable] = Set.empty,
    ending: Option[Ending] = None,
    rows: Option[RowScope] = None,
    typeParams: List[TypeParam] = Nil,
    test: Option[TestSections] = None
)

/** The sections of a test that have a text, each with the offset where it starts and what it shows, such as `given an empty list`. */
private final case class TestSections(named: List[(Int, String)])

private object Bodies:
  /** The closest number with 16 bits. */
  private def asHalf(value: BigDecimal): Double =
    val near = java.lang.Float.floatToFloat16(value.toFloat)
    // Rounding to a `Float` first can end at a neighbour.
    val choices = List(near.toInt, near - 1, near + 1).map(bits => java.lang.Float.float16ToFloat(bits.toShort).toDouble)
    val closest = choices.filter(one => !one.isNaN && !one.isInfinite).minByOption(one => (BigDecimal(one) - value).abs)
    if java.lang.Float.float16ToFloat(near).isInfinite then Double.PositiveInfinity else closest.getOrElse(0.0)


  /** Stands for a function that gets a line of `then`. No source can have this name. */
  private val line = "line:"

  private val injectForm = "'inject' needs the type to create, and in parentheses what the program itself creates, as in 'inject[App](settings)'"

  /** What only functions with `@test` can call. */
  private val inTests = Set("given", "when", "then", "check")

  /** The internal name of the method that defines `-v`. */
  val negation = "-()"

  /** A name for a value that has none in the source. The space keeps it apart from those that do. */
  private val hidden = "a value"

  /** How a method is written in jez. */
  def shownName(name: String): String = if name == negation then "-" else name

  /** The methods of collections whose elements have positions. */
  private[typed] val needsPositions = Set("indexOf", "reversed", "sorted", "distinct")

  private[typed] val conversions = (Type.wholes ++ List(Type.Half, Type.Float, Type.Double)).map(tpe => s"to${tpe.name}" -> tpe).toMap

  private val arithmetic = Map(
    "+" -> ArithmeticOp.Add,
    "-" -> ArithmeticOp.Subtract,
    "*" -> ArithmeticOp.Multiply,
    "/" -> ArithmeticOp.Divide,
    "%" -> ArithmeticOp.Remainder,
    "&" -> ArithmeticOp.And,
    "|" -> ArithmeticOp.Or,
    "^" -> ArithmeticOp.Xor,
    "<<" -> ArithmeticOp.ShiftLeft,
    ">>" -> ArithmeticOp.ShiftRight,
    ">>>" -> ArithmeticOp.ShiftRightUnsigned
  )
  private val comparisons = Map(
    "==" -> CompareOp.Equal,
    "!=" -> CompareOp.NotEqual,
    "<" -> CompareOp.Less,
    "<=" -> CompareOp.LessOrEqual,
    ">" -> CompareOp.Greater,
    ">=" -> CompareOp.GreaterOrEqual
  )

  /** Whether code uses a variable. */
  def uses(code: Any, variable: Variable): Boolean = code match
    case Expr.Read(found)   => found eq variable
    case _: (Type | Signature | DataCase | Parameter | Variable) => false
    case parts: Iterable[?] => parts.exists(uses(_, variable))
    case part: Product      => part.productIterator.exists(uses(_, variable))
    case _                  => false

  /** Gives a variable another name in code that nothing else holds. */
  def renamed(code: Expr, from: Variable, to: Variable): Expr = Expr.Block(List(Statement.Define(from, Expr.Read(to))), code)

  /** The function that an argument for a parameter with `=>` becomes. */
  def onDemand(value: syntax.Expr): syntax.Expr = syntax.Expr.Lambda(Nil, value)(using value.span)

  def count(number: Int, what: String): String = number match
    case 0 => s"no ${what}s"
    case 1 => s"1 $what"
    case _ => s"$number ${what}s"

  def describe(statement: syntax.Statement): String = statement match
    case _: syntax.Import           => "an import"
    case _: Definition.Value        => "a value"
    case _: Definition.Function     => "a function inside a function"
    case _: Definition.Alias        => "a type alias"
    case _: Definition.Record       => "a record"
    case _: Definition.Class        => "a class"
    case _: Definition.Trait        => "a trait"
    case _: Definition.Enum | _: Definition.EnumCase => "an enum"
    case _: Definition.Object | _: Definition.Companion => "an object"
    case _: Definition.Extension    => "an extension"
    case _: syntax.Expr.Slice       => "a slice"
    case _: syntax.Expr.This        => "'this'"
    case _: syntax.Expr.Brackets    => "'[...]' after a value"
    case _: syntax.Expr.Match       => "'match'"
    case _ => "this"

/** Checks the code inside functions and defaults. */
private final class Bodies(
    typer: Typer,
    errors: Errors,
    types: Map[String, DataType],
    functions: Map[String, Signature],
    values: Map[String, FileValue],
    extensions: String => List[List[Signature]]
):
  import Bodies.*

  private val inference = Inference(errors)
  private val datasets = Datasets(this, typer, errors, inference)
  private val queries = SqlQueries(this, datasets, errors)

  /** What an expression refers to when it names a definition or a member. */
  private enum Meaning:
    case Value(expr: Expr)
    case Function(function: Signature, receiver: Option[Expr], isExact: Boolean)
    case Create(dataCase: DataCase)
    case Copy(receiver: Expr, data: Type.Data)
    case Print(endsLine: Boolean)

    /** An operation of a `Dataset`, whose arguments can name columns. */
    case OnDataset(data: Expr, name: String)

    /** A type such as `List`, whose elements can be written after it. */
    case NewCollection(definition: DataType)

    /** `Bytes(1, 2)`. */
    case NewBytes

    /** `Array.fill` or `Array.tabulate`. */
    case NewArray(function: String)

  private[typed] def invalid(message: String, span: Span): Expr =
    errors.report(message, span)
    Expr.Invalid

  private def notYet(what: String, span: Span): Expr =
    errors.notYet(what, span)
    Expr.Invalid

  // Expressions

  /** Types code that stands on its own, such as a function's body. */
  def complete(expr: syntax.Expr, expected: Type, scope: Scope): Expr = expr match
    case syntax.Expr.Name("_native") if typer.isLibrary => Expr.Native(expected, Set.empty)
    case syntax.Expr.Call(syntax.Expr.Name("_native"), args) if typer.isLibrary => Expr.Native(expected, args.flatMap(effect).toSet)
    case _ => inference.completing(check(expr, expected, scope))

  private def effect(arg: syntax.Argument): Option[Effect] =
    val found = arg.value match
      case syntax.Expr.Text(List(TextPiece.Characters(word))) => Effect.values.find(_.word == word)
      case _                           => None
    if found.isEmpty then errors.report(s"a function in C can only have ${Effect.values.map(one => s"'${one.word}'").mkString(", ")}", arg.value.span)
    found

  /** Types a function with `@test`. What `given` and `when` define belongs to the whole function. */
  def testBody(body: syntax.Expr, result: Type, scope: Scope): Expr =
    val named = List.newBuilder[(Int, String)]
    def isSection(expr: syntax.Statement) = expr match
      case syntax.Expr.Call(syntax.Expr.Name(name @ ("given" | "when" | "then")), _) => isFree(name, scope)
      case _                                                                         => false
    val flat = body match
      case syntax.Expr.Block(statements) =>
        val inner = statements.flatMap {
          case section @ syntax.Expr.Call(syntax.Expr.Name(name), args) if isSection(section) =>
            sectionParts(name, args, section.span) match
              case None => Nil
              case Some((text, inside)) =>
                for text <- text do named += section.span.start -> s"$name $text"
                if name == "then" then List(section) else inside
          case other => List(other)
        }
        // The sections have no value, so they can't end with `Ok(())`.
        val end = (statements.lastOption, result.known) match
          case (Some(last), Type.Data(DataType.Result, _)) if isSection(last) =>
            given Span = last.span
            List(syntax.Expr.Call(syntax.Expr.Name("Ok"), List(syntax.Argument(None, syntax.Expr.UnitValue(), spread = false))))
          case _ => Nil
        syntax.Expr.Block(inner ++ end)(using body.span)
      case other => other
    complete(flat, result, scope.copy(test = Some(TestSections(named.result()))))

  /** The text and the code of `given("text") { ... }`. */
  private def sectionParts(name: String, args: List[syntax.Argument], span: Span): Option[(Option[String], List[syntax.Statement])] = args match
    case List(syntax.Argument(None, syntax.Expr.Block(inside), false)) => Some((None, inside))
    case List(syntax.Argument(None, syntax.Expr.Text(List(TextPiece.Characters(text))), false), syntax.Argument(None, syntax.Expr.Block(inside), false)) =>
      Some((Some(text), inside))
    case _ =>
      errors.report(s"'$name' needs a block, as in '$name { ... }' or '$name(\"an empty list\") { ... }'", span)
      None

  /** `given`, `when`, `then` and `check` in a test. Returns nothing for other names. */
  private def testCall(name: String, call: syntax.Expr.Call, scope: Scope): Option[Expr] = name match
    case Bodies.line =>
      val line = call.args.head.value
      val value = inference.completing(infer(line, None, scope))
      Some(if value.tpe.known == Type.Bool then checked(value, line.span, scope) else notForgotten(value, line.span))
    case "check" if isFree(name, scope) =>
      call.args match
        case List(syntax.Argument(None, condition, false)) => Some(checked(check(condition, Type.Bool, scope), condition.span, scope))
        case args =>
          ignoreArguments(args, scope)
          Some(invalid("'check' takes one condition, as in 'check(total == 5)'", call.span))
    case "then" if isFree(name, scope) =>
      sectionParts(name, call.args, call.span).map { (_, inside) =>
        val lines = inside.map {
          case line: syntax.Expr => syntax.Expr.Call(syntax.Expr.Name(Bodies.line)(using line.span), List(syntax.Argument(None, line, spread = false)(using line.span)))(using line.span)
          case other             => other
        }
        block(lines, scope)(infer(_, Some(Type.Unit), _), Type.Unit, call.span)
      }.orElse(Some(Expr.Invalid))
    case "given" | "when" if isFree(name, scope) =>
      Some(invalid(s"'$name' has to stand directly in the function with '@test'", call.span))
    case _ => None

  /** Reports a condition of a test that doesn't hold, with the values of both sides of a comparison. */
  private def checked(condition: Expr, span: Span, scope: Scope): Expr =
    val sections = scope.test.toList.flatMap(_.named).filter(_._1 <= span.start).map(_._2)
    val start = s"${typer.placeOf(span)}: ${typer.codeAt(span)}" + (if sections.isEmpty then "" else sections.mkString("\n  ", ", ", ""))
    def failed(pieces: PrintPiece*) =
      val function = Library.standard.function("_test_failed")
      Expr.Call(function, Nil, None, List(Argument(function.parameters.head, Expr.Format(PrintPiece.Characters(start) :: pieces.toList))), isExact = false)(span)
    def shown(value: Expr) =
      val quote = if value.tpe.known == Type.String then List(PrintPiece.Characters("\"")) else Nil
      quote ++ (PrintPiece.Value(value) :: quote)
    def canShow(tpe: Type) = tpe.known != Type.Unknown && !Members.holdsFunction(tpe) && !Datasets.isChunked(tpe)
    condition match
      case _ if isUnknown(condition) => Expr.Invalid
      case Expr.Compare(op, left, right) if canShow(left.tpe) && canShow(right.tpe) =>
        val sides = List(Variable("left", left.tpe, mutable = false), Variable("right", right.tpe, mutable = false))
        val List(first, second) = sides.map(Expr.Read(_)): @unchecked
        val pieces = List(PrintPiece.Characters("\n  left:  ")) ++ shown(first) ++ List(PrintPiece.Characters("\n  right: ")) ++ shown(second)
        Expr.Block(sides.zip(List(left, right)).map(Statement.Define(_, _)), Expr.If(Expr.Compare(op, first, second), Expr.UnitValue, failed(pieces*)))
      case _ => Expr.If(condition, Expr.UnitValue, failed())

  /** Types a value that is defined outside of functions. */
  def valueOf(expr: syntax.Expr, declared: Option[Type], scope: Scope): Expr =
    if declared.isEmpty && isFree("Window", scope) && Datasets.window(expr).isDefined then invalid("a window can only be defined in a function, next to the Dataset that uses it", expr.span)
    else inference.completing(define(expr, declared, scope))

  /** One of the names in the pattern of a value that is defined outside of functions. */
  def partOf(whole: FileValue, target: syntax.Pattern, name: String, scope: Scope): Expr =
    val tpe = typer.valueType(whole, target.span)
    val read = Expr.ReadValue(whole, tpe)
    if isUnknown(read) then Expr.Invalid
    else
      val (pattern, inner) = apart(target, read, tpe, mutable = false, scope)
      (pattern, inner.names.get(name)) match
        case (Some(pattern), Some(Entry.Defined(variable))) => inference.completing(Expr.Block(List(Statement.TakeApart(pattern, read)), Expr.Read(variable)))
        case _                                              => Expr.Invalid

  /** Types an expression in a place that needs `expected`. `Unit` accepts any
    * value and drops it, as in Scala.
    */
  private[typed] def check(expr: syntax.Expr, expected: Type, scope: Scope): Expr =
    val isOpen = expected.known.isInstanceOf[Type.Open]
    expr match
      case _: (syntax.Expr.Lambda | syntax.Expr.ShortLambda) if JsonCode.isOwn(expected, "JsonPath") => jsonPath(expr, scope)
      case text: syntax.Expr.Text if SqlCode.isSql(expected) => sql(text, scope)
      case syntax.Expr.If(condition, thenBranch, Some(elseBranch)) if !isOpen =>
        Expr.If(
          check(condition, Type.Bool, scope),
          check(thenBranch, expected, scope),
          check(elseBranch, expected, scope)
        )
      case syntax.Expr.Match(value, cases) if !isOpen =>
        matching(value, cases, expr.span, scope)(_.map((body, inner) => check(body, expected, inner)))
      case syntax.Expr.Block(statements) if !isOpen => block(statements, scope)(check(_, expected, _), expected, expr.span)
      case _ => conform(infer(expr, Some(expected), scope), expected, expr)

  private[typed] def conform(typed: Expr, expected: Type, source: syntax.Expr): Expr =
    val tpe = typed.tpe.known
    if expected.known == Type.Unit && tpe != Type.Unit then dropped(notForgotten(typed, source.span))
    else convert(typed, expected).map(checkCopy(_, source.span)).getOrElse {
      val hint = source match
        case syntax.Expr.If(_, _, None)                         => ". An 'if' without 'else' has no value"
        case _ if (tpe.isNumeric || tpe.isExact) && (expected.isNumeric || expected.isExact) => s". Convert it with '.to${expected.show}'"
        case _ if SqlCode.isSql(expected) && tpe == Type.String =>
          ". A query has to be a text right here, so that its values can't change what it does. 'Sql.raw' takes any text, but nothing from outside may be in it"
        case _                                                  => ""
      val what = expected.known match
        case Type.Data(DataType.Items, List(element)) =>
          element.known match
            case _: Type.Open => "a collection"
            case found        => s"a collection of ${found.show}"
        // Two files can have types with the same name, and so can two versions of a package.
        case known if known.show == tpe.show => s"another ${known.show}"
        case known                           => known.show
      invalid(s"expected $what, found ${tpe.show}$hint", source.span)
    }

  /** Makes a value fit a type that it has or extends. */
  private def convert(value: Expr, expected: Type): Option[Expr] =
    if inference.same(value.tpe, expected) then Some(value)
    else
      (value.tpe.known, expected.known) match
        case (Type.Function(params, result), Type.Function(neededParams, neededResult)) if params.length == neededParams.length =>
          val function = Variable("function", value.tpe, mutable = false)
          val inputs = neededParams.map(Variable("input", _, mutable = false))
          val args = inputs.zip(params).map((input, param) => convert(Expr.Read(input), param))
          Option.when(args.forall(_.isDefined))(Expr.CallValue(Expr.Read(function), args.flatten, result))
            .flatMap(convert(_, neededResult))
            .map(body => Expr.Block(List(Statement.Define(function, value)), Expr.Lambda(inputs, body)))
        case (found, Type.Data(DataType.Items, List(needed))) =>
          elementOf(found).filter(inference.same(_, needed)).map { element =>
            val items = DataType.Items.cases.head
            Expr.Create(items, List(element), List(Argument(items.parameters.head, callMethod(value, "_toArray", Nil, Span(0, 0)))))
          }
        case (found, needed: Type.Data) if needed.definition.isTrait =>
          Members.as(found, needed.definition).filter(special(_, needed)).map(_ => Expr.AsGeneral(value, needed))
        case (found: Type.Data, needed: Type.Data) if special(found, needed) => Some(Expr.AsGeneral(value, needed))
        case _ => None

  /** Reports a value that would have to be copied to fit, but can't be. */
  private def checkCopy(value: Expr, span: Span): Expr =
    value match
      case Expr.AsGeneral(inner, general) =>
        typer.whenKnown {
          for found <- Members.fixed(inner.tpe, general) do
            errors.report(s"${inner.tpe.show} can't be used as ${general.show}, because that takes a copy, and an object of ${found.definition.name} can't be copied", span)
          for notes <- typer.notes; case Type.Data(definition, _) <- List(general.known) if definition.isCollection && !definition.isTrait && span.end > span.start do
            notes.copies += span -> general
        }
      case _ => ()
    value

  /** The same as `Members.isSpecial`, which also finds out about open types. */
  private def special(tpe: Type, general: Type): Boolean = inference.attempt {
    def fits(tpe: Type, general: Type): Boolean = inference.same(tpe, general) || ((tpe.known, general.known) match
      case (Type.Function(params, result), Type.Function(others, otherResult)) =>
        params.length == others.length && others.zip(params).forall(fits(_, _)) && fits(result, otherResult)
      case (found, needed: Type.Data) =>
        Members.as(found, needed.definition).exists { data =>
          data.args.zip(needed.args).zip(needed.definition.typeParams).forall { case ((arg, other), param) =>
            param.variance match
              case Variance.Out   => fits(arg, other)
              case Variance.In    => fits(other, arg)
              case Variance.Exact => inference.same(arg, other)
          }
        }
      case _ => false
    )
    fits(tpe, general)
  }

  /** Reports a `Future` whose result nothing can wait for, and a changed copy that is lost. */
  private def notForgotten(value: Expr, span: Span): Expr =
    value.tpe.known match
      case Type.Data(DataType.Future, _) => invalid("nothing uses this Future. Give it a name, or wait for it with 'await()'", span)
      case _ =>
        value match
          case Expr.Call(function, _, Some(receiver), args, _) if !typer.isLibrary && isCopy(function, receiver.tpe.known, value.tpe.known, args) && !args.exists(arg => isBroken(arg.value)) =>
            val kind = value.tpe.known match
              case Type.Data(definition, _) => definition.name
              case other                    => other.show
            invalid(s"'${Bodies.shownName(function.name)}' gives a new $kind and leaves this one as it is, but nothing uses the result", span)
          case _ => value

  /** Whether an argument has an error itself, which is reported already. */
  private def isBroken(value: Expr): Boolean = value match
    case Expr.Invalid => true
    case _            => isUnknown(value)

  /** Whether a method of the library only makes another value of the same type. One that takes a function could do anything. */
  private def isCopy(function: Signature, from: Type, to: Type, args: List[Argument]): Boolean =
    function.isLibrary && !args.exists(_.value.tpe.known.isInstanceOf[Type.Function]) && ((from, to) match
      case (Type.Data(DataType.Text, _), Type.String) => true
      case (Type.Data(first, _), Type.Data(second, _)) if first eq second =>
        first.isLibrary && (first.isRecord || first.isCollection || (first.isEnum && !(first eq DataType.Option) && !(first eq DataType.Result)))
      case _ => false)

  private def dropped(expr: Expr): Expr = Expr.Block(List(Statement.Run(expr)), Expr.UnitValue)

  private def isUnknown(expr: Expr): Boolean = expr.tpe.known == Type.Unknown

  /** Types an expression by what it says itself. `hint` is the type that the
    * surroundings need. Written numbers adapt to it, and it can tell what type
    * parameters stand for.
    */
  private[typed] def infer(expr: syntax.Expr, hint: Option[Type], scope: Scope): Expr =
    if typer.hasJoined then inferJoined(joined(expr, scope), hint, scope) else inferJoined(expr, hint, scope)

  /** Puts `orders.Order` and `Config.Item` into one name, if that is what they stand for. */
  private def joined(expr: syntax.Expr, scope: Scope): syntax.Expr =
    given Span = expr.span
    expr match
      case syntax.Expr.Select(target, name) =>
        joined(target, scope) match
          case syntax.Expr.Name(first) if (typer.isJoined(s"$first.$name") || typer.isPackage(first)) && !scope.names.contains(first) && !scope.self.exists(self => hasMember(self.tpe, first)) =>
            for notes <- typer.notes; data <- types.get(first) do notes.use(data, target.span, Notes.Position.Last)
            syntax.Expr.Name(s"$first.$name")
          case same if same eq target => expr
          case other                  => syntax.Expr.Select(other, name)
      case call @ syntax.Expr.Call(target, _)            => joined(target, scope) match { case same if same eq target => expr; case other => call.copy(target = other) }
      case brackets @ syntax.Expr.Brackets(target, _, _) => joined(target, scope) match { case same if same eq target => expr; case other => brackets.copy(target = other) }
      case _                                             => expr

  private def inferJoined(expr: syntax.Expr, hint: Option[Type], scope: Scope): Expr = expr match
    case number: syntax.Expr.WholeNumber   => wholeNumber(number, hint)
    case number: syntax.Expr.DecimalNumber => decimalNumber(number, hint)
    case syntax.Expr.Bool(value)           => Expr.Bool(value)
    case syntax.Expr.UnitValue()           => Expr.UnitValue
    case syntax.Expr.This() =>
      val message =
        if scope.unfinished.isDefined then "'this' can't be used before every field has a value" else "'this' can only be used in a method"
      scope.self.fold(invalid(message, expr.span))(Expr.Read(_))
    case _: syntax.Expr.Name | _: syntax.Expr.Select => read(expr, None, hint, scope)
    case brackets: syntax.Expr.Brackets    => this.brackets(brackets, hint, scope)
    case call: syntax.Expr.Call            => this.call(call, hint, scope)
    case prefix: syntax.Expr.Prefix        => this.prefix(prefix, hint, scope)
    case infix: syntax.Expr.Infix          => this.infix(infix, hint, scope)
    case between: syntax.Expr.Between      => this.between(between, scope)
    case assign: syntax.Expr.Assign        => this.assign(assign, scope)
    case syntax.Expr.Block(statements)     => block(statements, scope)(infer(_, hint, _), Type.Unit, expr.span)

    case syntax.Expr.If(condition, thenBranch, None) =>
      Expr.If(check(condition, Type.Bool, scope), check(thenBranch, Type.Unit, scope), Expr.UnitValue)

    case syntax.Expr.If(condition, thenBranch, Some(elseBranch)) =>
      val test = check(condition, Type.Bool, scope)
      sameType(together(List(thenBranch -> scope, elseBranch -> scope), hint), "the branches of this 'if'", expr.span) match
        case List(thenValue, elseValue) => Expr.If(test, thenValue, elseValue)
        case _                          => Expr.Invalid

    case syntax.Expr.Match(value, cases) =>
      matching(value, cases, expr.span, scope)(bodies => sameType(together(bodies, hint), "the cases of this 'match'", expr.span))

    case syntax.Expr.While(condition, body) =>
      Expr.While(check(condition, Type.Bool, scope), check(body, Type.Unit, scope))(Some(expr.span))

    case syntax.Expr.Lambda(params, body) =>
      lambda(params.map(p => (p.name, p.tpe.map(typer.typeOf(_, scope.typeNames)), p.span)), hint, expr.span, scope) { (_, needed, inner) =>
        lambdaBody(body, needed, inner)
      }
    case syntax.Expr.ShortLambda(count, body) =>
      // In `add(5, _)`, the called function tells the type.
      val fromCall = body match
        case syntax.Expr.Call(_, args) => args.map(_.value).collect { case syntax.Expr.Placeholder(index) => index }.toSet
        case _                         => Set.empty[Int]
      lambda(List.fill(count)((None, None, expr.span)), hint, expr.span, scope, fromCall) { (params, needed, inner) =>
        lambdaBody(body, needed, inner.copy(placeholders = params))
      }
    case syntax.Expr.MatchLambda(cases) =>
      lambda(List((None, None, expr.span)), hint, expr.span, scope) { (params, needed, inner) =>
        // The value to match is the parameter, which has no name in the source.
        val value = syntax.Expr.Name(hidden)(using expr.span)
        val names = inner.names.updated(hidden, Entry.Defined(params.head))
        lambdaBody(syntax.Expr.Match(value, cases)(using expr.span), needed, inner.copy(names = names))
      }
    case syntax.Expr.Placeholder(index) =>
      scope.placeholders.lift(index).filter(_.tpe.known != Type.Unknown).fold(Expr.Invalid)(Expr.Read(_))

    case syntax.Expr.Character(codePoint)                                => Expr.Character(codePoint)
    case syntax.Expr.Text(Nil)                                           => Expr.Text("")
    case syntax.Expr.Text(List(TextPiece.Characters(text)))              => Expr.Text(text)
    case _: syntax.Expr.Text                                             => format(expr, scope)
    case loop: syntax.Expr.For                                           => forLoop(loop, hint, scope)
    case syntax.Expr.Tuple(elements)                                     => tuple(elements, expr.span, hint, scope)
    case pass: syntax.Expr.PassUp                                        => passUp(pass, hint, scope)
    case syntax.Expr.Repeated(args)                                      => repeated(args, hint, expr.span, scope)
    case _ => notYet(describe(expr), expr.span)

  /** Types `value?`. */
  private def passUp(pass: syntax.Expr.PassUp, hint: Option[Type], scope: Scope): Expr =
    val before = scope.ending.flatMap(_.result)
    // A written number inside `Some(...)` can adapt to what the surroundings need.
    val needed = hint.filter(_.known != Type.Unit).flatMap { tpe =>
      before.flatMap(_.known match
        case Type.Data(DataType.Option, _)              => Some(Type.option(tpe))
        case Type.Data(DataType.Result, List(_, error)) => Some(Type.Data(DataType.Result, List(tpe, error)))
        case _                                          => None
      )
    }
    val value = infer(pass.expr, needed, scope)
    value.tpe.known match
      case Type.Unknown => Expr.Invalid
      case Type.Data(definition @ (DataType.Option | DataType.Result), args) =>
        scope.ending match
          case None => invalid("'?' can only be used in a function, because it can end it", pass.span)
          case Some(ending) =>
            // The first `?` in a function value can tell what kind of result it has.
            if ending.result.forall(_.known.isInstanceOf[Type.Open]) then
              // Later statements can tell what this is, so it doesn't belong to the current one.
              val unknown = Type.Open(definition.typeParams.head)
              ending.open = Some(unknown -> pass.span)
              val own = Type.Data(definition, unknown :: args.tail)
              for result <- ending.result do inference.same(result, own): Unit
              if ending.result.isEmpty then ending.result = Some(own)
            datasets.keepNames(value, endingWith(value, definition, args, ending.result.get, pass.span))
      case other =>
        invalid(s"'?' needs a value that can be missing or an error, such as Int+ or Result[Int, String], but this is ${other.show}", pass.expr.span)

  /** `value` is a `T+` or a `Result`, and `result` is the type of the result of the function that `?` can end. */
  private def endingWith(value: Expr, definition: DataType, args: List[Type], result: Type, span: Span): Expr =
    val List(found, other) = definition.cases: @unchecked
    result.known match
      case Type.Unknown => Expr.Invalid
      case Type.Data(`definition`, needed) =>
        val error = Option.when(definition eq DataType.Result)(Variable("error", args.last, mutable = false))
        val fields = other.parameters.zip(error).map { (parameter, variable) =>
          val converted = convert(Expr.Read(variable), needed.last).getOrElse {
            invalid(s"'?' can end this function with the error ${variable.tpe.show}, but its errors are ${needed.last.show}", span)
          }
          Argument(parameter, converted)
        }
        Expr.PassUp(value, found, error, Expr.Create(other, needed, fields), args.head)
      case known =>
        val (ends, example) =
          if definition eq DataType.Option then ("None", Type.option(known)) else ("an error", Type.Data(definition, List(known, args.last)))
        invalid(s"'?' can end this function with $ends, but its result type is ${known.show}. It could be ${example.show}", span)

  private def tuple(elements: List[syntax.Expr], span: Span, hint: Option[Type], scope: Scope): Expr =
    val size = elements.length
    if size > DataType.largestTuple then invalid(s"a tuple can't have more than ${DataType.largestTuple} values", span)
    else
      val data = DataType.tuple(size)
      val needed = hint.map(_.known) match
        case Some(Type.Data(`data`, args)) => args.map(Some(_))
        case Some(Type.Unknown)            => elements.map(_ => Some(Type.Unknown))
        case _                             => elements.map(_ => None)
      val typed = elements.zip(needed).map { (element, needed) =>
        needed.map(_.known) match
          case Some(tpe) if tpe != Type.Unknown && !tpe.isInstanceOf[Type.Open] => check(element, tpe, scope)
          case other                                                          => infer(element, other, scope)
      }
      for (value, element) <- typed.zip(elements) if value.tpe.known == Type.Unit do errors.report("this has no value", element.span)
      if typed.exists(isUnknown) then Expr.Invalid
      else Expr.Create(data.cases.head, typed.map(_.tpe), data.cases.head.parameters.zip(typed).map(Argument(_, _)))

  // Function values

  /** Types a function value. `params` have their written types. The types of
    * those whose index is in `later` can also come from the body. `body` gets the
    * parameters, the result type that the surroundings need, and the scope.
    */
  private def lambda(
      params: List[(Option[String], Option[Type], Span)],
      hint: Option[Type],
      span: Span,
      scope: Scope,
      later: Set[Int] = Set.empty
  )(
      body: (List[Variable], Option[Type], Scope) => Expr
  ): Expr =
    /** A function of a tuple can be written with a parameter for each value in it. */
    def tupleInput: Option[Type.Data] = hint.map(_.known).collect { case Type.Function(List(input), _) if params.length > 1 => input.known }.collect {
      case tuple @ Type.Data(definition, args) if definition.isTuple && args.length == params.length => tuple
    }
    val (neededParams, neededResult) = hint.map(_.known) match
      case Some(Type.Function(_, result)) if tupleInput.isDefined => (tupleInput.get.args.map(Some(_)), Some(result))
      case Some(Type.Function(inputs, result)) =>
        if inputs.length == params.length then (inputs.map(Some(_)), Some(result))
        else
          errors.report(s"expected a function with ${count(inputs.length, "parameter")}, but this one has ${params.length}", span)
          (params.map(_ => Some(Type.Unknown)), Some(Type.Unknown))
      case Some(Type.Unknown) => (params.map(_ => Some(Type.Unknown)), Some(Type.Unknown))
      case _                  => (params.map(_ => None), None)
    val variables = params.zip(neededParams).zipWithIndex.map { case (((name, written, place), needed), index) =>
      def fromBody = Option.when(later(index))(needed.getOrElse(inference.open(TypeParam("_", Variance.Exact), place)))
      val tpe = written.orElse(needed.filter(!_.known.isInstanceOf[Type.Open])).orElse(fromBody).getOrElse {
        val example = name.fold("'(x: Int) => ...'")(name => s"'($name: Int) => ...'")
        errors.report(s"can't tell the type of ${name.fold("this parameter")(n => s"'$n'")}. Write it, as in $example", place)
        Type.Unknown
      }
      for expected <- needed if written.isDefined do inference.same(tpe, expected): Unit
      val variable = Variable(name.getOrElse("_"), tpe, mutable = false)
      for notes <- typer.notes; name <- name do notes.defineLocal(variable, name, place)
      variable
    }
    val named = params.zip(variables).collect { case ((Some(name), _, place), variable) => (name, variable, place) }
    for (name, _, place) <- named.diff(named.distinctBy(_._1)) do errors.report(s"the parameter '$name' is defined twice", place)
    // The object doesn't exist yet, so the function can't share its changeable fields.
    val outer = scope.names.map {
      case (name, Entry.Defined(variable)) if scope.unfinished.exists(_(variable)) => name -> Entry.Unfinished
      case other                                                                 => other
    }
    val inner = named.map((name, variable, _) => name -> (if variable.tpe.known == Type.Unknown then Entry.Broken else Entry.Defined(variable)))
    val changeable = scope.names.values.collect { case Entry.Defined(variable) if variable.mutable => variable }.toSet
    val ending = Ending(neededResult)
    val result = body(variables, neededResult, scope.copy(names = outer ++ inner, outside = changeable, ending = Some(ending)))
    for (open, place) <- ending.open do inference.mustSolve(open, place)
    if isUnknown(result) || variables.exists(_.tpe.known == Type.Unknown) then Expr.Invalid
    else
      tupleInput.fold(Expr.Lambda(variables, result)) { tuple =>
        val whole = Variable("tuple", tuple, mutable = false)
        val parts = Pattern.Fits(tuple.definition.cases.head, variables.map(Pattern.Bind(_, Pattern.Anything)))
        Expr.Lambda(List(whole), Expr.Block(List(Statement.TakeApart(parts, Expr.Read(whole))), result))
      }

  private def lambdaBody(body: syntax.Expr, needed: Option[Type], scope: Scope): Expr = needed match
    case Some(tpe) => check(body, tpe, scope)
    case None =>
      val typed = infer(body, None, scope)
      // A `?` in the body can have found out what the result must be.
      scope.ending.flatMap(_.result).fold(typed)(conform(typed, _, body))

  /** Whether an argument is a function value whose parameters get their types from the call. */
  private def needsTypes(expr: syntax.Expr): Boolean = expr match
    case syntax.Expr.Lambda(params, _)                              => params.exists(_.tpe.isEmpty)
    case _: syntax.Expr.ShortLambda | _: syntax.Expr.MatchLambda    => true
    case syntax.Expr.Block(List(only: syntax.Expr))                 => needsTypes(only)
    case syntax.Expr.Repeated(args)                                 => args.exists(arg => needsTypes(arg.value))
    case _                                                          => false

  /** Makes a function value of a function's name. */
  private def functionValue(
      function: Signature,
      receiver: Option[Expr],
      isExact: Boolean,
      written: Option[List[Type]],
      span: Span,
      hint: Option[Type],
      scope: Scope
  ): Expr =
    checkAccess(function, span, scope)
    val (typeArgs, replacements) = instantiate(function, receiver, written, span)
    val inputs = function.parameters.map(p => Variable(p.name, p.variable.tpe.replace(replacements), mutable = false))
    for needed <- hint do inference.same(Type.Function(inputs.map(_.tpe), function.result.replace(replacements)), needed): Unit
    def value(receiver: Option[Expr]): Expr =
      val args = function.parameters.zip(inputs).map((parameter, input) => Argument(parameter, Expr.Read(input)))
      Expr.Lambda(inputs, Expr.Call(function, typeArgs, receiver, args, isExact)(span))
    receiver match
      case None => value(None)
      case Some(found) =>
        val (setup, read) = named(found)
        Expr.Block(setup, value(Some(read)))

  /** Gives a value a name if it has none, so that it can be read several times. */
  private def named(value: Expr): (List[Statement], Expr) = value match
    case Expr.Read(variable) if !variable.mutable => (Nil, value)
    case _ =>
      val variable = Variable("value", value.tpe, mutable = false)
      (List(Statement.Define(variable, value)), Expr.Read(variable))

  /** Calls a function value. */
  private def callValue(function: Expr, inputs: List[Type], result: Type, args: List[syntax.Argument], span: Span, scope: Scope): Expr =
    for arg <- args do
      if arg.name.isDefined then errors.report("the arguments of a function value have no names", arg.span)
      if arg.spread then errors.report("only a parameter with '*' takes an argument with '*'", arg.span)
    if args.length != inputs.length then
      errors.report(s"this function takes ${count(inputs.length, "argument")}, not ${args.length}", span)
      ignoreArguments(args, scope)
    else Expr.CallValue(function, args.zip(inputs).map((arg, input) => check(arg.value, input, scope)), result)

  // Branches

  /** Makes the values of several branches fit together. Returns an empty list if they don't. */
  private def sameType(values: List[Expr], what: String, span: Span): List[Expr] =
    if values.exists(isUnknown) then Nil
    else if values.exists(_.tpe.known == Type.Unit) then values.map(v => if v.tpe.known == Type.Unit then v else dropped(v))
    else
      values.tail.find(v => !inference.same(values.head.tpe, v.tpe)) match
        case None => values
        case Some(other) =>
          errors.report(s"$what have different types, ${values.head.tpe.show} and ${other.tpe.show}", span)
          Nil

  // Written numbers

  /** Whether an expression is a calculation made only of written numbers, which adapts as a whole. */
  private def isWritten(expr: syntax.Expr): Boolean = expr match
    case syntax.Expr.WholeNumber(_, _, long)                => !long
    case syntax.Expr.DecimalNumber(_, precision)            => precision.isEmpty
    case syntax.Expr.Prefix("-" | "~", operand)             => isWritten(operand)
    case syntax.Expr.Infix(left, "<<" | ">>" | ">>>", _)    => isWritten(left)
    case syntax.Expr.Infix(left, op, right)                 => arithmetic.contains(op) && isWritten(left) && isWritten(right)
    case syntax.Expr.If(_, thenBranch, Some(elseBranch))    => isWritten(thenBranch) && isWritten(elseBranch)
    case syntax.Expr.Block(List(only: syntax.Expr))         => isWritten(only)
    case syntax.Expr.Repeated(args)                         => args.nonEmpty && args.forall(arg => !arg.spread && isWritten(arg.value))
    case _                                                  => false

  private def hasDecimal(expr: syntax.Expr): Boolean = expr match
    case _: syntax.Expr.DecimalNumber                    => true
    case syntax.Expr.Prefix(_, operand)                  => hasDecimal(operand)
    case syntax.Expr.Infix(left, "<<" | ">>" | ">>>", _) => hasDecimal(left)
    case syntax.Expr.Infix(left, _, right)               => hasDecimal(left) || hasDecimal(right)
    case syntax.Expr.If(_, thenBranch, Some(elseBranch)) => hasDecimal(thenBranch) || hasDecimal(elseBranch)
    case syntax.Expr.Block(List(only: syntax.Expr))      => hasDecimal(only)
    case syntax.Expr.Repeated(args)                      => args.exists(arg => hasDecimal(arg.value))
    case _                                               => false

  /** Types expressions that should have the same type, so that written numbers adapt to the others. */
  private def together(parts: List[(syntax.Expr, Scope)], hint: Option[Type], widens: Boolean = false): List[Expr] =
    val written = parts.map((expr, _) => isWritten(expr))
    if written.forall(identity) then
      val common = writtenType(parts.map(_._1), hint)
      parts.map((expr, scope) => infer(expr, Some(common), scope))
    else
      val others = parts.zip(written).map { case ((expr, scope), isWritten) => Option.when(!isWritten)(widened(infer(expr, hint, scope), widens)) }
      val needed = others.flatten.map(_.tpe).find(tpe => tpe.isNumeric || tpe.isExact).orElse(hint)
      parts.zip(others).map { case ((expr, scope), typed) => typed.getOrElse(infer(expr, needed, scope)) }

  /** With `calculates`, a type that only stores numbers becomes the one that it calculates as. */
  private def widened(value: Expr, calculates: Boolean = true): Expr =
    if calculates && value.tpe.onlyStores then Expr.Convert(value, value.tpe.calculated)(Span(0, 0)) else value

  private def writtenType(numbers: List[syntax.Expr], hint: Option[Type]): Type =
    val decimal = numbers.exists(hasDecimal)
    hint.map(_.known).filter(t => t.isExact || t.isNumeric && !(decimal && !t.holdsDecimal)).getOrElse(if decimal then Type.Double else Type.Int)

  private def wholeNumber(number: syntax.Expr.WholeNumber, hint: Option[Type]): Expr =
    val syntax.Expr.WholeNumber(value, hex, long) = number
    val tpe = if long then Type.Long else hint.map(_.known).filter(tpe => tpe.isNumeric || tpe.isExact).getOrElse(Type.Int)
    // As in Scala, hexadecimal digits give the bits, so 0xFFFFFFFF is the Int -1.
    def fitting(whole: Type.Whole): Option[Long] =
      if value >= whole.lowest && value <= whole.highest then Some(value.toLong)
      else if hex && value.signum > 0 && value.bitLength == whole.bits then Some((value - (BigInt(1) << whole.bits)).toLong)
      else None
    tpe match
      case Type.Half | Type.Float | Type.Double => decimal(BigDecimal(value), tpe, number.span)
      case tpe if tpe.isExact       => exactly(value.toString, number.span)
      case tpe: Type.Whole =>
        fitting(tpe) match
          case Some(fits) => Expr.WholeNumber(fits, tpe)
          case None =>
            val advice =
              if tpe.onlyStores || tpe.isUnsigned then s", which goes from ${tpe.lowest} to ${tpe.highest}"
              else if tpe == Type.Int && fitting(Type.Long).isDefined then s". Write an 'L' after it to make it a Long"
              else if fitting(Type.ULong).isDefined then ". It fits in ULong"
              else ""
            invalid(s"this number doesn't fit in ${tpe.show}$advice", number.span)
      case _ => Expr.Invalid

  // Exact numbers

  /** A `Decimal` that the program writes as a text. */
  private def exactly(text: String, span: Span): Expr = ExactNumbers.read(text) match
    case Left(problem) => invalid(problem, span)
    case Right((size, scale)) =>
      val made = DataType.Exact.cases.head
      val values = List(Expr.WholeNumber((size >> 64).toLong, Type.Long), Expr.WholeNumber(size.toLong, Type.Long), Expr.WholeNumber(scale, Type.Int))
      Expr.Create(made, Nil, made.parameters.zip(values).map(Argument(_, _)))

  /** Turns a whole number into a `Decimal`. Other types stay as they are. */
  private def toExact(value: Expr, span: Span): Expr =
    if value.tpe.holdsWhole then
      val isLarge = value.tpe.known == Type.ULong
      val function = Library.standard.function(if isLarge then "_exactOfUnsigned" else "_exactOf")
      val number = if isLarge then value else Expr.Convert(value, Type.Long)(span)
      Expr.Call(function, Nil, None, List(Argument(function.parameters.head, number)), isExact = false)(span)
    else value

  /** `Decimal(...)`. */
  private def exactNumber(call: syntax.Expr.Call, scope: Scope): Expr = call.args match
    case List(syntax.Argument(None, value, false)) =>
      value match
        case syntax.Expr.Text(List(TextPiece.Characters(text))) => exactly(text, value.span)
        case _ =>
          val typed = infer(value, None, scope)
          def written = value match
            case number: syntax.Expr.DecimalNumber => s"Write it as a text, as in Decimal(\"${number.value.bigDecimal.toPlainString}\")"
            case _                                 => "Convert it with '.toDecimal'"
          if isUnknown(typed) then typed
          else if typed.tpe.isExact || typed.tpe.holdsWhole then toExact(typed, call.span)
          else if typed.tpe.holdsDecimal then invalid(s"a ${typed.tpe.show} is not exact. $written", value.span)
          else if typed.tpe.known == Type.String then
            invalid("this needs a text that is written here. Convert others with '.toDecimal', which gives None if they are not a number", value.span)
          else invalid(s"a Decimal can't be made from ${typed.tpe.show}", value.span)
    case args =>
      ignoreArguments(args, scope)
      invalid("'Decimal' takes one number, as in Decimal(\"0.10\")", call.span)

  /** `value.toDecimal`. A `Double` gives the number that it prints. */
  private def asExact(value: Expr, source: syntax.Expr, span: Span): Expr =
    if !value.tpe.holdsDecimal then toExact(value, span)
    else
      val function = Library.standard.function("_exactFrom")
      Expr.Call(function, Nil, None, List(Argument(function.parameters.head, text(value, source))), isExact = false)(span)

  /** An operator that has a `Decimal` on one side. A whole number on the other one becomes a `Decimal` too. */
  private def onExact(symbol: String, left: Expr, right: Expr, span: Span): Expr =
    val (first, second) = (toExact(left, span), toExact(right, span))
    if isUnknown(left) || isUnknown(right) then Expr.Invalid
    else if !first.tpe.isExact || !second.tpe.isExact then differentOperands(symbol, left.tpe, right.tpe, span)
    else if comparisons.contains(symbol) then Expr.Compare(comparisons(symbol), first, second)
    else if methodOf(Type.exact, symbol).isEmpty then wrongOperand(symbol, Type.exact, span)
    else callMethod(first, symbol, List(second), span)

  /** Calculates with values that have the same type, or a `Decimal` and a whole number. */
  private[typed] def calculated(symbol: String, left: Expr, right: Expr, span: Span): Expr =
    if left.tpe.isExact || right.tpe.isExact then onExact(symbol, left, right, span) else Expr.Arithmetic(arithmetic(symbol), left, right)(span)

  private def decimalNumber(number: syntax.Expr.DecimalNumber, hint: Option[Type]): Expr =
    if hint.exists(_.isExact) && number.precision.isEmpty then
      return invalid(s"this number is not exact. Write Decimal(\"${number.value.bigDecimal.toPlainString}\")", number.span)
    val tpe = number.precision match
      case Some(syntax.Precision.Single) => Type.Float
      case Some(syntax.Precision.Double) => Type.Double
      case None                          => hint.map(_.known).filter(tpe => tpe == Type.Float || tpe == Type.Half).getOrElse(Type.Double)
    decimal(number.value, tpe, number.span)

  private def decimal(value: BigDecimal, tpe: Type, span: Span): Expr =
    val rounded = tpe match
      case Type.Half  => Bodies.asHalf(value)
      case Type.Float => value.toFloat.toDouble
      case _          => value.toDouble
    if rounded.isInfinite then invalid(s"this number is too large for ${tpe.show}", span)
    else if rounded == 0 && value.signum != 0 then invalid(s"this number is too close to 0 for ${tpe.show}", span)
    else Expr.DecimalNumber(rounded, tpe)

  // Names

  /** Finds out what a name or a member refers to. Reports what doesn't exist.
    * If `hint` is an enum, its cases can be named without it.
    */
  private def meaning(expr: syntax.Expr, hint: Option[Type], scope: Scope): Meaning = typer.notes match
    case None => meaningOf(expr, hint, scope)
    case Some(notes) =>
      expr match
        case syntax.Expr.Name(name) if notes.isMarked(name) => notes.offer(completions.visible(name, hint, scope))
        case _                                              => ()
      val result = meaningOf(expr, hint, scope)
      if expr.isInstanceOf[syntax.Expr.Name | syntax.Expr.Select] then
        result match
          case Meaning.Value(value)             => for what <- definitionOf(value) do notes.use(what, expr.span, Notes.Position.Last, Some(value.tpe))
          case Meaning.Function(function, _, _) => notes.use(function, expr.span, Notes.Position.Last)
          case Meaning.Create(dataCase)         => notes.use(dataCase.defined, expr.span, Notes.Position.Last)
          case Meaning.NewCollection(data)      => notes.use(data, expr.span, Notes.Position.Last)
          case _                                => ()
      result

  /** The definition that a value reads. */
  private def definitionOf(value: Expr): Option[AnyRef] = value match
    case Expr.Read(variable)                      => Some(variable)
    case Expr.CallValue(Expr.Read(variable), _, _) => Some(variable)
    case Expr.ReadValue(value, _)                 => Some(value)
    case Expr.ReadObject(_, field, _)             => Some(field)
    case Expr.Field(_, dataCase, index, _)        => Some(dataCase.parameters(index).variable)
    case Expr.Create(dataCase, _, Nil, _)         => Some(dataCase.defined)
    case _                                        => None

  private lazy val completions = Completions(this, typer, types, functions, values, extensions)

  private def meaningOf(expr: syntax.Expr, hint: Option[Type], scope: Scope): Meaning = expr match
    case syntax.Expr.Name(name) =>
      def ownMember = scope.self.flatMap(self => member(Expr.Read(self), name, expr.span, scope))
      def neededCase = hint.flatMap(caseOf(_, name)).map(Meaning.Create(_))
      def ownCase = scope.owner.filter(_.isEnum).flatMap(_.findCase(name)).map(Meaning.Create(_))
      def ownCompanion =
        if scope.self.isDefined || scope.unfinished.isDefined then None else scope.owner.flatMap(inCompanion(_, name, expr.span, scope))
      def imported = typer.memberOf(name).map((owner, member) => meaning(syntax.Expr.Select(syntax.Expr.Name(owner)(using expr.span), member)(using expr.span), hint, scope))
      def single = types.get(name).filter(_.isObject).map(data => Meaning.Value(Expr.Create(data.cases.head, Nil, Nil, expr.span)))
      def function = functions.get(name).map(Meaning.Function(_, None, isExact = false))
      def fileValue = values.get(name).map { value =>
        val tpe = typer.valueType(value, expr.span)
        Meaning.Value(if tpe.known == Type.Unknown then Expr.Invalid else Expr.ReadValue(value, tpe))
      }
      def record = types.get(name).filter(data => (data.isRecord || data.isClass) && (data.isLibrary == typer.isLibrary || data.isImported || data.isFuture || data.isShared || data.isChannel)).map { data =>
        // Some types of the library check what a program creates.
        data.companion.get("_create").filter(_ => !typer.isLibrary && data.isLibrary).fold(Meaning.Create(data.cases.head))(Meaning.Function(_, None, isExact = false))
      }
      def collection = types.get(name).filter(data => (DataType.writable(data) || (data eq DataType.MtPriorityQueue)) && !typer.isLibrary).map(Meaning.NewCollection(_))
      def isOwnCase = types.values.exists(data => data.isEnum && !data.isLibrary && data.findCase(name).isDefined)
      def libraryCase =
        if isOwnCase then None
        else DataType.Option.findCase(name).orElse(DataType.Result.findCase(name)).orElse(DataType.List.findCase(name).filter(_ => name == "Nil")).map(Meaning.Create(_))
      def tooEarly = scope.unfinished.flatMap(_ => scope.owner).flatMap(owner => Members.method(owner.self, name)).map { _ =>
        Meaning.Value(invalid(s"'$name' can't be used before every field has a value", expr.span))
      }
      scope.names.get(name) match
        case Some(Entry.Column(value)) => Meaning.Value(value)
        case Some(Entry.Function(signature)) => Meaning.Function(signature, None, isExact = false)
        case Some(Entry.OnDemand(variable)) =>
          Meaning.Value(variable.tpe.known match
            case Type.Function(_, result) => Expr.CallValue(Expr.Read(variable), Nil, result)
            case _                        => Expr.Invalid
          )
        case Some(entry) => Meaning.Value(variable(name, expr.span, entry).fold(Expr.Invalid)(Expr.Read(_)))
        case None =>
          ownMember.orElse(tooEarly).orElse(neededCase).orElse(ownCase).orElse(ownCompanion).orElse(function).orElse(fileValue).orElse(single).orElse(record).orElse(imported).orElse(collection).orElse(libraryCase).getOrElse {
            if name == "print" || name == "printch" then Meaning.Print(endsLine = name == "print")
            else if name == "input" && !typer.isLibrary then Meaning.Function(Library.standard.function(name), None, isExact = false)
            else if name == "Bytes" then Meaning.NewBytes
            else if types.contains(name) || typer.isAlias(name) then Meaning.Value(invalid(s"'$name' is a type, not a value", expr.span))
            else Meaning.Value(undefined(name, hint, expr.span))
          }

    case syntax.Expr.Select(target, name) if isArrayName(target, scope) && (name == "fill" || name == "tabulate") => Meaning.NewArray(name)
    case syntax.Expr.Select(target @ syntax.Expr.Name(typeName), name) if isTypeName(typeName, scope) && !types(typeName).isObject =>
      val data = types(typeName)
      for notes <- typer.notes do
        notes.use(data, target.span, Notes.Position.Last)
        if notes.isMarked(name) then notes.offer(completions.static(data, scope))
      val dataCase = if data.isEnum then data.findCase(name) else None
      def values = Option.when(name == "values" && data.isEnum && (!data.isLibrary || data.isImported || JsonCode.hasOnlyNames(data)))(Meaning.Value(valuesOf(data, expr.span)))
      dataCase.map(Meaning.Create(_)).orElse(Option.when(!isHidden(data, name))(inCompanion(data, name, expr.span, scope)).flatten).orElse(values).getOrElse {
        Meaning.Value(invalid(s"'$typeName' has no '$name'", expr.span))
      }

    case syntax.Expr.Select(syntax.Expr.Name("Bytes"), name) if !scope.names.contains("Bytes") && !functions.contains("Bytes") && !values.contains("Bytes") =>
      DataType.Bytes.companion.get(name).filter(_ => !name.startsWith("_") || typer.isLibrary) match
        case Some(function) => Meaning.Function(function, None, isExact = false)
        case None           => Meaning.Value(invalid(s"'Bytes' has no '$name'", expr.span))

    case syntax.Expr.Select(target: syntax.Expr.Super, name) => replaced(target, name, scope)

    case syntax.Expr.Select(target, name) =>
      // `parallel` is no value of its own, but says how to do what comes after it.
      val spread = target match
        case syntax.Expr.Select(source, "parallel") if !typer.isLibrary && !isTypeOf(source, scope) => Some(infer(source, None, scope)).filter(value => isUnknown(value) || canSpread(value.tpe))
        case _                                                                                       => None
      val receiver = spread.getOrElse(infer(target, None, scope))
      for notes <- typer.notes if notes.isMarked(name) && !isUnknown(receiver) do notes.offer(completions.members(receiver.tpe, scope))
      if isUnknown(receiver) then Meaning.Value(Expr.Invalid)
      else if spread.isDefined then
        if parallel.contains(name) then Meaning.Function(collectionMethod(s"_parallel${name.capitalize}"), Some(receiver), isExact = false)
        else Meaning.Value(invalid(s"'parallel' has no '$name', only ${parallel.init.mkString(", ")} and ${parallel.last}", expr.span))
      else if name == "parallel" && canSpread(receiver.tpe) then
        Meaning.Value(invalid("'parallel' needs an operation after it, such as in 'xs.parallel.map(f)'", expr.span))
      else
        val conversion =
          if receiver.tpe.isNumeric && name == "toDecimal" then return Meaning.Value(asExact(receiver, target, expr.span))
          else if receiver.tpe.isNumeric then conversions.get(name)
          else if receiver.tpe.known == Type.Char && name == "toInt" then Some(Type.Int)
          else None
        conversion.map(tpe => Meaning.Value(Expr.Convert(receiver, tpe)(expr.span)))
          .orElse(member(receiver, name, expr.span, scope))
          .orElse(Option.when(name == "size" && receiver.tpe.known == Type.String)(Meaning.Value(Expr.Size(receiver))))
          .orElse(Option.when(name == "toString")(Meaning.Value(text(receiver, target))))
          .orElse(withMethods(receiver).flatMap(member(_, name, expr.span, scope)))
          .orElse(extended(receiver, name, expr.span).map((method, value) => Meaning.Function(method, Some(value), isExact = false)))
          .orElse(Option.when(steps.canStep(receiver) && !name.startsWith("_"))(Meaning.Value(steps.key(receiver, Expr.Text(name)))))
          .getOrElse(Meaning.Value(unknownMember(name, expr.span)(Datasets.needsAll(receiver.tpe, name).getOrElse(s"${receiver.tpe.show} has no member '$name'"))))

    case _ => Meaning.Value(infer(expr, None, scope))

  /** A function or a value in the companion of a type. */
  private def inCompanion(data: DataType, name: String, span: Span, scope: Scope): Option[Meaning] =
    data.companion.get(name).map(Meaning.Function(_, None, isExact = false)).orElse(data.values.get(name).map(valueIn(data, _, name, span, scope)))

  /** Reads a value of an object or a companion. */
  private def valueIn(data: DataType, value: FileValue, name: String, span: Span, scope: Scope): Meaning =
    if value.isPrivate && !scope.owner.contains(data) then errors.report(s"'$name' is private", span)
    val tpe = typer.valueType(value, span)
    Meaning.Value(if tpe.known == Type.Unknown then Expr.Invalid else Expr.ReadValue(value, tpe))

  private val parallel = Vector("map", "filter", "flatMap", "reduce", "sum", "count", "foreach")

  /** Whether `parallel` can stand after a value of this type. */
  private def canSpread(tpe: Type): Boolean =
    elementOf(tpe).isDefined && !Members.dataOf(tpe).exists(_.definition eq DataType.Dataset) && extensions("parallel").flatten.isEmpty

  private def isTypeOf(expr: syntax.Expr, scope: Scope): Boolean = expr match
    case syntax.Expr.Name(name) => isTypeName(name, scope)
    case _                      => false

  /** `Color.values`. */
  private def valuesOf(data: DataType, span: Span): Expr =
    data.cases.find(_.params.isDefined) match
      case Some(one) => invalid(s"'${data.name}' has no 'values', because '${one.name}' has fields", span)
      case None =>
        // Without fields, nothing says what a type parameter stands for.
        val typeArgs = data.typeParams.map(inference.open(_, span))
        val tpe = Type.Data(data, typeArgs)
        Expr.FromArray(Expr.MakeArray(tpe, data.cases.map(Expr.Create(_, typeArgs, Nil, span))), Type.Data(DataType.Vector, List(tpe)))

  private def isArrayName(name: syntax.Expr, scope: Scope): Boolean = name match
    case syntax.Expr.Name(name @ DataType.Array.name) => isTypeName(name, scope)
    case _                                            => false

  /** The type of the elements, if the type is a collection. */
  private def elementOf(tpe: Type): Option[Type] = tpe.known match
    case Type.Data(DataType.Array, List(element)) => Some(element)
    case other                                    => Members.as(other, DataType.Collection).map(_.args.head)

  /** The array that holds the elements of a collection, if there is one. */
  private def arrayOf(value: Expr): Option[Expr] = value.tpe.known match
    case Type.Data(DataType.Array, _) => Some(value)
    case Type.Data(vector @ (DataType.Vector | DataType.Items), List(element)) => Some(Expr.Field(value, vector.cases.head, 0, Type.array(element)))
    case Type.Data(DataType.MtVector, List(element)) => Some(Expr.ReadObject(value, DataType.MtVector.fields.head, Type.array(element)))
    case _                                           => None

  /** A value of a basic type as the data of the library that has its methods. */
  private def withMethods(value: Expr): Option[Expr] =
    methodsOf(value.tpe).map(data => Expr.Create(data.cases.head, Nil, List(Argument(data.cases.head.parameters.head, value))))

  private[typed] def methodsOf(tpe: Type): Option[DataType] = tpe.known match
    case Type.String => Some(DataType.Text)
    case Type.Char   => Some(DataType.Character)
    case Type.Int    => Some(DataType.Whole)
    case Type.Data(DataType.Vector, List(element)) if element.known == Type.Byte => Some(DataType.Bytes)
    case _           => None

  // Extensions

  private[typed] def extensionOf(method: Signature): Option[Extension] = method.place match
    case Place.Extended(extension) => Some(extension)
    case _                         => None

  /** Whether an extension is for a type. With `strictly`, its type parameters must also extend what they require. */
  private[typed] def fits(extension: Extension, tpe: Type, strictly: Boolean): Boolean =
    tpe.known match
      case _: Type.Open | Type.Unknown => false
      case found =>
        inference.trying {
          val opens = extension.typeParams.map(Type.Open(_))
          val target = extension.target.replace(extension.typeParams.zip(opens).toMap)
          val isFor = inference.same(target, found) || (target match
            case needed: Type.Data if needed.definition.isTrait => Members.as(found, needed.definition).exists(inference.same(_, needed))
            case _                                              => false
          )
          isFor && (!strictly || opens.forall(open => open.param.requirement.forall(needed => Members.meets(open.known, needed.definition))))
        }

  /** The method that a type of the library gets from a trait of the program that this file knows. */
  private def fromTrait(tpe: Type, name: String): Option[Signature] =
    if typer.isLibrary then None
    else
      types.values.iterator.filter(one => one.isTrait && one.added.nonEmpty).flatMap(Members.as(tpe, _))
        .flatMap(Members.method(_, name)).map(_.signature).find(!_.isPrivate)

  private[typed] def hasExtension(tpe: Type, name: String): Boolean =
    fromTrait(tpe, name).isDefined || extensions(name).flatten.flatMap(extensionOf).exists(fits(_, tpe, strictly = false))

  /** Finds the method of an extension for a value, which it returns as the type that the extension names. */
  private def extended(receiver: Expr, name: String, span: Span): Option[(Signature, Expr)] =
    def fitting(strictly: Boolean) =
      extensions(name).map(_.filter(method => extensionOf(method).exists(fits(_, receiver.tpe, strictly)))).find(_.nonEmpty)
    fromTrait(receiver.tpe, name).map(_ -> receiver).orElse(fitting(strictly = true).orElse(fitting(strictly = false)).map { found =>
      def target(method: Signature) = extensionOf(method).get.target
      // One for a `Circle` comes before one for every `Shape`.
      val closest = found.filter(one => found.forall(other => fits(extensionOf(other).get, target(one), strictly = false)))
      if closest.length != 1 then
        val several = if closest.isEmpty then found else closest
        val targets = several.map(target(_).show).distinct
        val reason = if targets.length > 1 then s"extensions of ${targets.init.mkString(", ")} and ${targets.last}" else s"several extensions of ${targets.head}"
        errors.report(s"${reason} have '${shownName(name)}', so it isn't clear which one is meant", span)
      val method = closest.headOption.getOrElse(found.head)
      val extension = extensionOf(method).get
      val opens = extension.typeParams.map(inference.open(_, span))
      method -> convert(receiver, extension.target.replace(extension.typeParams.zip(opens).toMap)).get
    })

  /** Whether an operator works on a type without a method for it. */
  private def isBuiltIn(symbol: String, tpe: Type): Boolean = symbol match
    case "==" | "!="           => true
    case Bodies.negation       => tpe.isNumeric && tpe.known != Type.ULong
    case "+"                   => tpe.isNumeric || tpe.known == Type.String
    case "[]"                  =>
      tpe.known match
        case Type.String | Type.Data(DataType.Array | DataType.Vector | DataType.MtVector, _) => true
        case Type.Data(definition, _)                                                          => definition.isTuple
        case _                                                                                 => false
    case "[]="                 =>
      tpe.known match
        case Type.String | Type.Data(DataType.Array | DataType.MtVector, _) => true
        case _                                                              => false
    case _ if arithmetic.contains(symbol)  => if arithmetic(symbol).isOnBits || arithmetic(symbol).isShift then tpe.holdsWhole else tpe.isNumeric
    case _ if comparisons.contains(symbol) => tpe.isOrdered || extendsOrdered(tpe)
    case _                                 => false

  /** Whether a type has a member, so that nothing would ever use an extension's method with this name. */
  private[typed] def alreadyHas(tpe: Type, name: String): Boolean =
    def isSpecial = tpe.known match
      case Type.String                        => name == "size"
      case Type.Char                          => name == "toInt"
      case Type.Data(DataType.Array, _)       => name == "size"
      case Type.Data(DataType.Dataset, _)     => Datasets.operations(name)
      case Type.Data(DataType.ChunkedDataset, _) => Datasets.chunkedOperations(name)
      case known                              => known.isNumeric && (conversions.contains(name) || name == "toDecimal")
    def inData = Members.dataOf(tpe).orElse(methodsOf(tpe).map(_.self)).exists { data =>
      !isHidden(data.definition, name) && hasMember(data, name) && !(name == "copy" && data.definition.isLibrary)
    }
    tpe.known != Type.Unknown && (name == "toString" || isSpecial || isBuiltIn(name, tpe) || inData)

  /** Calls a method of the library with typed arguments. */
  private def callMethod(receiver: Expr, name: String, args: List[Expr], span: Span): Expr =
    val method = Members.method(Members.dataOf(receiver.tpe).get, name).get.signature
    Expr.Call(method, Members.ownerArguments(receiver.tpe, method), Some(receiver), method.parameters.zip(args).map(Argument(_, _)), isExact = false)(span)

  /** The finished method that `super` stands for. */
  private def replaced(target: syntax.Expr.Super, name: String, scope: Scope): Meaning =
    def wrong(message: String) = Meaning.Value(invalid(message, target.span))
    (scope.self, scope.owner) match
      case (Some(self), Some(owner)) =>
        val found = target.from match
          case None => Right(Members.inherited(owner.self, name))
          case Some(parentName) =>
            owner.parents.find(_.definition.name == parentName)
              .toRight(s"'${owner.name}' doesn't extend '$parentName' directly")
              .map(parent => Members.method(parent, name).filter(!_.signature.isPrivate).toList)
        found.map(_.filter(_.signature.isFinished)) match
          case Left(message)    => wrong(message)
          case Right(List(one)) => Meaning.Function(one.signature, Some(Expr.Read(self)), isExact = true)
          case Right(Nil)       => wrong(s"no trait of '${owner.name}' has a finished '$name'")
          case Right(several) =>
            val choices = several.map(one => s"'super[${one.owner.definition.name}].$name'")
            wrong(s"several traits have a finished '$name'. Write ${choices.mkString(" or ")}")
      case _ if scope.unfinished.isDefined => wrong("'super' can't be used before every field has a value")
      case _                               => wrong("'super' can only be used in a method")

  /** Whether nothing in the program has this name. What it imports from the library doesn't count. */
  private[typed] def isFree(name: String, scope: Scope): Boolean =
    !scope.names.contains(name) && !functions.get(name).exists(_.isLibrary == typer.isLibrary) && !values.contains(name) && !scope.self.exists(self => hasMember(self.tpe, name))

  /** Whether a name stands for a function that the program imports from the library. */
  private[typed] def isFromLibrary(name: String, scope: Scope): Boolean = isFree(name, scope) && functions.contains(name)

  /** Whether a name from outside of functions stands for a function or a function value. */
  private[typed] def isFunctionName(name: String, span: Span): Boolean =
    functions.contains(name) || values.get(name).exists(typer.valueType(_, span).known.isInstanceOf[Type.Function])

  /** Whether a name refers to a type of the file, which something can hide. */
  private def isTypeName(name: String, scope: Scope): Boolean =
    types.contains(name) && !scope.names.contains(name) && !functions.contains(name) && !values.contains(name)
      && !scope.self.exists(self => hasMember(self.tpe, name))

  private def hasMember(tpe: Type, name: String): Boolean = Members.dataOf(tpe).exists { data =>
    val definition = data.definition
    definition.fields.exists(_.name == name) || definition.isObject && definition.values.contains(name) || Members.method(data, name).isDefined
      || definition.isRecord && !definition.isObject && (name == "copy" || definition.cases.head.parameters.exists(_.name == name))
  }

  private def member(receiver: Expr, name: String, span: Span, scope: Scope): Option[Meaning] = Members.dataOf(receiver.tpe).flatMap { data =>
    val Type.Data(definition, args) = data
    def recordField = definition.cases.headOption.filter(_ => definition.isRecord).flatMap { record =>
      record.parameters.indexWhere(_.name == name) match
        case -1    => None
        case index => Some(Meaning.Value(Expr.Field(receiver, record, index, record.fieldTypes(args)(index))))
    }
    def objectField = definition.fields.find(_.name == name).map { field =>
      if !scope.owner.contains(definition) then
        field.access match
          case Access.Public   => ()
          case Access.Private  => errors.report(s"'$name' is private", span)
          case Access.Unmarked => errors.report(s"'$name' can only be used inside '${definition.name}', because it isn't marked 'vl' or 'mt'", span)
      field.isRead = true
      val tpe = typer.fieldType(definition, field, span).replace(definition.typeParams.zip(args).toMap)
      Meaning.Value(if tpe.known == Type.Unknown then Expr.Invalid else Expr.ReadObject(receiver, field, tpe))
    }
    val isOperation = definition match
      case DataType.Dataset        => Datasets.operations(name)
      case DataType.Grouped        => Set("agg", "toMap")(name)
      case DataType.ChunkedDataset => Datasets.chunkedOperations(name) || name == "sorted"
      case DataType.ChunkedGroups  => name == "agg"
      case _                       => SqlQueries.isOperation(definition, name)
    if isOperation && !typer.isLibrary then Some(Meaning.OnDataset(receiver, name))
    else if (definition eq DataType.Array) && name == "size" then Some(Meaning.Value(Expr.Size(receiver)))
    else if isHidden(definition, name) then None
    else
      recordField.orElse(objectField)
        .orElse(definition.values.get(name).filter(_ => definition.isObject).map(valueIn(definition, _, name, span, scope)))
        .orElse(Members.method(data, name).map(found => Meaning.Function(found.signature, Some(receiver), isExact = false)))
        .orElse(Option.when(name == "copy" && definition.isRecord && !definition.isObject && !definition.isLibrary)(Meaning.Copy(receiver, data)))
  }

  /** Whether a record of the library has fields that only the library uses. */
  private def hidesContent(record: DataType): Boolean =
    record.isLibrary && (!record.isImported || record.cases.head.parameters.exists(_.variable.name.startsWith("_")))

  /** Whether a program can't use a member of a type of the library. */
  private[typed] def isHidden(definition: DataType, name: String): Boolean =
    definition.isLibrary && !typer.isLibrary && (name.startsWith("_") || (definition eq DataType.Dataset) && !Datasets.visible(name) || definition.isUnordered && Bodies.needsPositions(name))

  private def variable(name: String, span: Span, entry: Entry): Option[Variable] = entry match
    case Entry.Defined(variable) => Some(variable)
    case Entry.Broken            => None
    case Entry.Unfinished =>
      errors.report(s"'$name' can change, so a function can't use it before every field has a value", span)
      None
    case Entry.Later =>
      errors.report(s"'$name' is used before it is defined", span)
      None
    case Entry.Unusable(reason) =>
      errors.report(reason, span)
      None
    case Entry.Window(_, _) =>
      errors.report(s"'$name' is a window, which can only be used in 'over'", span)
      None
    case Entry.Function(_) =>
      errors.report(s"'$name' is a function, so it can't be assigned to", span)
      None
    case Entry.OnDemand(_) =>
      errors.report(s"'$name' can't be changed. Only an 'mt' can", span)
      None
    case Entry.Column(_) => None

  /** The case with this name, if the type is an enum that has it. */
  private def caseOf(tpe: Type, name: String): Option[DataCase] = tpe.known match
    case Type.Data(definition, _) if definition.isEnum => definition.findCase(name)
    case _                                                => None

  private def unknownMember(name: String, span: Span)(message: String): Expr =
    for notes <- typer.notes do notes.undefined += Notes.Undefined(name, span, isMember = true)
    invalid(message, span)

  private def undefined(name: String, hint: Option[Type], span: Span): Expr =
    val cases = if typer.isAmbiguous(name) then Nil else types.values.filter(data => data.isEnum && !data.isLibrary).flatMap(_.findCase(name)).map(one => s"'${one.fullName}'").toList.sorted
    if cases.nonEmpty then
      // After an error, nothing is known about the type that is needed here.
      if hint.exists(_.known == Type.Unknown) then Expr.Invalid
      else
        for notes <- typer.notes; one <- cases do notes.replacements += Notes.Replacement(s"Write $one", span, one.stripPrefix("'").stripSuffix("'"))
        invalid(s"'$name' needs the name of its enum here. Write ${cases.mkString(" or ")}", span)
    else
      val message = if Bodies.inTests(name) then s"'$name' can only be called in a function with '@test'" else if name == "inject" then Bodies.injectForm else s"'$name' is not defined"
      typer.undefined(name, message, span)
      Expr.Invalid

  /** The name as the source has it. */
  private def nameOf(expr: syntax.Expr): String = expr match
    case syntax.Expr.Name(name)        => name
    case syntax.Expr.Select(_, name)   => name
    case _                             => "this"

  /** Types a name or a member that is not called. The name of a function only
    * becomes a function value where one can be needed.
    */
  private def read(
      expr: syntax.Expr,
      typeArgs: Option[List[Type]],
      hint: Option[Type],
      scope: Scope,
      canBeFunction: Boolean = false
  ): Expr =
    val name = nameOf(expr)
    meaning(expr, hint, scope) match
      case Meaning.Value(value) => value
      case Meaning.Function(function, receiver, isExact) if function.params.isEmpty =>
        invoke(function, receiver, isExact, typeArgs, None, expr.span, hint, scope)
      case Meaning.Create(dataCase) if dataCase.params.isEmpty => create(dataCase, typeArgs, None, expr.span, hint, scope)
      case Meaning.Create(dataCase) =>
        val what = if dataCase.definition.isEnum then "a case with fields" else "a type"
        invalid(s"'$name' is $what. Create a value with parentheses", expr.span)
      // `user.toJson` and `json.as[User]` need no parentheses if they get no arguments.
      case Meaning.Function(function, receiver @ Some(_), isExact) if function.parameters.forall(_.hasDefault) && function.typeParams.exists(_.requirement.exists(needed => JsonCode.needs(needed.definition).isDefined)) =>
        invoke(function, receiver, isExact, typeArgs, Some(Nil), expr.span, hint, scope)
      case Meaning.Function(function, receiver, isExact) if canBeFunction || needsFunction(hint) =>
        functionValue(function, receiver, isExact, typeArgs, expr.span, hint, scope)
      case Meaning.NewCollection(_) | Meaning.NewBytes => invalid(s"'$name' is a type. Create a value with parentheses", expr.span)
      case Meaning.Print(endsLine) if hint.exists(_.known.isInstanceOf[Type.Function]) =>
        lambda(List((None, None, expr.span)), hint, expr.span, scope) { (params, _, _) =>
          val value = Expr.Read(params.head)
          if isUnknown(value) || !isPrintable(value, expr.span) then Expr.Invalid else Expr.Print(List(PrintPiece.Value(value)), endsLine)
        }
      case Meaning.OnDataset(data, "toMap") => datasets.operation(data, "toMap", Nil, expr.span, hint, scope)
      case Meaning.OnDataset(data, "sorted") => datasets.operation(data, "sorted", Nil, expr.span, hint, scope)
      case Meaning.Function(_, _, _) | Meaning.OnDataset(_, _) | Meaning.Print(_) | Meaning.Copy(_, _) | Meaning.NewArray(_) =>
        invalid(s"'$name' is a function. Call it with parentheses", expr.span)

  private def needsFunction(hint: Option[Type]): Boolean = hint.map(_.known).exists {
    case _: Type.Function | _: Type.Open => true
    case _                               => false
  }

  private def brackets(brackets: syntax.Expr.Brackets, hint: Option[Type], scope: Scope): Expr =
    brackets.typeArgs match
      case Some(typeArgs) if takesTypes(brackets.target, hint, scope) =>
        read(brackets.target, Some(typeArgs.map(typer.typeOf(_, scope.typeNames))), hint, scope)
      case _ =>
        val receiver = infer(brackets.target, None, scope)
        (brackets.index, receiver.tpe.known) match
          case (_, Type.Unknown)                            => Expr.Invalid
          case (None, _)                                    => invalid("this takes no type arguments", brackets.span)
          case (Some(index), _) if steps.canStep(receiver)  => jsonStep(receiver, index, brackets.span, scope)
          case (Some(slice: syntax.Expr.Slice), _)          => this.slice(receiver, slice, brackets.span, scope)
          case (Some(index), Type.String)                   => Expr.Element(receiver, check(index, Type.Int, scope), Type.Char)(brackets.span)
          case (Some(index), Type.Data(definition, args)) if definition.isTuple =>
            index match
              case syntax.Expr.WholeNumber(value, _, _) if value >= 0 && value < args.length =>
                Expr.Field(receiver, definition.cases.head, value.toInt, args(value.toInt))
              case _ => invalid(s"the index of this tuple must be a written number from 0 to ${args.length - 1}", index.span)
          case (Some(index), _) =>
            arrayOf(receiver) match
              case Some(array) => Expr.Element(array, check(index, Type.Int, scope), elementOf(receiver.tpe).get)(brackets.span)
              case None        => operator("[]", receiver, Some(index), brackets.span, scope)

  private def slice(receiver: Expr, slice: syntax.Expr.Slice, span: Span, scope: Scope): Expr =
    val parts = List(slice.start, slice.end, slice.step).map { part =>
      def optional(name: String, values: List[Expr]) =
        val dataCase = DataType.Option.findCase(name).get
        Expr.Create(dataCase, List(Type.Int), dataCase.parameters.zip(values).map(Argument(_, _)))
      part.fold(optional("None", Nil))(value => optional("Some", List(check(value, Type.Int, scope))))
    }
    val target = if receiver.tpe.known == Type.String then withMethods(receiver) else Some(receiver)
    target.filter(found => Members.dataOf(found.tpe).exists(data => data.definition.isSequence || (data.definition eq DataType.Text))) match
      case Some(found) if slice.step.isEmpty && Members.dataOf(found.tpe).exists(_.definition eq DataType.Text) => callMethod(found, "_between", parts.take(2), span)
      case Some(found) => callMethod(found, "_slice", parts, span)
      case None        => wrongOperand("[:]", receiver.tpe, span)

  /** Whether brackets after this expression hold types, and not an index. */
  private def takesTypes(target: syntax.Expr, hint: Option[Type], scope: Scope): Boolean = target match
    case syntax.Expr.Name("_room" | "_zero" | "_hasRank" | "_isText" | "_columns" | "_canShare" | "_isDecimal" | "_isFloat" | "_tooBig" | "_convert" | "_writeJson" | "_readJson" | "_checkJson" | "_readJsonKey" | "_makeJson" | "_takeJson" | "_absentJson" | "_schemaJson" | "_schemaPart" | "_schemaAvro" | "_sqlFields" | "_sqlTable" | "_sqlValues" | "_readRow" | "_writeRow") if typer.isLibrary => true
    case syntax.Expr.Name(name) if scope.names.contains(name) =>
      scope.names(name) match
        case Entry.Function(function) => function.params.isDefined || function.ownTypeParams.nonEmpty
        case _                        => false
    case syntax.Expr.Name(name) =>
      {
        def ownMethod = scope.self.flatMap(self => Members.dataOf(self.tpe)).flatMap(Members.method(_, name))
        scope.self.filter(self => hasMember(self.tpe, name)) match
          case Some(_) => ownMethod.exists(_.signature.ownTypeParams.nonEmpty)
          case None =>
            val function = scope.owner.filter(_ => scope.self.isEmpty).flatMap(_.companion.get(name)).orElse(functions.get(name))
            function.fold(!values.contains(name) && (types.contains(name) || name == "Bytes" || name == "inject" && isFree(name, scope)) || hint.exists(caseOf(_, name).isDefined) || scope.owner.exists(_.findCase(name).isDefined))(f => f.params.isDefined || f.ownTypeParams.nonEmpty)
      }
    case syntax.Expr.Select(syntax.Expr.Name(typeName), _) if isTypeName(typeName, scope) => true
    case syntax.Expr.Select(target, name) =>
      // Only methods with type parameters of their own take types. The receiver is typed again later.
      types.values.exists(_.methods.get(name).exists(_.ownTypeParams.nonEmpty)) || extensions(name).flatten.exists(_.ownTypeParams.nonEmpty)
    case _ => false

  // Calls

  private def call(call: syntax.Expr.Call, hint: Option[Type], scope: Scope): Expr =
    val (target, typeArgs) = call.target match
      case syntax.Expr.Brackets(target, _, Some(typeArgs)) if takesTypes(target, hint, scope) =>
        (target, Some(typeArgs.map(typer.typeOf(_, scope.typeNames))))
      case target => (target, None)
    val name = nameOf(target)
    val known = target match
      case syntax.Expr.Name(name) if scope.rows.isDefined && typeArgs.isEmpty => datasets.functionCall(name, call.args, call.span, scope)
      case syntax.Expr.Select(syntax.Expr.Name(typeName @ DataType.Dataset.name), "readCsv" | "readJsonl" | "readAvro")
          if isTypeName(typeName, scope) && types(typeName).isLibrary && !typer.isLibrary =>
        Some(datasets.readFile(name, typeArgs, call, hint, scope))
      case syntax.Expr.Select(syntax.Expr.Call(syntax.Expr.Name(function), args), "over")
          if (Datasets.aggregates(function) || Datasets.windowOnly(function)) && isFree(function, scope) =>
        call.args match
          case List(syntax.Argument(None, window, false)) => Some(datasets.over(function, args, window, call.span, scope))
          case _                                          => Some(invalid("'over' takes one window", call.span))
      case syntax.Expr.Name(_) if typer.isLibrary => builtin(name, typeArgs, call, hint, scope)
      case syntax.Expr.Name("inject") if isFree("inject", scope) => Some(injection(typeArgs, call, scope))
      case syntax.Expr.Name(_) if scope.test.isDefined && typeArgs.isEmpty => testCall(name, call, scope)
      case _                                      => None
    known.getOrElse(callFound(call, target, typeArgs, name, hint, scope))

  private def callFound(
      call: syntax.Expr.Call,
      target: syntax.Expr,
      typeArgs: Option[List[Type]],
      name: String,
      hint: Option[Type],
      scope: Scope
  ): Expr =
    def called(value: Expr): Option[Expr] = value.tpe.known match
      case Type.Function(inputs, result) => Some(callValue(value, inputs, result, call.args, call.span, scope))
      case _                             => None
    val isJsonObject = target match
      case syntax.Expr.Name("Json") => !scope.names.contains("Json") && types.get("Json").exists(data => JsonCode.isOwn(data.self, "Json"))
      case _                        => false
    if isJsonObject && !typer.isLibrary then return jsonObject(call, scope)
    val isExactNumber = target match
      case syntax.Expr.Name(name) => name == DataType.Exact.name && isTypeName(name, scope) && (types(name) eq DataType.Exact)
      case _                      => false
    if isExactNumber && !typer.isLibrary && !hint.exists(caseOf(_, name).isDefined) then return exactNumber(call, scope)
    val found = meaning(target, hint, scope) match
      // `sorted` can also get what to sort by, and whether to reverse the order, and `join` what to put in between.
      case Meaning.Function(function, Some(receiver), _) if function.isLibrary && function.owner.isDefined && Set("sorted", "join")(name) =>
        val form =
          if name == "join" then "_joinedBy"
          else if call.args.nonEmpty && call.args.forall(_.name.contains("reverse")) then "_sortedAs"
          else "_sortedBy"
        Meaning.Function(collectionMethod(form), Some(receiver), isExact = false)
      // With a time limit, `await` comes from 'jez.time'.
      case Meaning.Function(function, Some(receiver), _) if name == "await" && call.args.nonEmpty && function.owner.exists(_.isFuture) =>
        extended(receiver, "_awaitIn", target.span) match
          case Some((method, value)) => Meaning.Function(method, Some(value), isExact = false)
          case None                  => Meaning.Value(invalid("a time limit for 'await' needs an import of 'jez.time'", call.span))
      case other => other
    found match
      case Meaning.Function(function, Some(receiver), _) if !typer.isLibrary && Routes.isServer(function) =>
        routeCall(function, receiver, call, scope).getOrElse(invoke(function, Some(receiver), isExact = false, typeArgs, Some(call.args), call.span, hint, scope))
      case Meaning.Function(function, receiver, isExact) if function.params.isDefined =>
        // In `json.where(_.done == yes)`, the parameter is a `Json` if nothing says something else.
        val types = typeArgs.orElse(Option.when(receiver.exists(steps.canStep) && (name == "where" || name == "update") && call.args.lastOption.exists(_.value match
          case _: syntax.Expr.ShortLambda           => true
          case syntax.Expr.Lambda(List(param), _) => param.tpe.isEmpty
          case _                                    => false
        ))(List(steps.json)))
        invoke(function, receiver, isExact, types, Some(call.args), call.span, hint, scope)
      case Meaning.Function(function, receiver, isExact) if function.result.known.isInstanceOf[Type.Function] =>
        called(invoke(function, receiver, isExact, typeArgs, None, target.span, None, scope)).get
      case Meaning.Create(dataCase) if dataCase.params.isDefined =>
        create(dataCase, typeArgs, Some(call.args), call.span, hint, scope)
      case Meaning.Copy(receiver, Type.Data(definition, args)) =>
        val record = definition.cases.head
        if call.args.exists(_.name.exists(_.contains('.'))) then copyWithPaths(receiver, call.args, scope)
        else Expr.Copy(receiver, record, arguments("copy", record.parameters, record.fieldTypes(args), call.args, None, call.span, scope))
      case Meaning.Print(endsLine) => print(name, endsLine, call, scope)
      case Meaning.OnDataset(data, name) if SqlQueries.isQuery(data.tpe) => queries.operation(data, name, call.args, call.span, scope)
      case Meaning.OnDataset(data, name) => datasets.operation(data, name, call.args, call.span, hint, scope)
      case Meaning.NewArray(function) => filledArray(function, typeArgs, call, hint, scope)
      case Meaning.NewCollection(DataType.MtPriorityQueue) => newQueue(typeArgs, call, hint, scope)
      case Meaning.NewBytes => newCollection(DataType.Vector, Some(typeArgs.fold(List(Type.Byte)) { _ =>
        errors.report("'Bytes' takes no type arguments", call.span)
        List(Type.Byte)
      }), call, hint, scope)
      case Meaning.NewCollection(definition) => newCollection(definition, typeArgs, call, hint, scope)
      case Meaning.Value(value) =>
        def report(value: Expr): Unit =
          val what = value match
            case _ if steps.isPlace(value) => s"Json has no method '$name'"
            case _: Expr.Convert | _: Expr.Size | _: Expr.Format => s"'$name' is called without parentheses"
            case _: Expr.Read | _: Expr.Field | _: Expr.ReadObject => s"'$name' is a value, not a function"
            case _ => "this is a value, not a function"
          errors.report(what, if Set("size", "toString")(name) || value.isInstanceOf[Expr.Convert] then call.span else target.span)
        called(value).getOrElse {
          if !isUnknown(value) then report(value)
          ignoreArguments(call.args, scope)
        }
      case Meaning.Function(_, _, _) | Meaning.Create(_) =>
        errors.report(s"'$name' is called without parentheses", call.span)
        ignoreArguments(call.args, scope)

  // Services

  /** `inject[App](settings, database)` */
  private def injection(typeArgs: Option[List[Type]], call: syntax.Expr.Call, scope: Scope): Expr =
    val args = call.args.map(arg => (inference.completing(infer(arg.value, None, scope)), arg.value.span))
    for arg <- call.args do
      if arg.name.isDefined then errors.report("the values for 'inject' have no names. Their types say where they go", arg.span)
      if arg.spread then errors.report("only a parameter with '*' takes an argument with '*'", arg.span)
    typeArgs match
      case Some(List(needed)) =>
        if args.exists((value, _) => isUnknown(value)) || needed.known == Type.Unknown || call.args.exists(arg => arg.name.isDefined || arg.spread) then Expr.Invalid
        else
          val (setups, values) = args.map((value, span) => { val (setup, read) = named(value); (setup, (read, span)) }).unzip
          val services = typer.shared.services.toList.sortBy(service => (service.file, service.span.start))
          Services(services, errors, convert(_, _).isDefined, (value, tpe, span) => convert(value, tpe).map(checkCopy(_, span)), typer.takes, one => typer.notes.foreach(_.injected += one)).inject(needed, values, call.span) match
            case Some((steps, value, injection)) =>
              typer.shared.injections += injection
              for notes <- typer.notes do notes.injections += injection
              if setups.forall(_.isEmpty) && steps.isEmpty then value else Expr.Block(setups.flatten ++ steps, value)
            case None => Expr.Invalid
      case _ => invalid(Bodies.injectForm, call.span)

  // Routes of a server

  private val routes = Routes(errors)

  /** `server.get("/users/{id}", find)` and `server.add(Users())`. Empty if the arguments don't fit, which the usual check then reports. */
  private def routeCall(function: Signature, receiver: Expr, call: syntax.Expr.Call, scope: Scope): Option[Expr] =
    val names = function.parameters.map(_.name)
    val (unnamed, named) = call.args.span(_.name.isEmpty)
    val given_ = (names.zip(unnamed) ++ named.flatMap(arg => arg.name.map(_ -> arg))).toMap
    val isRight = !call.args.exists(_.spread) && named.forall(_.name.exists(names.contains)) && given_.size == call.args.length
      && function.parameters.forall(p => p.hasDefault || given_.contains(p.name))
    def text(name: String): Expr = check(given_(name).value, Type.String, scope)
    if !isRight then None
    else if function.name == "add" then
      val source = given_("controller").value
      // The elements of a list that is written here can have different classes, and so can the branches.
      val controller = source match
        case syntax.Expr.Call(syntax.Expr.Name("List"), _) => infer(source, Some(Type.Data(DataType.List, List(Routes.controller))), scope)
        case _: (syntax.Expr.If | syntax.Expr.Match)       => check(source, Routes.controller, scope)
        case _                                             => infer(source, None, scope)
      val under = given_.get("under").map(arg => check(arg.value, Type.String, scope)).getOrElse(Expr.Text(""))
      def add(function: Signature) = convert(controller, function.parameters.head.variable.tpe).map { value =>
        Expr.Call(function, Nil, Some(receiver), function.parameters.zip(List(value, under)).map(Argument(_, _)), isExact = false)(call.span)
      }
      Some(
        if List(receiver, controller, under).exists(isUnknown) then Expr.Invalid
        else add(function).orElse(add(function.owner.get.methods("_addAll"))).getOrElse {
          val tpe = controller.tpe
          val needed = if elementOf(tpe).isDefined then "a controller or a List of them" else "a class that extends Controller"
          invalid(s"'add' needs $needed, not ${JsonCode.article(tpe)}", call.span)
        }
      )
    else
      val texts = names.init.map(text)
      def written(name: String) = names.indexOf(name) match
        case -1    => None
        case index => Some(texts(index)).collect { case Expr.Text(value) => value }
      val method = if function.name == "route" then written("method") else Some(function.name.toUpperCase)
      val (setup, handler) = routeHandler(given_("answer").value, scope)
      Some(
        if (receiver :: texts).exists(isUnknown) then Expr.Invalid
        else handler.flatMap(routes.answerer(_, method, written("path"), given_("answer").span)).fold(Expr.Invalid) { work =>
          val made = routes.added(receiver, if texts.length == 2 then texts.head else Expr.Text(function.name.toUpperCase), Expr.Text(""), texts.last, work, call.span)
          if setup.isEmpty then made else Expr.Block(setup, made)
        }
      )

  /** The function that answers requests, and what has to run once before that. */
  private def routeHandler(source: syntax.Expr, scope: Scope): (List[Statement], Option[Routes.Handler]) =
    def ofRequest = Some(Type.Function(List(Routes.request), inference.open(TypeParam("_", Variance.Exact), source.span)))
    def ofValue(value: Expr): (List[Statement], Option[Routes.Handler]) = value.tpe.known match
      case Type.Unknown => (Nil, None)
      case Type.Function(inputs, result) =>
        val params = value match
          case Expr.Lambda(variables, _) => variables.map(v => Parameter(v, writesDefault = false))
          case _                         => inputs.map(tpe => Parameter(Variable("_", tpe, mutable = false), writesDefault = false))
        val (setup, function) = value match
          case _: Expr.Lambda => (Nil, value)
          case _              => this.named(value)
        (setup, Some(Routes.Handler(params, inputs, result, _ => None, args => Expr.CallValue(function, args, result))))
      case other =>
        errors.report(s"a route needs a function, not ${JsonCode.article(other)}", source.span)
        (Nil, None)
    source match
      case syntax.Expr.Block(List(only: syntax.Expr)) => routeHandler(only, scope)
      case syntax.Expr.Lambda(List(param), _) if param.tpe.isEmpty => ofValue(infer(source, ofRequest, scope))
      case syntax.Expr.ShortLambda(1, _) | _: syntax.Expr.MatchLambda => ofValue(infer(source, ofRequest, scope))
      case _: syntax.Expr.Name | _: syntax.Expr.Select =>
        meaning(source, None, scope) match
          case Meaning.Function(function, receiver, isExact) if function.params.isDefined && function.ownTypeParams.isEmpty && !function.isLibrary =>
            checkAccess(function, source.span, scope)
            if receiver.exists(isUnknown) then (Nil, None)
            else
              val (setup, read) = receiver.fold((Nil, None))(value => { val (setup, read) = this.named(value); (setup, Some(read)) })
              (setup, Some(Routes.Handler.of(function, read, isExact, source.span)))
          case Meaning.Value(value) => ofValue(value)
          case _                    => ofValue(infer(source, ofRequest, scope))
      case _ => ofValue(infer(source, None, scope))

  // Arrays and strings

  private def filledArray(
      name: String,
      written: Option[List[Type]],
      call: syntax.Expr.Call,
      hint: Option[Type],
      scope: Scope
  ): Expr =
    val List(element) = typeArguments(name, DataType.Array.typeParams, written, call.span): @unchecked
    useHint(Type.array(element), hint)
    val params = List("size" -> Type.Int, if name == "fill" then "value" -> element else "function" -> Type.Function(List(Type.Int), element))
      .map((name, tpe) => Parameter(Variable(name, tpe, mutable = false), writesDefault = false))
    val args = arguments(name, params, params.map(_.variable.tpe), call.args, Some(name), call.span, scope)
    def index = Variable("index", Type.Int, mutable = false)
    params.flatMap(param => args.find(_.parameter eq param)).map(_.value) match
      case List(size, value) if isUnknown(size) || isUnknown(value) => Expr.Invalid
      case List(size, value) if name == "fill"                      => Expr.FillArray(element, size, index, value)
      case List(size, Expr.Lambda(List(param), body)) if !canEnd(body) => Expr.FillArray(element, size, param, body)
      case List(size, function) =>
        // The function comes from an expression, which must run only once and after the size.
        val (setup, read) = named(function)
        val (sizeSetup, readSize) = named(size)
        val position = index
        Expr.Block(sizeSetup ++ setup, Expr.FillArray(element, readSize, position, Expr.CallValue(read, List(Expr.Read(position)), element)))
      case _ => Expr.Invalid

  /** Whether there is a `?` in code that ends the function value around it. */
  private def canEnd(code: Any): Boolean = code match
    case _: Expr.PassUp     => true
    case _: Expr.Lambda     => false
    case _: (Type | Signature | DataCase | Parameter | Variable) => false
    case parts: Iterable[?] => parts.exists(canEnd)
    case part: Product      => part.productIterator.exists(canEnd)
    case _                  => false

  /** `List(1, 2)` and the like. */
  private def newCollection(
      definition: DataType,
      written: Option[List[Type]],
      call: syntax.Expr.Call,
      hint: Option[Type],
      scope: Scope
  ): Expr =
    val typeArgs = typeArguments(definition.name, definition.typeParams, written, call.span)
    typer.checkKeys(definition, typeArgs, call.span)
    val tpe = Type.Data(definition, typeArgs)
    useHint(tpe, hint)
    val element = elementOf(tpe).get
    for arg <- call.args do
      if arg.name.isDefined then errors.report("the elements of a collection have no names", arg.span)
    val values = call.args.map(_.value)
    if call.args.exists(_.spread) then
      val all = repeated(call.args.map(arg => arg.copy(name = None)(using arg.span)), Some(Type.Data(DataType.Vector, List(element))), call.span, scope)
      if isUnknown(all) then Expr.Invalid
      else
        val array = callMethod(all, "toArray", Nil, call.span)
        if definition eq DataType.Array then array else Expr.FromArray(array, tpe)
    else writtenCollection(definition, tpe, element, values, call.span, scope)

  /** The `Vector` that a parameter with `*` gets. `values*` stands for each element of a collection. */
  private def repeated(args: List[syntax.Argument], hint: Option[Type], span: Span, scope: Scope): Expr =
    val element = hint.map(_.known) match
      case Some(Type.Data(DataType.Vector, List(element))) => element
      case Some(Type.Unknown)                              => Type.Unknown
      case _                                               => inference.open(DataType.Vector.typeParams.head, span)
    val tpe = Type.Data(DataType.Vector, List(element))
    if !args.exists(_.spread) then writtenCollection(DataType.Vector, tpe, element, args.map(_.value), span, scope)
    else
      // The collections can tell the type of the elements between them.
      val spread = args.map { arg =>
        Option.when(arg.spread) {
          val value = infer(arg.value, None, scope)
          elementOf(value.tpe) match
            case _ if isUnknown(value) => Expr.Invalid
            case None => invalid(s"only a collection can be passed with '*', and ${value.tpe.show} isn't one", arg.span)
            case Some(found) if !inference.same(element, found) =>
              invalid(s"expected elements of the type ${element.show}, found ${found.show}", arg.span)
            case _ => if value.tpe.known.asInstanceOf[Type.Data].definition eq DataType.Vector then value else callMethod(value, "toVector", Nil, arg.span)
        }
      }
      val parts = args.zip(spread).map((arg, value) => value.getOrElse(writtenCollection(DataType.Vector, tpe, element, List(arg.value), arg.span, scope)))
      if parts.exists(isUnknown) then Expr.Invalid
      else if parts.length == 1 then parts.head
      else
        val join = Library.standard.function("_joinedParts")
        Expr.Call(join, List(element), None, List(Argument(join.parameters.head, Expr.MakeArray(tpe, parts))), isExact = false)(span)

  private def writtenCollection(definition: DataType, tpe: Type, element: Type, values: List[syntax.Expr], span: Span, scope: Scope): Expr =
    val typed =
      if !element.known.isInstanceOf[Type.Open] then values.map(check(_, element, scope))
      else if values.isEmpty then Nil
      else
        val same = sameType(together(values.map(_ -> scope), None), "the elements of this collection", span)
        for first <- same.headOption do inference.same(element, first.tpe): Unit
        same
    if typed.length < values.length || typed.exists(isUnknown) then Expr.Invalid
    else
      val array = Expr.MakeArray(element, typed)
      if definition eq DataType.Array then array else Expr.FromArray(array, tpe)

  /** A priority queue gets its order like `sorted`, and no elements. */
  private def newQueue(written: Option[List[Type]], call: syntax.Expr.Call, hint: Option[Type], scope: Scope): Expr =
    val definition = DataType.MtPriorityQueue
    val List(element) = typeArguments(definition.name, definition.typeParams, written, call.span): @unchecked
    useHint(Type.Data(definition, List(element)), hint)
    def made(name: String, others: Signature => List[Type]): Expr =
      val function = Library.standard.function(name)
      invoke(function, None, isExact = false, Some(element :: others(function)), Some(call.args), call.span, None, scope)
    if call.args.forall(_.name.contains("reverse")) then
      typer.whenKnown {
        if element.known != Type.Unknown && !isOrdered(element) then
          errors.report(s"${element.show} doesn't extend Ordered[${element.show}]. Add a function that gives what to sort by", call.span)
      }
      made("_queueOf", _ => Nil)
    else made("_queueBy", function => List(inference.open(function.ownTypeParams.last, call.span)))

  /** Types a call of something that only the library can do. */
  private def builtin(name: String, typeArgs: Option[List[Type]], call: syntax.Expr.Call, hint: Option[Type], scope: Scope): Option[Expr] =
    val args = call.args.map(_.value)
    def value(index: Int): Expr = infer(args(index), None, scope)
    def checked(index: Int, tpe: Type): Expr = check(args(index), tpe, scope)
    def element(array: Expr): Type = elementOf(array.tpe).getOrElse(Type.Unknown)
    /** Something with an array, an index, and perhaps an element. */
    def onElement(operation: Operation, changes: Boolean): Expr =
      val array = value(0)
      val item = element(array)
      val rest = checked(1, Type.Int) :: (if changes then List(checked(2, item)) else Nil)
      Expr.Builtin(operation, array :: rest, if changes then Type.Unit else item)
    def rowOf(columns: Expr): Type = columns.tpe.known.asInstanceOf[Type.Data].args.head.known
    def made(operation: Operation, tpe: Type, args: Expr*) = Expr.Builtin(operation, args.toList, tpe)
    name match
      case "_get"    => Some(onElement(Operation.Get, changes = false))
      case "_set"    => Some(onElement(Operation.Set, changes = true))
      case "_take"   => Some(onElement(Operation.Take, changes = false))
      case "_put"    => Some(onElement(Operation.Put, changes = true))
      case "_resize" => Some(made(Operation.Resize, Type.Unit, value(0), checked(1, Type.Int)))
      case "_room"   => Some(made(Operation.Room, Type.array(typeArgs.get.head), checked(0, Type.Int)))
      case "_push" =>
        val array = value(0)
        val added = checked(1, element(array))
        array match
          case Expr.Read(variable) if variable.mutable => Some(Expr.Collect(variable, added))
          case field                                   => Some(made(Operation.Push, Type.Unit, field, added))
      case "_columns" => Some(made(Operation.MakeColumns, Type.Data(DataType.Columns, typeArgs.get), checked(0, Type.Int)))
      case "_row"     => Some { val columns = value(0); made(Operation.Row, rowOf(columns), columns, checked(1, Type.Int)) }
      case "_putRow"  => Some { val columns = value(0); made(Operation.PutRow, Type.Unit, columns, checked(1, Type.Int), checked(2, rowOf(columns))) }
      case "_resizeColumns" => Some(made(Operation.ResizeColumns, Type.Unit, value(0), checked(1, Type.Int)))
      case "_copyRows"      => Some(made(Operation.CopyRows, Type.Unit, args.indices.map(value)*))
      case "_moveRows"      => Some(made(Operation.MoveRows, Type.Unit, args.indices.map(value)*))
      case "_copyTexts" => Some { val columns = value(0); made(Operation.CopyTexts, columns.tpe, columns, checked(1, Type.Int)) }
      case "_secondColumns" =>
        Some { val columns = value(0); made(Operation.SecondColumns, Type.Data(DataType.Columns, List(rowOf(columns).asInstanceOf[Type.Data].args.last)), columns) }
      case "_pairColumns" =>
        val all = args.indices.map(value)
        Some(made(Operation.PairColumns, Type.Data(DataType.Columns, List(Type.tuple(List(rowOf(all(0)), rowOf(all(2)))))), all*))
      case "_matches" => Some(made(Operation.Matches, Type.Int, value(0), checked(1, Type.Int), checked(2, Type.Int)))
      case "_zeros"  => Some(made(Operation.Zeros, Type.Int, checked(0, Type.Int)))
      case "_isOnly" => Some(made(Operation.IsOnly, Type.Bool, value(0)))
      case "_isSafe" => Some(made(Operation.IsSafe, Type.Bool, value(0)))
      case "_canShare" => Some(made(Operation.CanShare(typeArgs.get.head), Type.Bool))
      case "_share"  => Some(made(Operation.Share, Type.Unit, value(0)))
      case "_less"   => Some(made(Operation.Less, Type.Bool, value(0), value(1)))
      case "_sameValue" => Some { val first = value(0); made(Operation.SameValue, Type.Bool, first, checked(1, first.tpe)) }
      case "_hash"   => Some(made(Operation.Hash, Type.Int, value(0)))
      case "_longHash" => Some(made(Operation.LongHash, Type.Long, value(0)))
      case "_hasRank" => Some(made(Operation.HasRank(typeArgs.get.head), Type.Bool))
      case "_isText"  => Some(made(Operation.IsText(typeArgs.get.head), Type.Bool))
      case "_asText"  => Some(made(Operation.AsText, Type.String, value(0)))
      case "_isDecimal" => Some(made(Operation.IsDecimal(typeArgs.get.head), Type.Bool))
      case "_isFloat"   => Some(made(Operation.IsFloat(typeArgs.get.head), Type.Bool))
      case "_wraps"     => Some(made(Operation.Wraps, Type.Bool))
      case "_tooBig"    => Some(made(Operation.TooBig(typeArgs.get.head), Type.Unit))
      case "_convert"   => Some(Expr.Convert(value(0), typeArgs.get.head)(call.span))
      case "_rank"   => Some(made(Operation.Rank, Type.Long, value(0)))
      case "_wrappingAdd" => Some { val first = value(0); made(Operation.WrappingAdd, first.tpe, first, checked(1, first.tpe)) }
      case "_add"    => Some { val first = value(0); made(Operation.Add, first.tpe, first, checked(1, first.tpe)) }
      case "_zero"   => Some(made(Operation.Zero, typeArgs.get.head))
      case "_stop"   => Some(made(Operation.Stop, Type.Unit, checked(0, Type.String)))
      case "_stopAt" => Some(made(Operation.StopAt, Type.Unit, checked(0, Type.Int), checked(1, Type.Int)))
      case "_writeJson"   => Some(made(Operation.WriteJson(typeArgs.get.head), Type.Unit, value(0), checked(1, Type.Bool)))
      case "_readJson"    => Some(made(Operation.ReadJson(typeArgs.get.head), Type.option(typeArgs.get.head), value(0)))
      case "_checkJson"   => Some(made(Operation.CheckJson(typeArgs.get.head), Type.Unit, value(0), value(1)))
      case "_makeJson"    => Some(made(Operation.MakeJson(typeArgs.get.head), types("Json").self, value(0)))
      case "_takeJson"    => Some(made(Operation.TakeJson(typeArgs.get.head), Type.option(typeArgs.get.head), value(0)))
      case "_absentJson"  => Some(made(Operation.AbsentJson(typeArgs.get.head), Type.option(typeArgs.get.head)))
      case "_sqlFields"   => Some(made(Operation.SqlFields(typeArgs.get.head), Type.String))
      case "_sqlTable"    => Some(made(Operation.SqlTable(typeArgs.get.head), Type.String))
      case "_sqlValues"   => Some(made(Operation.SqlValues(typeArgs.get.head), SqlCode.call("_roomForValues").tpe, value(0)))
      case "_writeRow"    => Some(made(Operation.WriteRow(typeArgs.get.head), Type.Unit, value(0)))
      case "_readRow"     => Some(made(Operation.ReadRow(typeArgs.get.head), Type.option(typeArgs.get.head), value(0)))
      case "_schemaPart"  => Some(made(Operation.SchemaPart(typeArgs.get.head), Type.String))
      case "_schemaJson"  => Some(made(Operation.SchemaJson(typeArgs.get.head), Type.String))
      case "_schemaAvro"  => Some(made(Operation.SchemaAvro(typeArgs.get.head), Type.String))
      case "_readJsonKey" => Some(made(Operation.ReadJsonKey(typeArgs.get.head), Type.option(typeArgs.get.head), value(0)))
      case "_fail"   => Some(made(Operation.Fail, typeArgs.map(_.head).orElse(hint).get, checked(0, Type.String)))
      case "_toChar" => Some(made(Operation.ToChar, Type.Char, checked(0, Type.Int)))
      case "_from" =>
        val array = value(0)
        Some(Expr.FromArray(array, Type.Same(scope.self.get.tpe, element(array))))
      case "_toMap" =>
        val array = value(0)
        Some(Expr.FromArray(array, Type.Same(Type.Data(DataType.Map, List(Type.Unit, Type.Unit)), element(array))))
      case "_toSortedMap" =>
        val array = value(0)
        Some(Expr.FromArray(array, Type.Same(Type.Data(DataType.SortedMap, List(Type.Unit, Type.Unit)), element(array))))
      case _ => None

  /** A text where a query is expected. Its values go to the database apart from it. */
  private def sql(text: syntax.Expr.Text, scope: Scope): Expr =
    val sources = text.parts.collect { case TextPiece.Value(value) => value }
    val texts = mutable.ListBuffer("")
    for part <- text.parts do
      part match
        case TextPiece.Characters(characters) => texts(texts.length - 1) += characters
        case _: TextPiece.Value               => texts += ""
    for index <- SqlCode.hidden(texts.toList) do
      errors.report("a value in quotes or in a comment is not a value for the database. Leave out the quotes, also for a text", sources(index).span)
    val pieces = text.parts.map {
      case TextPiece.Characters(characters) => PrintPiece.Characters(characters)
      case TextPiece.Value(source) =>
        val value = infer(source, None, scope)
        if !isUnknown(value) && !SqlCode.isSql(value.tpe) then
          typer.whenKnown(for problem <- SqlCode.problem(value.tpe, isRow = false) do errors.report(problem, source.span))
        PrintPiece.Value(value)
    }
    val isBroken = pieces.exists {
      case PrintPiece.Value(value) => isUnknown(value)
      case _                       => false
    }
    if isBroken then Expr.Invalid else SqlCode.query(pieces)

  /** The text that a string with values in it stands for. */
  private def format(value: syntax.Expr, scope: Scope): Expr =
    val pieces = printed(value, scope)
    val isBroken = pieces.exists {
      case PrintPiece.Value(value) => isUnknown(value)
      case _                       => false
    }
    if isBroken then Expr.Invalid else Expr.Format(pieces)

  private def text(value: Expr, source: syntax.Expr): Expr =
    if value.tpe.known == Type.String then value
    else if isPrintable(value, source.span) then Expr.Format(List(PrintPiece.Value(value)))
    else Expr.Invalid

  /** Reports a value that can't be written as text. */
  private def isPrintable(value: Expr, span: Span): Boolean =
    if value.tpe.known == Type.Unit then errors.report("this has no value to print", span)
    // The path of `JsonPlaces` can hold one, but only what is there gets printed.
    val holdsFunction = Members.holdsFunction(value.tpe) && !JsonCode.isOwn(value.tpe, "JsonPlaces")
    val isChunked = Datasets.isChunked(value.tpe)
    if holdsFunction then errors.report("a function can't be printed", span)
    if isChunked then errors.report("a ChunkedDataset can't be printed. Use 'collect()' first, or 'take(n).collect()' for the first rows", span)
    value.tpe.known != Type.Unit && !holdsFunction && !isChunked

  // Loops

  /** A range that is written out, such as `0 until n by 2`, or nothing if this is something else. */
  private def range(expr: syntax.Expr, scope: Scope): Option[Expr] =
    def ends(expr: syntax.Expr, step: Option[syntax.Expr]): Option[Expr] = expr match
      case syntax.Expr.Infix(start, word @ ("to" | "until"), end) =>
        val typed = together((start :: end :: step.toList).map(_ -> scope), None)
        val first = typed.head
        if typed.exists(isUnknown) then Some(Expr.Invalid)
        else if Members.dataOf(first.tpe).isDefined then None
        else
          typed.find(part => !part.tpe.isWhole || part.tpe.isUnsigned).map(wrong => wrongOperand(word, wrong.tpe, expr.span)).orElse {
            typed.tail.find(_.tpe.known != first.tpe.known).map(other => differentOperands(word, first.tpe, other.tpe, expr.span))
          }.orElse(Some(Expr.MakeRange(first, typed(1), includesEnd = word == "to", typed.lift(2))(expr.span)))
      case _ => None
    expr match
      case syntax.Expr.Infix(inner, "by", step) => ends(inner, Some(step))
      case _                                    => ends(expr, None)

  private def forLoop(loop: syntax.Expr.For, hint: Option[Type], scope: Scope): Expr =
    /** `body` gets the scope inside all the loops. */
    def loops(sources: List[syntax.ForSource], first: Option[Expr], scope: Scope)(body: Scope => Expr): Expr = sources match
      case Nil => body(scope)
      case source :: others =>
        val values = first.getOrElse(this.values(source.values, scope))
        val element = values.tpe.known match
          case Type.String => Some(Type.Char)
          case Type.Data(DataType.Range, _) =>
            values match
              case range: Expr.MakeRange => Some(range.start.tpe)
              case _                     => Some(Type.Int)
          case Type.Unknown => Some(Type.Unknown)
          case Type.Data(DataType.Channel, List(element)) => Some(element)
          case tpe =>
            val found = elementOf(tpe)
            val hint = tpe match
              case Type.Data(DataType.Option | DataType.Result, _) if first.isEmpty => " in a loop over a collection. Use 'match' or 'getOrElse' inside the loop"
              case _                                                               => ""
            if found.isEmpty then errors.report(s"'for' can't go through ${tpe.show}$hint", source.values.span)
            found.orElse(Some(Type.Unknown))
        val errorsBefore = errors.count
        val (pattern, inner) = patternScope(source.target, element.get, mutable = false, scope)
        if errors.count == errorsBefore && element.get.known != Type.Unknown && Coverage.missing(List(pattern), element.get).isDefined then
          errors.report("this pattern doesn't fit every value", source.target.span)
        // In the library, `if _while(...)` ends the loop as soon as the condition is false.
        val (ends, otherFilters) = source.filters.partitionMap {
          case syntax.Expr.Call(syntax.Expr.Name("_while"), List(condition)) if typer.isLibrary => Left(condition.value)
          case filter                                                                          => Right(filter)
        }
        val filters = otherFilters.map(check(_, Type.Bool, inner))
        val rest = loops(others, None, inner)(body)
        val filtered = filters.foldRight(rest)((filter, body) => Expr.If(filter, body, Expr.UnitValue))
        val (variable, complete) = pattern match
          case Pattern.Bind(variable, Pattern.Anything) => (variable, filtered)
          case Pattern.Anything                         => (Variable("_", element.get, mutable = false), filtered)
          case _ =>
            val variable = Variable("element", element.get, mutable = false)
            (variable, Expr.Block(List(Statement.TakeApart(pattern, Expr.Read(variable))), filtered))
        if isUnknown(values) || element.get.known == Type.Unknown then Expr.Invalid
        else
          val goesOn = ends.headOption.map(check(_, Type.Bool, scope))
          values.tpe.known match
            case Type.Data(DataType.Channel, _) =>
              val (setup, channel) = named(values)
              val loop = Expr.ForEach(variable, callMethod(channel, "receive", Nil, source.values.span), complete, goesOn)(Some(source.target.span))
              if setup.isEmpty then loop else Expr.Block(setup, loop)
            case _ => Expr.ForEach(variable, values, complete, goesOn)(Some(source.target.span))

    val first = loop.sources.head
    val source = values(first.values, scope)
    source.tpe.known match
      case Type.Data(definition @ (DataType.Option | DataType.Result), args) => return overOne(loop, source, definition, args, hint, scope)
      case _                                                                 => ()
    if !loop.yields then loops(loop.sources, Some(source), scope)(check(loop.body, Type.Unit, _))
    else
      // A name makes it possible to ask for the size first. A range in a loop is faster without one.
      val (setup, through) = if source.isInstanceOf[Expr.MakeRange] then (Nil, source) else named(source)
      val neededElement = hint.flatMap(tpe => if tpe.known == Type.String then Some(Type.Char) else elementOf(tpe)).filter(!_.known.isInstanceOf[Type.Open])
      var element: Type = Type.Unknown
      var result = Variable("result", Type.Unknown, mutable = true)
      val body = loops(loop.sources, Some(through), scope) { inner =>
        val value = neededElement.fold(infer(loop.body, None, inner))(check(loop.body, _, inner))
        element = neededElement.getOrElse(value.tpe)
        if element.known == Type.Unit then errors.report("this has no value to collect", loop.body.span)
        result = Variable("result", Type.array(element), mutable = true)
        Expr.Collect(result, value)
      }
      if isUnknown(body) || element.known == Type.Unknown then Expr.Invalid
      else
        val size = Option.when(loop.sources.length == 1 && first.filters.isEmpty && elementOf(through.tpe).isDefined) {
          if arrayOf(through).isDefined then Expr.Size(arrayOf(through).get) else callMethod(through, "_expected", Nil, loop.span)
        }
        val tpe = through.tpe.known match
          case Type.Data(DataType.Channel, _) => Type.Data(DataType.Vector, List(element))
          case kind                           => sameKind(kind, element, loop.span)
        val collected = Expr.FromArray(Expr.Collected(result, element, size, body), tpe)
        if setup.isEmpty then collected else Expr.Block(setup, collected)

  /** A loop over values that can be missing, or over results. It ends with the first one that is `None` or an error. */
  private def overOne(loop: syntax.Expr.For, first: Expr, definition: DataType, args: List[Type], hint: Option[Type], scope: Scope): Expr =
    val isOption = definition eq DataType.Option
    val List(some, other) = definition.cases: @unchecked
    val needed = hint.map(_.known).collect { case Type.Data(`definition`, args) => args.map(_.known) }
    val neededElement = needed.map(_.head).filterNot(_.isInstanceOf[Type.Open])
    val error = needed.map(_.last).filterNot(_.isInstanceOf[Type.Open]).getOrElse(args.last)
    var result: List[Type] = Nil
    if !isOption && !loop.yields then errors.report("a loop without 'yield' would lose the error of a Result. Use 'match'", loop.sources.head.values.span)

    def steps(sources: List[syntax.ForSource], known: Option[Expr], scope: Scope): Expr = sources match
      case Nil if loop.yields =>
        val value = neededElement.fold(infer(loop.body, None, scope))(check(loop.body, _, scope))
        if value.tpe.known == Type.Unit then errors.report("this has no value to collect", loop.body.span)
        result = neededElement.getOrElse(value.tpe) :: (if isOption then Nil else List(error))
        if isUnknown(value) then Expr.Invalid else Expr.Create(some, result, List(Argument(some.parameters.head, value)))
      case Nil => check(loop.body, Type.Unit, scope)
      case source :: others =>
        val value = known.getOrElse(infer(source.values, None, scope))
        val (element, failure) = value.tpe.known match
          case Type.Unknown                  => (Type.Unknown, Type.Unknown)
          case Type.Data(`definition`, args) => (args.head, args.last)
          case found =>
            val advice = found match
              case Type.Data(DataType.Option, _) => ". Convert it with '.toResult(error)'"
              case Type.Data(DataType.Result, _) => ". Convert it with '.toOption'"
              case _                             => ""
            errors.report(s"this loop goes through ${first.tpe.show}, so it can't go through ${found.show} too$advice", source.values.span)
            (Type.Unknown, Type.Unknown)
        val errorsBefore = errors.count
        val (pattern, inner) = patternScope(source.target, element, mutable = false, scope)
        if errors.count == errorsBefore && element.known != Type.Unknown && Coverage.missing(List(pattern), element).isDefined then
          errors.report("this pattern doesn't fit every value", source.target.span)
        for filter <- source.filters.headOption if !isOption do
          errors.report("a loop over results can't have an 'if', because nothing says which error to give", filter.span)
        val guard = source.filters.map(check(_, Type.Bool, inner)).reduceOption(Expr.Both(_, _))
        val rest = steps(others, None, inner)
        if isUnknown(rest) || element.known == Type.Unknown then Expr.Invalid
        else
          val ending =
            if !loop.yields then Branch(Pattern.Anything, None, Expr.UnitValue)
            else if isOption then Branch(Pattern.Anything, None, Expr.Create(other, result, Nil))
            else
              val variable = Variable("error", failure, mutable = false)
              val converted = convert(Expr.Read(variable), error).getOrElse {
                invalid(s"the errors of this loop are ${error.show}, but this one is ${failure.show}. Convert it with '.mapErr(…)'", source.values.span)
              }
              Branch(Pattern.Fits(other, List(Pattern.Bind(variable, Pattern.Anything))), None, Expr.Create(other, result, List(Argument(other.parameters.head, converted))))
          Expr.Match(value, List(Branch(Pattern.Fits(some, List(pattern)), guard, rest), ending))

    steps(loop.sources, Some(first), scope)

  /** The type of a collection like `container` with other elements. */
  private def sameKind(container: Type, element: Type, span: Span): Type =
    val result = Type.Same(container, element)
    checkSame(result, span)
    result

  /** A copy of a generic function can't decide what kind of collection a type parameter leads to. */
  private def checkSame(tpe: Type, span: Span): Unit =
    if !typer.isLibrary then
      typer.whenKnown {
        tpe match
          case Type.Same(container, element) if element.known.isInstanceOf[Type.Param] =>
            container.known match
              case Type.Data(DataType.Map | DataType.MtMap | DataType.SortedMap | DataType.Text, _) | Type.String =>
                errors.report(s"nothing says which collection holds values of the type parameter '${element.show}' from ${container.show}. Use 'toVector' first", span)
              case _ => ()
          case _ => ()
        tpe.known match
          case Type.Data(definition, args) => typer.checkKeys(definition, args, span)
          case _                           => ()
      }

  /** What a `for` goes through. */
  private def values(expr: syntax.Expr, scope: Scope): Expr = range(expr, scope).getOrElse(infer(expr, None, scope))

  /** Still finds the errors inside the arguments of a call that has one itself. */
  private def ignoreArguments(args: List[syntax.Argument], scope: Scope): Expr =
    args.foreach(arg => infer(arg.value, Some(Type.Unknown), scope))
    Expr.Invalid

  /** What the type parameters stand for in one use of a definition. */
  private def typeArguments(name: String, params: List[TypeParam], written: Option[List[Type]], span: Span): List[Type] =
    written match
      case Some(types) if types.length == params.length => types
      case Some(types) =>
        errors.report(s"'$name' takes ${count(params.length, "type argument")}, not ${types.length}", span)
        params.map(_ => Type.Unknown)
      case None => params.map(inference.open(_, span))

  /** Lets the type that the surroundings need decide about type parameters. A
    * type that doesn't fit is reported later, together with where it is needed.
    */
  private def useHint(result: Type, hint: Option[Type]): Unit =
    for needed <- hint if needed.known != Type.Unit && needed.known != Type.Unknown && !inference.same(result, needed) do
      needed.known match
        case Type.Data(definition, _) => Members.as(result, definition).foreach(inference.same(_, needed))
        case _                        => ()

  private def checkAccess(function: Signature, span: Span, scope: Scope): Unit =
    if function.isPrivate && function.owner.exists(owner => !scope.owner.contains(owner)) then
      errors.report(s"'${function.name}' is private", span)

  /** Returns what the function's type parameters stand for in one use, also as a map. */
  private def instantiate(
      function: Signature,
      receiver: Option[Expr],
      written: Option[List[Type]],
      span: Span
  ): (List[Type], Map[TypeParam, Type]) =
    val own = typeArguments(function.name, function.ownTypeParams, written, span)
    // A function inside another one sees the type parameters around it as they are.
    val outer = function.place match
      case Place.Local(outer) => outer.map(Type.Param(_))
      case _                  => Nil
    val typeArgs = outer ++ receiver.fold(Nil)(r => Members.ownerArguments(r.tpe, function)) ++ own
    val replacements = function.typeParams.zip(typeArgs).toMap
    typer.checkRequirements(function.ownTypeParams, own, replacements, span)
    for extension <- extensionOf(function) do typer.checkRequirements(extension.typeParams, typeArgs, replacements, span)
    (typeArgs, replacements)

  private def invoke(
      function: Signature,
      receiver: Option[Expr],
      isExact: Boolean,
      written: Option[List[Type]],
      args: Option[List[syntax.Argument]],
      span: Span,
      hint: Option[Type],
      scope: Scope
  ): Expr =
    checkAccess(function, span, scope)
    val (typeArgs, replacements) = instantiate(function, receiver, written, span)
    useHint(function.result.replace(replacements), hint)
    val paramTypes = function.parameters.map(_.variable.tpe.replace(replacements))
    val typedArgs = args.fold(Nil)(arguments(methodName(function), function.parameters, paramTypes, _, Some(methodName(function)), span, scope))
    if function.isLibrary && !typer.isLibrary then
      checkLibraryCall(function, replacements, span)
      if function.owner.exists(_.origin == SqlCode.path.mkString(".")) then
        val types = receiver.filter(r => SqlCode.isOwn(r.tpe, "Into")).fold(Nil)(r => Members.ownerArguments(r.tpe, function)) ++ typeArgs.takeRight(function.ownTypeParams.length)
        typer.whenKnown(typer.shared.queries ++= SqlCode.queryIn(function, types, typedArgs, span))
      checkPattern(function, args.getOrElse(Nil))
    val call = Expr.Call(function, typeArgs, receiver, typedArgs, isExact)(span)
    if !function.isLibrary || typer.isLibrary then call
    else if receiver.exists(steps.canStep) then steps.called(call)
    else lazily(merged(call))

  // Places in a `Json`

  private val steps = JsonSteps(named, typer.isLibrary)

  /** What stands in the brackets after a `Json`. */
  private def jsonStep(receiver: Expr, index: syntax.Expr, span: Span, scope: Scope): Expr = index match
    case slice: syntax.Expr.Slice =>
      val positions = Variable("positions", Type.Data(DataType.Vector, List(Type.Int)), mutable = false)
      val chosen = this.slice(Expr.Read(positions), slice, span, scope)
      if isUnknown(chosen) then Expr.Invalid else steps.part(receiver, Expr.Lambda(List(positions), chosen))
    case _ =>
      val value = infer(index, None, scope)
      value.tpe.known match
        case Type.Unknown => Expr.Invalid
        case Type.String  => steps.key(receiver, value)
        case Type.Int     => steps.item(receiver, value)
        case other        => invalid(s"the index of a Json is a String or an Int, not ${other.show}", index.span)

  /** A path such as `_.user.tags[0]`. */
  private def jsonPath(expr: syntax.Expr, scope: Scope): Expr =
    val start = Variable("json", types.get("Json").fold(steps.json)(_.self), mutable = false)
    val body = expr match
      case syntax.Expr.ShortLambda(1, body) => Some(infer(body, None, scope.copy(placeholders = List(start))))
      case syntax.Expr.Lambda(List(param), body) =>
        Some(infer(body, None, scope.copy(names = scope.names ++ param.name.map(_ -> Entry.Defined(start)))))
      case _ => None
    if body.exists(isUnknown) then Expr.Invalid
    else body.flatMap(steps.path(_, start)).getOrElse(invalid("a path has only keys, '[...]', 'each' and 'where', as in '_.user.tags[0]'", expr.span))

  /** The variable or field with a `Json` that an assignment changes, for a target such as `json.user.age`. */
  private def jsonRoot(target: syntax.Expr, scope: Scope): Option[syntax.Expr] =
    def isPlain(expr: syntax.Expr): Boolean = expr match
      case syntax.Expr.Name(name)        => !isTypeName(name, scope)
      case syntax.Expr.This()            => true
      case syntax.Expr.Select(target, _) => isPlain(target)
      case _                             => false
    def outer(expr: syntax.Expr): Option[syntax.Expr] = expr match
      case syntax.Expr.Select(inner, _)            => Some(inner)
      case syntax.Expr.Brackets(inner, Some(_), _) => Some(inner)
      case _                                       => None
    if typer.isLibrary || !JsonSteps.isImported(types) then None
    // The shortest one, because all that comes after it are keys.
    else Iterator.unfold(outer(target))(_.map(inner => inner -> outer(inner))).toList.reverse.find(inner => isPlain(inner) && JsonCode.isOwn(infer(inner, None, scope).tpe, "Json"))

  /** `json.user.age = 5` is short for `json = json.set(_.user.age, 5)`. */
  private def assignJson(assign: syntax.Expr.Assign, root: syntax.Expr, scope: Scope): Expr =
    given Span = assign.target.span
    val start = syntax.Expr.Name(hidden)
    def from(expr: syntax.Expr): syntax.Expr = expr match
      case found if found eq root                          => start
      case syntax.Expr.Select(target, name)                => syntax.Expr.Select(from(target), name)(using expr.span)
      case syntax.Expr.Brackets(target, index, typeArgs) => syntax.Expr.Brackets(from(target), index, typeArgs)(using expr.span)
      case other                                           => other
    val path = syntax.Expr.Lambda(List(syntax.LambdaParam(Some(hidden), None)), from(assign.target))
    val value = newValue(assign, assign.target)
    val args = List(path, value).map(value => syntax.Argument(None, value, spread = false)(using value.span))
    this.assign(syntax.Expr.Assign(root, None, syntax.Expr.Call(syntax.Expr.Select(root, "set"), args)(using assign.span))(using assign.span), scope)

  /** `Json("id" -> 1, "tags" -> List("a", "b"))`. The values can have different types. */
  private def jsonObject(call: syntax.Expr.Call, scope: Scope): Expr =
    val pairs = call.args.map {
      case syntax.Argument(None, syntax.Expr.Infix(key, "->", value), false) =>
        val name = check(key, Type.String, scope)
        val typed = infer(value, None, scope)
        for problem <- JsonCode.message(steps.written, typed.tpe) do errors.report(problem, value.span)
        Option.when(!isUnknown(name) && !isUnknown(typed))(name -> typed)
      case arg =>
        errors.report("'Json' takes pairs, as in 'Json(\"id\" -> 1)'. Other values have 'toJsonValue'", arg.span)
        None
    }
    if pairs.exists(_.isEmpty) then Expr.Invalid else steps.objectOf(pairs.flatten)

  /** Makes `getOrElse`, `orElse` and `toResult` evaluate their argument only when they need it. */
  private def lazily(call: Expr): Expr = call match
    case Expr.Call(function, _, Some(receiver), List(Argument(_, other)), _)
        if function.owner.exists(owner => (owner eq DataType.Option) || (owner eq DataType.Result)) && !isUnknown(receiver) =>
      val found = receiver.tpe.known.asInstanceOf[Type.Data].definition.cases.head
      val tpe = call.tpe
      function.name match
        case "getOrElse" =>
          val variable = Variable("value", tpe, mutable = false)
          val fits = Pattern.Fits(found, List(Pattern.Bind(variable, Pattern.Anything)))
          Expr.Match(receiver, List(Branch(fits, None, Expr.Read(variable)), Branch(Pattern.Anything, None, other)))
        case "orElse" =>
          val (setup, read) = named(receiver)
          val choice = Expr.Match(read, List(Branch(Pattern.Fits(found, List(Pattern.Anything)), None, read), Branch(Pattern.Anything, None, other)))
          if setup.isEmpty then choice else Expr.Block(setup, choice)
        case "toResult" =>
          val (variable, List(ok, err)) = (Variable("value", receiver.tpe.known.asInstanceOf[Type.Data].args.head, mutable = false), DataType.Result.cases): @unchecked
          val args = List(variable.tpe, other.tpe)
          Expr.Match(receiver, List(
            Branch(Pattern.Fits(found, List(Pattern.Bind(variable, Pattern.Anything))), None, Expr.Create(ok, args, List(Argument(ok.parameters.head, Expr.Read(variable))))),
            Branch(Pattern.Anything, None, Expr.Create(err, args, List(Argument(err.parameters.head, other))))
          ))
        case _ => call
    case _ => call

  /** Sorts in the opposite order at once, instead of reversing what was sorted.
    * Equal elements are reversed too, which `sorted(reverse = true)` doesn't do.
    */
  private def merged(call: Expr.Call): Expr = call.receiver match
    case Some(sorting: Expr.Call) if call.function.isLibrary && call.function.name == "reversed" && sorting.function.isLibrary =>
      val form = sorting.function.name match
        case "sorted" | "_sortedAs" => Some("_sortedReversed")
        case "_sortedBy"            => Some("_sortedByReversed")
        case _                      => None
      form.fold(call) { name =>
        val function = collectionMethod(name)
        val params = sorting.function.parameters.zip(function.parameters)
        val args = sorting.args.map(arg => arg.copy(parameter = params.find(_._1 eq arg.parameter).get._2))
        Expr.Call(function, sorting.typeArgs, sorting.receiver, args, isExact = false)(sorting.span)
      }
    case _ => call

  /** The name that programs use for a method. */
  private def methodName(function: Signature): String =
    if !function.isLibrary then function.name
    else if function.name.startsWith("_sorted") then "sorted"
    else if function.name == "_joinedBy" then "join"
    else if function.name.startsWith("_parallel") then
      val name = function.name.stripPrefix("_parallel")
      s"${name.head.toLower}${name.tail}"
    else if function.name.startsWith("_queue") then DataType.MtPriorityQueue.name
    else if function.name == "_create" then function.owner.fold(function.name)(_.name)
    else function.name

  private def collectionMethod(name: String): Signature = DataType.Collection.methods(name)

  /** Checks what a method of a collection needs from the elements. */
  private def checkLibraryCall(function: Signature, replacements: Map[TypeParam, Type], span: Span): Unit =
    val sortsBy = function.name.startsWith("_sortedBy") || function.name == "_queueBy"
    val name = methodName(function)
    def wrong(reason: String) = errors.report(s"'$name' doesn't work here, because $reason", span)
    checkSame(function.result match
      case Type.Same(container, element) => Type.Same(container.replace(replacements), element.replace(replacements))
      case other                         => other.replace(replacements)
    , span)
    typer.whenKnown {
      val own = function.ownTypeParams.lastOption.map(replacements)
      val element = function.owner.filter(owner => (owner eq DataType.Collection) || (owner eq DataType.Option)).map(owner => replacements(owner.typeParams.head))
      for tpe <- if sortsBy then own else element if tpe.known != Type.Unknown do
        name match
          case "sorted" | DataType.MtPriorityQueue.name | "min" | "max" | "minOption" | "maxOption" | "toSortedSet" if !isOrdered(tpe) =>
            wrong(s"${tpe.show} doesn't extend Ordered[${tpe.show}]")
          case "sum" if tpe.onlyStores => wrong(s"${tpe.show} only stores numbers. Use 'map(_.to${tpe.calculated.show})' first")
          case "sum" if !tpe.isNumber && !tpe.isExact => wrong(s"${tpe.show} is not a number")
          case "toMap" | "toSortedMap" if !Members.dataOf(tpe).exists(_.definition eq DataType.tuple(2)) => wrong(s"${tpe.show} is not a pair")
          case "distinct"                                                                => typer.checkKey(tpe, span)
          case "contains" | "indexOf" if Members.holdsFunction(tpe)                      => errors.report("functions can't be compared", span)
          case _                                                                         => ()
    }

  /** Checks a pattern for dates and times that is written in the call. */
  private def checkPattern(function: Signature, args: List[syntax.Argument]): Unit =
    for
      owner <- function.owner if owner.origin == "jez.time" && (function.name == "format" || function.name == "parse")
      place = function.parameters.indexWhere(_.name == "pattern") if place >= 0
      argument <- args.find(_.name.contains("pattern")).orElse(args.lift(place).filter(_.name.isEmpty))
    do
      argument.value match
        case text @ syntax.Expr.Text(parts) if parts.nonEmpty && parts.forall(_.isInstanceOf[syntax.TextPiece.Characters]) =>
          val pattern = parts.collect { case syntax.TextPiece.Characters(value) => value }.mkString
          Patterns.problem(pattern, owner.name, reads = function.name == "parse").foreach(errors.report(_, text.span))
        case _ => ()

  /** Whether values of the type have an order. */
  private[typed] def isOrdered(tpe: Type): Boolean = tpe.known match
    case Type.Data(definition, args) if definition.isTuple => args.forall(isOrdered)
    case known                                             => known.isOrdered || extendsOrdered(known)

  private def extendsOrdered(tpe: Type): Boolean =
    Members.as(tpe, DataType.Ordered).exists(data => Members.isSpecial(tpe, data.args.head))

  private def create(
      dataCase: DataCase,
      written: Option[List[Type]],
      args: Option[List[syntax.Argument]],
      span: Span,
      hint: Option[Type],
      scope: Scope
  ): Expr =
    val typeParams = dataCase.definition.typeParams
    val typeArgs = typeArguments(dataCase.name, typeParams, written, span)
    typer.checkRequirements(typeParams, typeArgs, typeParams.zip(typeArgs).toMap, span)
    typer.checkKeys(dataCase.definition, typeArgs, span)
    useHint(Type.Data(dataCase.definition, typeArgs), hint)
    // What is inside a type of the library is hidden here too.
    val isInside = (parameter: Parameter) => dataCase.definition.isLibrary && !typer.isLibrary && parameter.name.startsWith("_")
    val (params, fieldTypes) = dataCase.parameters.zip(dataCase.fieldTypes(typeArgs)).filterNot((parameter, _) => isInside(parameter)).unzip
    val typedArgs = args.fold(Nil)(arguments(dataCase.name, params, fieldTypes, _, Some(dataCase.name), span, scope))
    if dataCase.parameters.exists(parameter => isInside(parameter) && !parameter.hasDefault) then
      errors.report(s"a ${dataCase.name} can't be created like this", span)
    Expr.Create(dataCase, typeArgs, typedArgs, span)

  /** `user.copy(address.city = "Warsaw")`. The values are evaluated in the order in which they are written. */
  private def copyWithPaths(receiver: Expr, args: List[syntax.Argument], scope: Scope): Expr =
    val errorsBefore = errors.count
    val changes = scala.collection.mutable.ListBuffer.empty[(List[String], Expr)]
    val (original, start) = named(receiver)
    val setups = original.to(scala.collection.mutable.ListBuffer)

    /** The type of what the path leads to from a value of type `tpe`. `before` is the path up to that value. */
    def typeAt(tpe: Type, path: List[String], before: List[String], span: Span): Option[Type] = (path, tpe.known) match
      case (Nil, found) => Some(found)
      case (name :: rest, Type.Data(definition, typeArgs)) if definition.isRecord && !definition.isLibrary =>
        val record = definition.cases.head
        record.parameters.indexWhere(_.name == name) match
          case -1 =>
            errors.report(if before.isEmpty then s"'copy' has no parameter '$name'" else s"${tpe.show} has no field '$name'", span)
            None
          case index =>
            val fieldType = record.fieldTypes(typeArgs)(index)
            for notes <- typer.notes do notes.use(record.parameters(index).variable, span, Notes.Position.At(before.length), Some(fieldType))
            typeAt(fieldType, rest, before :+ name, span)
      case (name :: _, found) =>
        if found != Type.Unknown then errors.report(s"'copy' can't change '$name' in '${before.mkString(".")}', because ${found.show} is not a record", span)
        None

    for (arg, position) <- args.zipWithIndex do
      val fields = Members.dataOf(receiver.tpe).get.definition.cases.head.parameters.map(_.name)
      val path = arg.name match
        case Some(name) => name.split('.').toList
        case None if position < fields.length && args.take(position).forall(_.name.isEmpty) => List(fields(position))
        case None =>
          errors.report("an argument without a name can't follow one with a name", arg.span)
          Nil
      if arg.spread then errors.report("only a parameter with '*' takes an argument with '*'", arg.span)
      for (other, _) <- changes.find((other, _) => path.nonEmpty && (other.startsWith(path) || path.startsWith(other))) do
        val (one, two) = (other.mkString("."), path.mkString("."))
        errors.report(if one == two then s"the parameter '$one' is given twice" else s"'$one' and '$two' can't both be given, because one is a part of the other", arg.span)
      val tpe = if path.isEmpty then None else typeAt(receiver.tpe, path, Nil, arg.span)
      val (before, value) = named(check(arg.value, tpe.getOrElse(Type.Unknown), scope))
      setups ++= before
      changes += path -> (if tpe.isEmpty then Expr.Invalid else value)

    def copied(place: Expr, changes: List[(List[String], Expr)]): Expr =
      val Type.Data(definition, typeArgs) = place.tpe.known: @unchecked
      val record = definition.cases.head
      val changed = for
        (parameter, index) <- record.parameters.zipWithIndex
        inside = changes.collect { case (name :: rest, value) if name == parameter.name => rest -> value }
        if inside.nonEmpty
      yield Argument(parameter, inside match
        case List((Nil, value)) => value
        case deeper             => copied(Expr.Field(place, record, index, record.fieldTypes(typeArgs)(index)), deeper)
      )
      Expr.Copy(place, record, changed)
    if errors.count > errorsBefore || changes.exists((_, value) => isUnknown(value)) then Expr.Invalid
    else Expr.Block(setups.toList, copied(start, changes.toList))

  /** Types the arguments of a call. `needsAll` is the name to use when one
    * without a default is missing, or empty if they can all be left out.
    */
  private[typed] def arguments(
      function: String,
      params: List[Parameter],
      paramTypes: List[Type],
      written: List[syntax.Argument],
      needsAll: Option[String],
      span: Span,
      scope: Scope
  ): List[Argument] =
    // In `copy`, a field with `*` gets a whole collection.
    val packs = needsAll.isDefined && params.lastOption.exists(_.kind == ParamKind.Repeated)
    val args = if packs then packed(params, written, span) else written
    var filled = Set.empty[String]
    var named = false
    for notes <- typer.notes do notes.called(Notes.Called(function, params, paramTypes, written.map(arg => (arg.name, arg.span)), span))
    val targets: List[(syntax.Argument, Option[Int])] = args.zipWithIndex.map { (arg, position) =>
      val index = arg.name match
        case _ if arg.spread =>
          errors.report("only a parameter with '*' takes an argument with '*'", arg.span)
          -1
        case Some(name) =>
          named = true
          val index = params.indexWhere(_.name == name)
          if index < 0 then errors.report(s"'$function' has no parameter '$name'", arg.span)
          else for notes <- typer.notes do notes.use(params(index).variable, arg.span, Notes.Position.Path)
          index
        case None if named =>
          errors.report("an argument without a name can't follow one with a name", arg.span)
          -1
        case None if position < params.length => position
        case None =>
          errors.report(s"'$function' takes ${count(params.length, "argument")}, not ${args.length}", arg.span)
          -1
      if index < 0 then arg -> None
      else
        val name = params(index).name
        if filled(name) then errors.report(s"the parameter '$name' is given twice", arg.span)
        filled += name
        val value = if params(index).kind == ParamKind.OnDemand then onDemand(arg.value) else arg.value
        arg.copy(value = value)(using arg.span) -> Some(index)
    }

    def typed(arg: syntax.Argument, index: Int) = Argument(params(index), check(arg.value, paramTypes(index), scope))

    // Written numbers don't decide what a type parameter stands for if anything else does.
    def neededType(index: Int): Type = paramTypes(index).known match
      case Type.Data(_, List(element)) if packs && index == params.length - 1 => element.known
      case tpe                                                                => tpe
    def isNumber(arg: syntax.Argument, index: Int) = isWritten(arg.value) && neededType(index).isInstanceOf[Type.Open]
    // Function values come last, because the other arguments can tell the types of their parameters.
    def waits(arg: syntax.Argument, index: Int) = isNumber(arg, index) || needsTypes(arg.value)
    val early = targets.map {
      case (arg, None) =>
        infer(arg.value, Some(Type.Unknown), scope): Unit
        None
      case (arg, Some(index)) => Option.when(!waits(arg, index))(typed(arg, index))
    }
    val waiting = targets.zip(early).collect { case ((arg, Some(index)), None) if !needsTypes(arg.value) => arg -> index }
    for (_, index) <- waiting do
      val tpe = neededType(index)
      if tpe.isInstanceOf[Type.Open] then
        val numbers = waiting.collect { case (other, otherIndex) if neededType(otherIndex) == tpe => other.value }
        val isDecimal = tpe match
          case open: Type.Open => open.param.requirement.exists(_.definition eq DataType.Decimal)
          case _               => false
        inference.same(tpe, if isDecimal then Type.Double else writtenType(numbers, None)): Unit
    val withNumbers = targets.zip(early).map {
      case ((arg, Some(index)), None) if !needsTypes(arg.value) => Some(typed(arg, index))
      case (_, typed)                                           => typed
    }
    val result = targets.zip(withNumbers).flatMap {
      case ((arg, Some(index)), None) => Some(typed(arg, index))
      case (_, typed)                 => typed
    }

    val missing = params.filter(p => !p.hasDefault && !filled(p.name)).map(p => s"'${p.name}'")
    // With an argument that fits nowhere, the missing one is probably the same mistake.
    for name <- needsAll if missing.nonEmpty && result.length == args.length do
      errors.report(s"this call of '$name' needs a value for ${missing.mkString(" and ")}", span)
    result

  /** Puts the arguments for the last parameter, which has a `*`, into one. */
  private def packed(params: List[Parameter], args: List[syntax.Argument], span: Span): List[syntax.Argument] =
    val last = params.last.name
    def pack(some: List[syntax.Argument], name: Option[String], span: Span) =
      syntax.Argument(name, syntax.Expr.Repeated(some)(using span), spread = false)(using span)
    val (unnamed, others) = args.span(_.name.isEmpty)
    val (single, more) = unnamed.splitAt(params.length - 1)
    val named = others.map(arg => if arg.name.contains(last) then pack(List(arg.copy(name = None)(using arg.span)), arg.name, arg.span) else arg)
    val packedMore = if more.isEmpty then Nil else List(pack(more, None, Span(more.head.span.start, more.last.span.end)))
    val isMissing = more.isEmpty && !others.exists(_.name.contains(last))
    single ++ packedMore ++ named ++ Option.when(isMissing)(pack(Nil, Some(last), span))

  private def print(name: String, endsLine: Boolean, call: syntax.Expr.Call, scope: Scope): Expr =
    call.args match
      case Nil if endsLine                           => Expr.Print(Nil, endsLine)
      case List(syntax.Argument(None, value, false)) => Expr.Print(printed(value, scope), endsLine)
      case _ =>
        errors.report(s"'$name' takes one value", call.span)
        ignoreArguments(call.args, scope)

  private def printed(value: syntax.Expr, scope: Scope): List[PrintPiece] = value match
    case syntax.Expr.Text(pieces) =>
      pieces.flatMap {
        case TextPiece.Characters(text) => List(PrintPiece.Characters(text))
        case TextPiece.Value(inserted)  => printed(inserted, scope)
      }
    case _ =>
      val typed = infer(value, None, scope)
      isPrintable(typed, value.span): Unit
      List(PrintPiece.Value(typed))

  // Operators

  private def prefix(prefix: syntax.Expr.Prefix, hint: Option[Type], scope: Scope): Expr =
    val operator = prefix.operator
    if operator == "!" then Expr.Not(check(prefix.operand, Type.Bool, scope))
    else
      val operand = widened(infer(prefix.operand, hint, scope))
      if isUnknown(operand) then operand
      else if operator == "-" && operand.tpe.isNumber && !operand.tpe.isUnsigned then Expr.Negate(operand)(prefix.span)
      else if operator == "~" && operand.tpe.isWhole then
        Expr.Arithmetic(ArithmeticOp.Xor, operand, Expr.WholeNumber(-1, operand.tpe.known))(prefix.span)
      else if operator == "-" then this.operator(operator, operand, None, prefix.span, scope)
      else wrongOperand(operator, operand.tpe, prefix.span)

  private def wrongOperand(operator: String, tpe: Type, span: Span): Expr =
    invalid(s"'$operator' doesn't work on ${tpe.show}", span)

  private def methodOf(tpe: Type, name: String): Option[Signature] =
    Members.dataOf(tpe).flatMap(Members.method(_, name)).map(_.signature)

  /** The method that a type or an extension defines for an operator, with the value to call it on. */
  private def operatorMethod(name: String, receiver: Expr, span: Span): Option[(Signature, Expr)] =
    methodOf(receiver.tpe, name).map(_ -> receiver).orElse(extended(receiver, name, span))

  /** Calls the method that a type defines for an operator. */
  private def operator(symbol: String, value: Expr, operand: Option[syntax.Expr], span: Span, scope: Scope): Expr =
    operatorMethod(if operand.isEmpty then negation else symbol, value, span) match
      case Some((method, receiver)) =>
        for notes <- typer.notes do notes.use(method, Span(span.start, operand.fold(span.end)(_.span.start)), Notes.Position.Same)
        val args = operand.toList.map(value => syntax.Argument(None, value, spread = false)(using value.span))
        invoke(method, Some(receiver), isExact = false, None, Some(args), span, None, scope)
      case None =>
        for value <- operand do infer(value, Some(Type.Unknown), scope)
        if isUnknown(value) then Expr.Invalid else wrongOperand(symbol, value.tpe, span)

  private def infix(infix: syntax.Expr.Infix, hint: Option[Type], scope: Scope): Expr =
    val syntax.Expr.Infix(left, symbol, right) = infix
    if symbol == "&&" then Expr.Both(check(left, Type.Bool, scope), check(right, Type.Bool, scope))
    else if symbol == "||" then Expr.Either(check(left, Type.Bool, scope), check(right, Type.Bool, scope))
    else if arithmetic.contains(symbol) then
      val op = arithmetic(symbol)
      if op.isShift then arithmeticOn(op, infix, widened(infer(left, hint, scope)), widened(infer(right, None, scope)))
      else
        operands(symbol, left, right, hint, scope, widens = true) match
          case Left(data) if data.tpe.isExact => onExact(symbol, data, infer(right, Some(Type.exact), scope), infix.span)
          case Right((leftValue, rightValue)) if leftValue.tpe.isExact || rightValue.tpe.isExact => onExact(symbol, leftValue, rightValue, infix.span)
          case Left(data)                     => operator(symbol, data, Some(right), infix.span, scope)
          case Right((leftValue, rightValue)) if op == ArithmeticOp.Add && List(leftValue, rightValue).exists(_.tpe.known == Type.String) =>
            joined(leftValue, rightValue, infix.span)
          case Right((leftValue, rightValue)) => arithmeticOn(op, infix, leftValue, rightValue)
    else if comparisons.contains(symbol) then
      val op = comparisons(symbol)
      if op == CompareOp.Equal || op == CompareOp.NotEqual then
        val List(leftValue, rightValue) = equalOperands(left, right, scope): @unchecked
        if isUnknown(leftValue) || isUnknown(rightValue) then Expr.Invalid
        else if leftValue.tpe.isExact || rightValue.tpe.isExact then onExact(symbol, leftValue, rightValue, infix.span)
        else if leftValue.tpe.known == Type.Unit then wrongOperand(symbol, Type.Unit, infix.span)
        else if Members.holdsFunction(leftValue.tpe) then invalid("functions can't be compared", infix.span)
        else
          convert(rightValue, leftValue.tpe).map(Expr.Compare(op, leftValue, _))
            .orElse(convert(leftValue, rightValue.tpe).map(Expr.Compare(op, _, rightValue)))
            .getOrElse(differentOperands(symbol, leftValue.tpe, rightValue.tpe, infix.span))
      else
        operands(symbol, left, right, None, scope) match
          case Left(data) if data.tpe.isExact => onExact(symbol, data, infer(right, Some(Type.exact), scope), infix.span)
          case Right((leftValue, rightValue)) if leftValue.tpe.isExact || rightValue.tpe.isExact => onExact(symbol, leftValue, rightValue, infix.span)
          case Left(data) if methodOf(data.tpe, symbol).isEmpty && extendsOrdered(data.tpe) => Expr.Compare(op, data, check(right, data.tpe, scope))
          case Left(data) => operator(symbol, data, Some(right), infix.span, scope)
          case Right((leftValue, rightValue)) =>
            wrongOperands(symbol, leftValue, rightValue, _.isOrdered, sameTypes = true, infix.span)
              .getOrElse(Expr.Compare(op, leftValue, rightValue))
    else if symbol == "::" then prepended(left, right, hint, scope)
    else if symbol == "->" then tuple(List(left, right), infix.span, hint, scope)
    else if symbol == "to" || symbol == "until" || symbol == "by" then
      range(infix, scope) match
        case Some(range: Expr.MakeRange) if range.start.tpe.known == Type.Long =>
          val made = Library.standard.function("_longRange")
          val args = List(range.start, range.end, Expr.Bool(range.includesEnd), range.step.getOrElse(Expr.WholeNumber(1, Type.Long)))
          Expr.Call(made, Nil, None, made.parameters.zip(args).map(Argument(_, _)), isExact = false)(infix.span)
        case Some(range)                                                      => range
        case None                                                             => infixMethod(infix, scope)
    else infixMethod(infix, scope)

  /** `value between low and high`. All three are evaluated once, from left to right. */
  private def between(between: syntax.Expr.Between, scope: Scope): Expr =
    val syntax.Expr.Between(value, low, high) = between
    val found = together(List(value, low.value, high.value).map(_ -> scope), None)
    val parts = if found.exists(_.tpe.isExact) then found.map(toExact(_, between.span)) else found
    val tpe = parts.head.tpe
    if parts.exists(isUnknown) then Expr.Invalid
    else
      parts.find(part => !part.tpe.isNumeric && !part.tpe.isExact).map(wrong => wrongOperand("between", wrong.tpe, between.span))
        .orElse(parts.find(_.tpe.known != tpe.known).map(other => differentOperands("between", tpe, other.tpe, between.span)))
        .getOrElse {
          val (setups, reads) = parts.map(named).unzip
          val List(found, lowest, highest) = reads: @unchecked
          val isAbove = Expr.Compare(if low.isIncluded then CompareOp.GreaterOrEqual else CompareOp.Greater, found, lowest)
          val isBelow = Expr.Compare(if high.isIncluded then CompareOp.LessOrEqual else CompareOp.Less, found, highest)
          Expr.Block(setups.flatten, Expr.Both(isAbove, isBelow))
        }

  /** `head :: tail`. */
  private def prepended(head: syntax.Expr, tail: syntax.Expr, hint: Option[Type], scope: Scope): Expr =
    val element = hint.map(_.known) match
      case Some(Type.Data(DataType.List, List(needed))) if !needed.known.isInstanceOf[Type.Open] => Some(needed)
      case _                                                                                    => None
    val rest = infer(tail, element.map(tpe => Type.Data(DataType.List, List(tpe))), scope)
    rest.tpe.known match
      case Type.Data(DataType.List, List(found)) =>
        val first = found.known match
          case open: Type.Open =>
            val value = infer(head, element, scope)
            inference.same(open, value.tpe): Unit
            value
          case known => check(head, known, scope)
        if first.tpe.known == Type.Unit then errors.report("this has no value", head.span)
        val cons = DataType.List.findCase("_Cons").get
        if isUnknown(first) then Expr.Invalid else Expr.Create(cons, List(found), cons.parameters.zip(List(first, rest)).map(Argument(_, _)))
      case Type.Unknown =>
        infer(head, Some(Type.Unknown), scope): Unit
        Expr.Invalid
      case other => invalid(s"'::' needs a List on its right side, but this is ${other.show}", tail.span)

  private def joined(left: Expr, right: Expr, span: Span): Expr =
    if isUnknown(left) || isUnknown(right) then Expr.Invalid
    else if left.tpe.known == right.tpe.known then Expr.Join(left, right)
    else
      invalid(
        s"'+' joins a String only with another String, but has ${left.tpe.show} and ${right.tpe.show}. Write the value inside the string, as in \"Total: $$n\"",
        span
      )

  private def infixMethod(infix: syntax.Expr.Infix, scope: Scope): Expr =
    val receiver = infer(infix.left, None, scope)
    val method = operatorMethod(infix.operator, receiver, infix.span).map(_._1)
    for found <- method if !found.isInfix do
      errors.report(s"'${infix.operator}' needs a dot and parentheses, because it is not marked 'infix'", infix.span)
    if method.isDefined then operator(infix.operator, receiver, Some(infix.right), infix.span, scope)
    else
      infer(infix.right, Some(Type.Unknown), scope): Unit
      if isUnknown(receiver) then Expr.Invalid
      else invalid(s"${receiver.tpe.show} has no member '${infix.operator}'", infix.span)

  /** Types both sides, or only the left one if it is data or has an extension for the operator, whose methods decide about the right side.
    * With `widens`, a type that only stores numbers becomes the one that it calculates as.
    */
  private def operands(symbol: String, left: syntax.Expr, right: syntax.Expr, hint: Option[Type], scope: Scope, widens: Boolean = false): Either[Expr, (Expr, Expr)] =
    def both(values: List[Expr]) = Right((widened(values.head, widens), widened(values.last, widens)))
    if isWritten(left) then both(together(List(left -> scope, right -> scope), hint, widens))
    else
      val leftValue = widened(infer(left, hint.filter(_.isNumber), scope), widens)
      if Members.dataOf(leftValue.tpe).isDefined || !isBuiltIn(symbol, leftValue.tpe) && hasExtension(leftValue.tpe, symbol) then Left(leftValue)
      else Right((leftValue, widened(infer(right, Some(leftValue.tpe), scope), widens)))

  private def equalOperands(left: syntax.Expr, right: syntax.Expr, scope: Scope): List[Expr] =
    if isWritten(left) then together(List(left -> scope, right -> scope), None)
    else
      val leftValue = infer(left, None, scope)
      List(leftValue, infer(right, Some(leftValue.tpe), scope))

  private def arithmeticOn(op: ArithmeticOp, infix: syntax.Expr.Infix, left: Expr, right: Expr): Expr =
    wrongOperands(infix.operator, left, right, if op.isOnBits then _.isWhole else _.isNumber, sameTypes = !op.isShift, infix.span)
      .getOrElse(Expr.Arithmetic(op, left, right)(infix.span))

  /** Returns the replacement for an operator whose operands are wrong. */
  private def wrongOperands(
      operator: String,
      left: Expr,
      right: Expr,
      accepts: Type => Boolean,
      sameTypes: Boolean,
      span: Span
  ): Option[Expr] =
    if isUnknown(left) || isUnknown(right) then Some(Expr.Invalid)
    else
      List(left.tpe, right.tpe).find(!accepts(_)) match
        case Some(wrong) => Some(wrongOperand(operator, wrong, span))
        case None if sameTypes && left.tpe.known != right.tpe.known =>
          Some(differentOperands(operator, left.tpe, right.tpe, span))
        case None => None

  private def differentOperands(operator: String, left: Type, right: Type, span: Span): Expr =
    def common = List(left, right).map(_.calculated) match
      case types if types.forall(_.isWhole) => List(Type.ULong, Type.Long).find(types.contains).getOrElse(Type.Int)
      case _                                => Type.Double
    val advice =
      if List(left, right).exists(_.isExact) && List(left, right).exists(_.isDecimal) then s". Convert the ${if left.isExact then right.show else left.show} with '.toDecimal'"
      else if left.isNumeric && right.isNumeric then s". Convert one of them, for example with '.to${common.show}'" else ""
    invalid(s"'$operator' needs the same type on both sides, but has ${left.show} and ${right.show}$advice", span)

  // Matching

  /** `typeBodies` gets the body of each case with the scope that its pattern
    * gives, and returns them typed, or an empty list after an error.
    */
  private def matching(value: syntax.Expr, cases: List[syntax.MatchCase], span: Span, scope: Scope)(
      typeBodies: List[(syntax.Expr, Scope)] => List[Expr]
  ): Expr =
    val matched = infer(value, None, scope)
    val errorsBefore = errors.count
    val typedCases = cases.map { one =>
      val (pattern, inner) = patternScope(one.pattern, matched.tpe, mutable = false, scope)
      pattern match
        case Pattern.Fits(_, List(Pattern.Bind(variable, _))) => datasets.keepNames(matched, Expr.Read(variable)): Unit
        case _                                                => ()
      (pattern, one.condition.map(check(_, Type.Bool, inner)), one.body -> inner)
    }
    if errors.count == errorsBefore && !isUnknown(matched) then checkCoverage(typedCases.map(c => (c._1, c._2.isDefined)), cases, matched.tpe, span)
    val bodies = typeBodies(typedCases.map(_._3))
    if bodies.isEmpty || isUnknown(matched) then Expr.Invalid
    else Expr.Match(matched, typedCases.zip(bodies).map { case ((pattern, guard, _), body) => Branch(pattern, guard, body) })

  private def checkCoverage(patterns: List[(Pattern, Boolean)], cases: List[syntax.MatchCase], tpe: Type, span: Span): Unit =
    var earlier = List.empty[Pattern]
    for ((pattern, hasGuard), one) <- patterns.zip(cases) do
      if !Coverage.isReachable(pattern, earlier, tpe) then
        errors.report("this case can never be reached, because the ones above it cover everything it does", one.pattern.span)
      if !hasGuard then earlier :+= pattern
    for example <- Coverage.missing(earlier, tpe) do
      for notes <- typer.notes do
        val all = tpe.known match
          case Type.Data(definition, _) if definition.isEnum =>
            definition.cases.filter { one =>
              val others = definition.cases.filter(_ ne one).map(other => Pattern.Fits(other, other.parameters.map(_ => Pattern.Anything)))
              Coverage.missing(earlier ++ others, tpe).isDefined
            }.map(one => if one.name == "_Cons" then "head :: tail" else one.name + one.params.fold("")(_.map(_.name).mkString("(", ", ", ")")))
          case _ => List(example)
        notes.missingCases += Notes.Missing(span, all)
      val advice = if example == "_" then "doesn't cover every value. Add a 'case _'" else s"has no case for $example"
      errors.report(s"this 'match' $advice", span)

  /** Types a pattern, and adds the names in it to the scope. */
  private def patternScope(pattern: syntax.Pattern, tpe: Type, mutable: Boolean, scope: Scope): (Pattern, Scope) =
    var names = Map.empty[String, Entry]

    def bind(name: String, tpe: Type, span: Span): Variable =
      if names.contains(name) then errors.report(s"'$name' is defined twice in this pattern", span)
      val variable = Variable(name, tpe, mutable)
      for notes <- typer.notes do
        notes.defineLocal(variable, name, span)
        if notes.isMarked(name) then notes.offer(completions.patterns(tpe))
      names += name -> (if tpe.known == Type.Unknown then Entry.Broken else Entry.Defined(variable))
      variable

    def typed(pattern: syntax.Pattern, tpe: Type): Pattern = pattern match
      case syntax.Pattern.Wildcard()  => Pattern.Anything
      case syntax.Pattern.Bind(name)  => Pattern.Bind(bind(name, tpe, pattern.span), Pattern.Anything)
      case syntax.Pattern.Alias(name, inner) =>
        val variable = bind(name, tpe, pattern.span)
        Pattern.Bind(variable, typed(inner, tpe))
      case syntax.Pattern.Literal(value: (syntax.Expr.WholeNumber | syntax.Expr.DecimalNumber | syntax.Expr.Bool | syntax.Expr.Character)) =>
        written(value, tpe)
      case syntax.Pattern.Literal(value @ syntax.Expr.Text(Nil | List(TextPiece.Characters(_)))) => written(value, tpe)
      case syntax.Pattern.Either(options) =>
        val before = names
        val result = Pattern.OneOf(options.map(typed(_, tpe)))
        if names != before then errors.report("a pattern with '|' can't give names to values", pattern.span)
        result
      case syntax.Pattern.Reference(path)         => fitting(path, None, tpe, pattern.span)
      case syntax.Pattern.Constructor(path, args) => fitting(path, Some(args), tpe, pattern.span)
      case syntax.Pattern.Typed(name, written) =>
        val found = typer.typeOf(written, scope.typeNames)
        behind(found, tpe, written.span) { inner =>
          name.fold(Pattern.Anything)(name => Pattern.Bind(bind(name, inner, pattern.span), Pattern.Anything))
        }
      case syntax.Pattern.Literal(_: syntax.Expr.UnitValue) =>
        fits(Type.Unit, tpe, pattern.span)
        Pattern.Anything
      case syntax.Pattern.Tuple(elements) if elements.length <= DataType.largestTuple =>
        fittingCase(DataType.tuple(elements.length).cases.head, elements, tpe, pattern.span)
      case _: syntax.Pattern.Tuple   => wrong(s"a tuple can't have more than ${DataType.largestTuple} values", pattern.span)
      case syntax.Pattern.Literal(_) => wrong("a pattern can only be a written value. Compare others after 'if', as in 'case x if x == y'", pattern.span)
      case syntax.Pattern.Cons(head, tail)                                           => fittingCase(DataType.List.findCase("_Cons").get, List(head, tail), tpe, pattern.span)
      case _: syntax.Pattern.Rest => wrong("only the pattern of a List, a Vector, an MtVector or an Array can take the remaining elements", pattern.span)

    def written(value: syntax.Expr, tpe: Type): Pattern =
      val typed = infer(value, Some(tpe), scope)
      fits(typed.tpe, tpe, value.span)
      Pattern.Is(typed)

    def wrong(problem: String, span: Span): Pattern =
      errors.report(problem, span)
      Pattern.Anything

    /** A pattern such as `List(a, rest*)`. */
    def items(definition: DataType, args: List[syntax.Pattern], tpe: Type, span: Span): Pattern =
      val element = inference.open(definition.typeParams.head, span)
      behind(Type.Data(definition, List(element)), tpe, span) { inner =>
        val (last, elements) = args.partition(_.isInstanceOf[syntax.Pattern.Rest])
        def rest(tpe: Type) = last.headOption.map {
          case syntax.Pattern.Rest(Some(name)) => Pattern.Bind(bind(name, tpe, last.head.span), Pattern.Anything)
          case _                               => Pattern.Anything
        }
        val found = elements.map(typed(_, element))
        definition match
          case DataType.List =>
            val List(cons, nil) = List("_Cons", "Nil").map(DataType.List.findCase(_).get)
            val ending = rest(inner).getOrElse(Pattern.Fits(nil, Nil))
            found.foldRight(ending)((one, tail) => Pattern.Fits(cons, List(one, tail)))
          case DataType.Vector if found.isEmpty && last.nonEmpty => rest(inner).get
          case DataType.Array => Pattern.Items(found, rest(inner), inner)
          case _              => Pattern.Items(found, rest(Type.Data(DataType.Vector, List(element))), inner)
      }

    /** A pattern for a case that the syntax itself names. */
    def fittingCase(dataCase: DataCase, args: List[syntax.Pattern], tpe: Type, span: Span): Pattern =
      val typeArgs = dataCase.definition.typeParams.map(inference.open(_, span))
      behind(Type.Data(dataCase.definition, typeArgs), tpe, span) { _ =>
        Pattern.Fits(dataCase, args.zip(dataCase.fieldTypes(typeArgs)).map(typed(_, _)))
      }

    def fitting(path: List[String], args: Option[List[syntax.Pattern]], tpe: Type, span: Span): Pattern =
      val collection = path match
        case List(name) if caseOf(tpe, name).isEmpty => types.get(name).filter(Set(DataType.List, DataType.Vector, DataType.MtVector, DataType.Array))
        case _          => None
      if collection.isDefined && args.isDefined then items(collection.get, args.get, tpe, span)
      else findCase(path, tpe, span, scope) match
        case None =>
          for arg <- args.getOrElse(Nil) do typed(arg, Type.Unknown)
          Pattern.Anything
        case Some(dataCase) =>
          val typeArgs = dataCase.definition.typeParams.map(inference.open(_, span))
          val name = path.mkString(".")
          (dataCase.params, args) match
            case (Some(_), None) => errors.report(s"'$name' has fields, so its pattern needs parentheses", span)
            case (None, Some(_)) => errors.report(s"'$name' has no fields, so its pattern has no parentheses", span)
            case (Some(params), Some(args)) if params.length != args.length =>
              errors.report(s"'$name' has ${count(params.length, "field")}, but this pattern has ${args.length}", span)
            case _ => ()
          val fieldTypes = dataCase.fieldTypes(typeArgs)
          behind(Type.Data(dataCase.definition, typeArgs), tpe, span) { _ =>
            Pattern.Fits(dataCase, args.getOrElse(Nil).zipWithIndex.map((arg, i) => typed(arg, fieldTypes.lift(i).getOrElse(Type.Unknown))))
          }

    /** Makes a pattern for a value of the type `found`. If the matched value is a trait, `found` can be a type that extends it. */
    def behind(found: Type, needed: Type, span: Span)(pattern: Type => Pattern): Pattern =
      (found.known, needed.known) match
        case (inner: Type.Data, outer: Type.Data) if outer.definition.isTrait && (inner.definition ne outer.definition) =>
          val extended = Members.as(inner, outer.definition)
          extended.foreach(inference.same(_, outer))
          // Any type can extend two traits.
          if extended.isEmpty && !inner.definition.isTrait then fits(found, needed, span)
          Pattern.HasType(outer, inner, pattern(inner))
        case (inner, outer: Type.Data) if outer.definition.isTrait && !inner.isInstanceOf[Type.Data] && Members.as(inner, outer.definition).isDefined =>
          Pattern.HasType(outer, inner, pattern(inner))
        case _ =>
          fits(found, needed, span)
          pattern(needed)

    def fits(found: Type, needed: Type, span: Span): Unit =
      if !inference.same(found, needed) then
        errors.report(s"this pattern fits ${found.show}, but the value is ${needed.show}", span)

    val result = typed(pattern, tpe)
    (result, scope.copy(names = scope.names ++ names))

  /** The case that a pattern names. If the value is an enum, its cases need no other name. */
  private def findCase(written: List[String], matched: Type, span: Span, scope: Scope): Option[DataCase] =
    val name = written.mkString(".")
    // `Config.Item` and `orders.Color.Red` name a type with several parts.
    val path = written match
      case List(single) if caseOf(matched, single).isEmpty && !types.contains(single) => typer.memberOf(single).fold(written)(List(_, _))
      case _ if written.length > 1 && typer.isJoined(name)                    => List(name)
      case _ if written.length > 2 && typer.isJoined(written.init.mkString(".")) => List(written.init.mkString("."), written.last)
      case _                                                                  => written
    for notes <- typer.notes if notes.isMarked(name) do notes.offer(completions.patterns(matched))
    val found = path match
      case List(single) =>
        val own = scope.owner.filter(_.isEnum).flatMap(_.findCase(single))
        caseOf(matched, single).orElse(own).orElse(types.get(single).filter(data => data.isRecord && !hidesContent(data)).map(_.cases.head))
      case List(typeName, caseName) => types.get(typeName).filter(_.isEnum).flatMap(_.findCase(caseName))
      case _                        => None
    if found.isEmpty then
      (matched.known, path) match
        case (_, List(single)) if types.get(single).exists(data => data.isLibrary && !data.isImported) =>
          errors.report(s"'$single' can't be taken apart by a pattern", span)
        case (_, List(single)) if types.get(single).exists(data => data.isClass || data.isTrait) =>
          errors.report(s"'$single' can't be taken apart, because it isn't a record or a case. Write 'case x: $single'", span)
        case (_, List(single)) if types.get(single).exists(data => data.isImported && data.isRecord) =>
          errors.report(s"'$single' can't be taken apart, because its content is hidden", span)
        case (Type.Data(definition, _), List(single)) if definition.isEnum =>
          errors.report(s"'${definition.name}' has no case '$single'", span)
        case (_, List(single)) => undefined(single, Some(matched), span): Unit
        case _                                => typer.undefined(if typer.isPackage(written.head) then name else path.head, s"'$name' is not defined", span)
    for notes <- typer.notes; found <- found do
      notes.use(found.defined, span, Notes.Position.Path)
      if written.length > 1 && found.definition.isEnum then notes.use(found.definition, Span(span.start, span.start + written.init.mkString(".").length), Notes.Position.Path)
    found

  // Blocks and variables

  private def assign(assign: syntax.Expr.Assign, scope: Scope): Expr = jsonRoot(assign.target, scope).fold(assignPlace(assign, scope))(assignJson(assign, _, scope))

  private def assignPlace(assign: syntax.Expr.Assign, scope: Scope): Expr = assign.target match
    case target @ syntax.Expr.Name(name) if scope.names.contains(name) =>
      variable(name, target.span, scope.names(name)) match
        case None => wrongTarget(assign, scope)
        case Some(variable) =>
          for notes <- typer.notes do notes.use(variable, target.span, Notes.Position.Last, Some(variable.tpe))
          if !variable.mutable then errors.report(s"'$name' can't be changed. Only an 'mt' can", target.span)
          else if scope.outside(variable) then
            errors.report(s"a function can't change '$name', because it is defined outside it", target.span)
          Expr.Assign(variable, check(newValue(assign, target), variable.tpe, scope))
    case target @ syntax.Expr.Name(name) =>
      meaning(target, None, scope) match
        case Meaning.Value(value) => assignField(assign, target, value, scope)
        case Meaning.Create(_) =>
          errors.report(s"'$name' is a type, so it can't be assigned to", target.span)
          wrongTarget(assign, scope)
        case _ =>
          errors.report(s"'$name' is a function, so it can't be assigned to", target.span)
          wrongTarget(assign, scope)
    case target @ syntax.Expr.Select(owner, name) if !isType(owner, scope) =>
      reusing(List(owner), scope) { case (List(owner), inner) =>
        val again = syntax.Expr.Select(owner, name)(using target.span)
        assignField(assign, again, infer(again, None, inner), inner)
      }
    case target @ syntax.Expr.Brackets(_, Some(_: syntax.Expr.Slice), _) =>
      errors.report("a slice can't be assigned to", target.span)
      wrongTarget(assign, scope)
    case target @ syntax.Expr.Brackets(owner, Some(index), _) =>
      reusing(List(owner, index), scope) { case (List(owner, index), inner) =>
        val again = syntax.Expr.Brackets(owner, Some(index), None)(using target.span)
        val receiver = infer(owner, None, inner)
        def method = operatorMethod("[]=", receiver, assign.span)
        (if isBuiltIn("[]=", receiver.tpe) then None else method) match
          case None if changeableArray(receiver).isDefined =>
            val element = elementOf(receiver.tpe).get
            Expr.ChangeElement(changeableArray(receiver).get, check(index, Type.Int, inner), check(newValue(assign, again), element, inner))(target.span)
          case None if receiver.tpe.known == Type.String =>
            errors.report("the characters of a String can't be changed", target.span)
            wrongTarget(assign, inner)
          case Some(_) if assign.operator.isDefined && isMtMap(receiver.tpe) =>
            val Type.Data(_, List(keyType, valueType)) = receiver.tpe.known: @unchecked
            val key = check(index, keyType, inner)
            if isUnknown(key) then wrongTarget(assign, inner)
            else
              // One search is enough for reading the value and writing the new one.
              val (findsPlace, place) = named(callMethod(receiver, "_indexOf", List(key), target.span))
              val (reads, old) = named(callMethod(receiver, "_valueAt", List(place), target.span))
              val Expr.Read(variable) = old: @unchecked
              val name = s"${hidden}old"
              val changed = check(newValue(assign, syntax.Expr.Name(name)(using target.span)), valueType, inner.copy(names = inner.names + (name -> Entry.Defined(variable))))
              if isUnknown(changed) then Expr.Invalid
              else Expr.Block(findsPlace ++ reads, callMethod(receiver, "_putBack", List(place, key, changed), assign.span))
          case Some((method, target)) =>
            val args = List(index, newValue(assign, again)).map(value => syntax.Argument(None, value, spread = false)(using value.span))
            invoke(method, Some(target), isExact = false, None, Some(args), assign.span, None, inner)
          case None =>
            if !isUnknown(receiver) then errors.report(s"'[]=' doesn't work on ${receiver.tpe.show}", target.span)
            wrongTarget(assign, inner)
      }
    case target =>
      if !isUnknown(infer(target, None, scope)) then errors.report("this can't be assigned to", target.span)
      wrongTarget(assign, scope)

  private def isMtMap(tpe: Type): Boolean = tpe.known match
    case Type.Data(DataType.MtMap, _) => true
    case _                            => false

  private def changeableArray(value: Expr): Option[Expr] = value.tpe.known match
    case Type.Data(DataType.Array | DataType.MtVector, _) => arrayOf(value)
    case _                                                => None

  /** Still finds the errors in the new value. */
  private def wrongTarget(assign: syntax.Expr.Assign, scope: Scope): Expr =
    infer(assign.value, Some(Type.Unknown), scope): Unit
    Expr.Invalid

  /** What an assignment writes. For `target += value`, that is `target + value`. */
  private def newValue(assign: syntax.Expr.Assign, target: syntax.Expr): syntax.Expr =
    assign.operator.fold(assign.value)(syntax.Expr.Infix(target, _, assign.value)(using assign.span))

  private def isType(expr: syntax.Expr, scope: Scope): Boolean = expr match
    case syntax.Expr.Name(name) => isTypeName(name, scope)
    case _                      => false

  /** Evaluates parts of a target once, and lets `use` name them as often as it needs. */
  private def reusing(parts: List[syntax.Expr], scope: Scope)(use: PartialFunction[(List[syntax.Expr], Scope), Expr]): Expr =
    val setup = List.newBuilder[Statement]
    var names = scope.names
    val again = parts.zipWithIndex.map { (part, index) =>
      if isWritten(part) then part
      else
        val value = infer(part, None, scope)
        val (statements, read) = named(value)
        setup ++= statements
        val name = s"$hidden$index"
        names += name -> (read match
          case Expr.Read(variable) if !isUnknown(value) => Entry.Defined(variable)
          case _                                        => Entry.Broken
        )
        syntax.Expr.Name(name)(using part.span)
    }
    val result = use((again, scope.copy(names = names)))
    val statements = setup.result()
    if statements.isEmpty || isUnknown(result) then result else Expr.Block(statements, result)

  private def assignField(assign: syntax.Expr.Assign, target: syntax.Expr, field: Expr, scope: Scope): Expr = field match
    case Expr.ReadObject(owner, field, tpe) =>
      if !field.mutable then errors.report(s"'${field.name}' can't be changed. Only an 'mt' can", target.span)
      Expr.ChangeObject(owner, field, check(newValue(assign, target), tpe, scope))
    case Expr.Field(_, dataCase, index, _) =>
      val name = dataCase.parameters(index).name
      errors.report(s"'$name' can't be changed, because it is a field of a record. Use 'copy'", target.span)
      wrongTarget(assign, scope)
    case Expr.ReadValue(value, _) =>
      errors.report(s"'${value.name}' can't be changed, because it is defined outside a function", target.span)
      wrongTarget(assign, scope)
    case other =>
      if !isUnknown(other) then errors.report("this can't be assigned to", target.span)
      wrongTarget(assign, scope)

  // Classes

  /** Types the body of a class or a record. Until every field has a value, code can use the
    * parameters and the fields above it, but not the object itself.
    */
  def construct(data: DataType, code: List[syntax.Statement], scope: Scope): Unit =
    val constructor = Constructor()
    data.constructor = Some(constructor)
    val self = Variable("this", data.self, mutable = false)
    constructor.self = Some(self)
    val before = List.newBuilder[Statement]
    val after = List.newBuilder[Statement]
    val params = data.cases.head.parameters
    val (paramFields, valueFields) = data.fields.splitAt(if data.isClass then params.length else 0)
    var names = valueFields.map(_.name -> Entry.Later).toMap[String, Entry]
    if data.isRecord then names ++= params.map(param => param.name -> (if param.variable.tpe.known == Type.Unknown then Entry.Broken else Entry.Defined(param.variable)))
    var changeable = Set.empty[Variable]
    def add(field: ObjectField, variable: Variable): Unit =
      constructor.values += field -> variable
      if variable.mutable then changeable += variable
      names += field.name -> (if variable.tpe.known == Type.Unknown then Entry.Broken else Entry.Defined(variable))
    for (field, param) <- paramFields.zip(params) do
      if field.mutable then
        val variable = Variable(field.name, param.variable.tpe, mutable = true)
        for notes <- typer.notes do notes.defineLike(variable, field)
        before += Statement.Define(variable, Expr.Read(param.variable))
        add(field, variable)
      else add(field, param.variable)

    def early = scope.copy(names = names, unfinished = Some(changeable))
    val lastValue = code.lastIndexWhere(_.isInstanceOf[Definition.Value])
    for statement <- code.take(lastValue + 1) do
      statement match
        case definition @ Definition.Value(_, isMutable, syntax.Pattern.Bind(name), written, value) =>
          val field = data.fields.find(f => f.name == name && !constructor.values.contains(f))
          val declared = written.map(typer.typeOf(_, scope.typeNames))
          val typed = inference.completing(define(value, declared, early))
          for found <- field do
            val tpe = declared.getOrElse(typed.tpe)
            if found.tpe.isEmpty then found.tpe = Some(tpe)
            if found.isWeak then checkWeak(tpe, definition.span)
            val variable = Variable(name, tpe, isMutable)
            for notes <- typer.notes do notes.defineLike(variable, found)
            before += Statement.Define(variable, typed)
            add(found, variable)
        case Definition.Value(_, isMutable, target, written, value) =>
          val declared = written.map(typer.typeOf(_, scope.typeNames))
          val typed = inference.completing(define(value, declared, early))
          val (pattern, inner) = apart(target, typed, declared.getOrElse(typed.tpe), isMutable, early)
          pattern.foreach(before += Statement.TakeApart(_, typed))
          for name <- target.names; field <- data.fields.find(f => f.name == name && !constructor.values.contains(f)) do
            inner.names.get(name) match
              case Some(Entry.Defined(variable)) =>
                field.tpe = Some(variable.tpe)
                add(field, variable)
              case _ =>
                field.tpe = Some(Type.Unknown)
                names += name -> Entry.Broken
        case expr: syntax.Expr => before += Statement.Run(inference.completing(infer(expr, None, early)))
        case other             => errors.notYet(describe(other), other.span)
    // From here on, a changeable field is the one of the object.
    val fixed = names.filter {
      case (_, Entry.Defined(variable)) => !variable.mutable
      case _                            => false
    }
    val late = scope.copy(names = fixed, self = Some(self))
    for case expr: syntax.Expr <- code.drop(lastValue + 1) do
      after += Statement.Run(inference.completing(infer(expr, None, late)))
    constructor.before = before.result()
    constructor.after = after.result()

  /** Only an object of a class is the same one everywhere, so nothing else can be gone. */
  private def checkWeak(tpe: Type, span: Span): Unit = tpe.known match
    case Type.Unknown => ()
    case Type.Data(DataType.Option, List(value)) =>
      value.known match
        case Type.Unknown => ()
        case Type.Data(definition, _) if definition.isClass && !definition.isLibrary => ()
        case Type.Data(definition, _) if definition.isTrait => () // whether only classes are behind it shows once everything is known
        case other => errors.report(s"a 'weak' field needs an object of a class, but ${other.show} isn't one", span)
    case other => errors.report(s"a 'weak' field needs an optional type, because the object can be gone. Use ${other.show}+", span)

  /** `last` types the final expression. `needed` is the type to give when there is none. */
  private def block(statements: List[syntax.Statement], outer: Scope)(
      last: (syntax.Expr, Scope) => Expr,
      needed: Type,
      span: Span
  ): Expr =
    val names = statements.collect {
      case value: Definition.Value       => value.target.names
      case function: Definition.Function => List(function.name)
    }.flatten
    val typed = List.newBuilder[Statement]

    def withoutValue: Expr =
      if needed.known == Type.Unit || needed.known == Type.Unknown then Expr.UnitValue
      else invalid(s"expected ${needed.show}, but this block doesn't end with a value", span)

    @tailrec def run(rest: List[syntax.Statement], scope: Scope): Expr = rest match
      case Nil                            => withoutValue
      case List(expr: syntax.Expr)        => last(expr, scope)
      case (expr: syntax.Expr) :: more =>
        typed += Statement.Run(notForgotten(inference.completing(infer(expr, None, scope)), expr.span))
        run(more, scope)
      case (value: Definition.Value) :: more => run(more, inference.completing(define(value, scope, typed += _)))
      case (_: Definition.Function) :: _ =>
        val (functions, more) = rest.span(_.isInstanceOf[Definition.Function])
        run(more, typer.locals(functions.collect { case function: Definition.Function => function }, scope))
      case other :: more =>
        errors.report(s"${describe(other)} has to stand outside of functions", other.span)
        run(more, scope)

    val result = run(statements, outer.copy(names = outer.names ++ names.map(_ -> Entry.Later)))
    Expr.Block(typed.result(), result)

  /** Returns the scope for the statements after the definition. */
  private def define(definition: Definition.Value, scope: Scope, add: Statement => Unit): Scope =
    for modifier <- definition.modifiers do
      errors.report(if modifier == Modifier.Weak then "only a field of a class can be 'weak'" else "a value in a function can't be private, because nothing outside sees it", definition.span)
    (definition.target, definition.value) match
      case (syntax.Pattern.Bind(name), window) if definition.tpe.isEmpty && !definition.mutable && isFree("Window", scope) && Datasets.window(window).isDefined =>
        scope.copy(names = scope.names.updated(name, Entry.Window(window, scope)))
      case _ => defineValue(definition, scope, add)

  private def defineValue(definition: Definition.Value, scope: Scope, add: Statement => Unit): Scope =
    val declared = definition.tpe.map(typer.typeOf(_, scope.typeNames))
    val value = define(definition.value, declared, scope)
    val tpe = declared.getOrElse(value.tpe)
    for name <- definition.target.names if scope.names.get(name).exists(_ != Entry.Later) do
      errors.report(s"'$name' is defined twice in this block", definition.span)
    definition.target match
      case syntax.Pattern.Bind(name) =>
        if tpe.known == Type.Unknown then scope.copy(names = scope.names.updated(name, Entry.Broken))
        else
          val variable = Variable(name, tpe, definition.mutable)
          for notes <- typer.notes do notes.defineLocal(variable, name, definition.span)
          val (setup, defined) = datasets.define(variable, value)
          setup.foreach(add)
          add(Statement.Define(variable, defined))
          scope.copy(names = scope.names.updated(name, Entry.Defined(variable)))
      case syntax.Pattern.Wildcard() =>
        add(Statement.Run(value))
        scope
      case target =>
        val (pattern, inner) = apart(target, value, tpe, definition.mutable, scope)
        pattern.foreach(pattern => add(Statement.TakeApart(pattern, value)))
        inner

  /** Types the pattern of a definition, and returns the scope after it. There is no pattern if something is wrong. */
  private def apart(target: syntax.Pattern, value: Expr, tpe: Type, mutable: Boolean, scope: Scope): (Option[Pattern], Scope) =
    val errorsBefore = errors.count
    val (pattern, inner) = patternScope(target, tpe, mutable, scope)
    if errors.count == errorsBefore && !isUnknown(value) then
      if Coverage.missing(List(pattern), tpe).isDefined then errors.report("this pattern doesn't fit every value. Use 'match'", target.span)
      (Some(pattern), inner)
    else (None, inner)

  /** Types the value of a definition. */
  private def define(value: syntax.Expr, declared: Option[Type], scope: Scope): Expr = (declared, value) match
    case (Some(tpe), _)                                            => check(value, tpe, scope)
    case (None, _: syntax.Expr.Name | _: syntax.Expr.Select)       => read(joined(value, scope), None, None, scope, canBeFunction = true)
    case (None, _)                                                 => infer(value, None, scope)
