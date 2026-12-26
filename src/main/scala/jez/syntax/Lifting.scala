package jez.syntax

import scala.collection.mutable
import scala.collection.mutable.ListBuffer

/** A type that stands in a function, or in the object or type `owner`. `span`
  * is where it is, and `outside` are the names of the code around it, which it
  * can't use.
  */
final case class LocalType(span: Span, outside: Set[String], owner: Option[String])

/** Moves types out of functions, objects and other types. In a function, each
  * gets a name that nothing else has, made of its own one and a number. In
  * `Config`, the type `Item` becomes `Config.Item`.
  */
object Lifting:
  private val mark = '\u0001'

  /** The name of a type as its definition has it. */
  def shown(name: String): String = clean(name.drop(name.lastIndexOf('.') + 1))

  /** Whether this is the name of a type in a function. */
  def isLifted(name: String): Boolean = name.indexOf(mark) >= 0

  /** Removes the numbers from the names in a message. */
  def clean(message: String): String = if message.indexOf(mark) < 0 then message else message.replaceAll(s"$mark\\d+", "")

  def lift(file: SourceFile): (SourceFile, List[LocalType]) =
    if !file.statements.exists(hasTypes) then (file, Nil)
    else
      val lifting = Lifting()
      val statements = file.statements.map(one => if hasTypes(one) then lifting.topLevel(one) else one)
      (SourceFile(statements ++ lifting.lifted)(using file.span), lifting.found.toList)

  private def isType(statement: Statement): Boolean = statement match
    case _: (Definition.Record | Definition.Class | Definition.Trait | Definition.Enum | Definition.Alias | Definition.Object) => true
    case _ => false

  /** Whether this code defines a type inside something else. */
  private def hasTypes(part: Any): Boolean = part match
    case Expr.Block(statements) if statements.exists(isType) => true
    case Definition.Object(_, _, _, members, _) if members.exists(isType) => true
    case Definition.Class(_, _, _, _, _, members, _) if members.exists(isType) => true
    case Definition.Companion(members) if members.exists(isType) => true
    case parts: Iterable[?] => parts.exists(hasTypes)
    case part: Product      => part.productIterator.exists(hasTypes)
    case _                  => false

  /** Every name that some code gives to a value, a function or a type parameter. */
  private def namesIn(code: Any, without: Any): Set[String] =
    val found = mutable.Set.empty[String]
    def visit(part: Any): Unit = if part.asInstanceOf[AnyRef] ne without.asInstanceOf[AnyRef] then
      part match
        case Param(name, _, _, _, _, _)                  => found += name
        case TypeParam(name, _, _)                       => found += name
        case Pattern.Bind(name)                          => found += name
        case Pattern.Rest(name)                          => found ++= name
        case LambdaParam(name, _)                        => found ++= name
        case Definition.Function(_, name, _, _, _, _, _) => found += name
        case _                                           => ()
      part match
        case parts: Iterable[?] => parts.foreach(visit)
        case part: Product      => part.productIterator.foreach(visit)
        case _                  => ()
    visit(code)
    found.toSet

private final class Lifting:
  import Lifting.*

  /** The types that this has moved, with their new names. */
  val lifted: ListBuffer[Definition] = ListBuffer.empty
  val found: ListBuffer[LocalType] = ListBuffer.empty
  private var around: Statement = null
  private var count = 0

  /** The new names of the types that code can see. */
  private type Names = Map[String, String]

  def topLevel(one: Statement): Statement =
    around = one
    statement(one, Map.empty)

  private def renamed(name: String, names: Names): String = names.getOrElse(name, name)

  private def path(path: List[String], names: Names): List[String] = renamed(path.head, names) :: path.tail

  private def statement(one: Statement, names: Names): Statement = one match
    case one: Import     => one
    case one: Definition => definition(one, names)
    case one: Expr       => expr(one, names)

  private def definition(one: Definition, names: Names): Definition =
    given Span = one.span
    def types(some: List[Type]) = some.map(tpe(_, names))
    def inside(members: List[Statement]) = members.map(statement(_, names))
    /** Moves the types in a body out of it. The rest and the types themselves can leave out the name of the owner. */
    def withoutTypes(owner: String, members: List[Statement]): (List[Statement], Names) =
      val types = members.collect { case one: Definition if isType(one) => one }
      val inner = names ++ types.map(nameOf).map(name => name -> s"$owner.$name")
      for one <- types do
        found += LocalType(one.span, namesIn(members, one), Some(shown(owner)))
        lifted += definition(one, inner)
      (members.filterNot(isType), inner)
    /** The same for a type whose companion has types. */
    def body(owner: String, members: List[Statement]): (List[Statement], Names) =
      var inner = names
      val rest = members.map {
        case companion @ Definition.Companion(members) =>
          val (rest, visible) = withoutTypes(owner, members)
          inner = visible
          Definition.Companion(rest)(using companion.span)
        case other => other
      }
      (rest, inner)
    one match
      case Definition.Value(modifiers, mutable, target, written, value) =>
        Definition.Value(modifiers, mutable, pattern(target, names), written.map(tpe(_, names)), expr(value, names))
      case Definition.Function(modifiers, name, typeParams, params, result, body, annotations) =>
        Definition.Function(modifiers, name, typeParams.map(typeParam(_, names)), params.map(_.map(param(_, names))), tpe(result, names), body.map(expr(_, names)), annotations)
      case Definition.Alias(modifiers, name, typeParams, meaning) =>
        Definition.Alias(modifiers, renamed(name, names), typeParams.map(typeParam(_, names)), tpe(meaning, names))
      case Definition.Record(modifiers, name, typeParams, params, parents, members, annotations) =>
        val (rest, inner) = body(renamed(name, names), members)
        Definition.Record(modifiers, renamed(name, names), typeParams.map(typeParam(_, inner)), params.map(param(_, inner)), types(parents), rest.map(statement(_, inner)), annotations)
      case Definition.Class(modifiers, name, typeParams, params, parents, members, annotations) =>
        val (some, first) = withoutTypes(renamed(name, names), members)
        val (rest, second) = body(renamed(name, names), some)
        val inner = first ++ second
        Definition.Class(modifiers, renamed(name, names), typeParams.map(typeParam(_, inner)), params.map(param(_, inner)), types(parents), rest.map(statement(_, inner)), annotations)
      case Definition.Trait(modifiers, name, typeParams, parents, members) =>
        val (rest, inner) = body(renamed(name, names), members)
        Definition.Trait(modifiers, renamed(name, names), typeParams.map(typeParam(_, inner)), types(parents), rest.map(statement(_, inner)))
      case Definition.Enum(modifiers, name, typeParams, parents, members, annotations) =>
        val (rest, inner) = body(renamed(name, names), members)
        Definition.Enum(modifiers, renamed(name, names), typeParams.map(typeParam(_, inner)), types(parents), rest.map(statement(_, inner)), annotations)
      case Definition.EnumCase(name, params, annotations) => Definition.EnumCase(name, params.map(_.map(param(_, names))), annotations)
      case Definition.Object(modifiers, name, parents, members, annotations) =>
        val (rest, inner) = withoutTypes(renamed(name, names), members)
        Definition.Object(modifiers, renamed(name, names), types(parents), rest.map(statement(_, inner)), annotations)
      case Definition.Companion(members) => Definition.Companion(inside(members))
      case Definition.Extension(typeParams, target, parents, members) =>
        Definition.Extension(typeParams.map(typeParam(_, names)), param(target, names), types(parents), inside(members))

  private def typeParam(one: TypeParam, names: Names): TypeParam =
    TypeParam(one.name, one.variance, one.requirement.map(tpe(_, names)))(using one.span)

  private def param(one: Param, names: Names): Param =
    one.copy(tpe = tpe(one.tpe, names), default = one.default.map(expr(_, names)))(using one.span)

  private def argument(one: Argument, names: Names): Argument = one.copy(value = expr(one.value, names))(using one.span)

  private def tpe(one: Type, names: Names): Type =
    given Span = one.span
    one match
      case Type.Named(path, args)        => Type.Named(this.path(path, names), args.map(tpe(_, names)))
      case Type.Tuple(elements)          => Type.Tuple(elements.map(tpe(_, names)))
      case Type.Function(params, result) => Type.Function(params.map(tpe(_, names)), tpe(result, names))
      case Type.Optional(value)          => Type.Optional(tpe(value, names))

  private def pattern(one: Pattern, names: Names): Pattern =
    given Span = one.span
    one match
      case Pattern.Reference(path)         => Pattern.Reference(this.path(path, names))
      case Pattern.Constructor(path, args) => Pattern.Constructor(this.path(path, names), args.map(pattern(_, names)))
      case Pattern.Literal(value)          => Pattern.Literal(expr(value, names))
      case Pattern.Tuple(elements)         => Pattern.Tuple(elements.map(pattern(_, names)))
      case Pattern.Cons(head, tail)        => Pattern.Cons(pattern(head, names), pattern(tail, names))
      case Pattern.Typed(name, written)    => Pattern.Typed(name, tpe(written, names))
      case Pattern.Alias(name, inner)      => Pattern.Alias(name, pattern(inner, names))
      case Pattern.Either(options)         => Pattern.Either(options.map(pattern(_, names)))
      case _: (Pattern.Wildcard | Pattern.Bind | Pattern.Rest) => one

  private def block(statements: List[Statement], names: Names): List[Statement] =
    val types = statements.collect { case one: Definition if isType(one) => one }
    val inner = names ++ types.map(nameOf).distinct.map { name =>
      count += 1
      name -> s"$name$mark$count"
    }
    for one <- types do
      found += LocalType(one.span, namesIn(around, one), None)
      lifted += definition(one, inner)
    statements.filterNot(isType).map(statement(_, inner))

  private def nameOf(one: Definition): String = one match
    case Definition.Alias(_, name, _, _)          => name
    case Definition.Record(_, name, _, _, _, _, _) => name
    case Definition.Class(_, name, _, _, _, _, _)  => name
    case Definition.Trait(_, name, _, _, _)       => name
    case Definition.Enum(_, name, _, _, _, _)     => name
    case Definition.Object(_, name, _, _, _)      => name
    case _                                        => ""

  private def matchCase(one: MatchCase, names: Names): MatchCase =
    MatchCase(pattern(one.pattern, names), one.condition.map(expr(_, names)), expr(one.body, names))(using one.span)

  private def expr(one: Expr, names: Names): Expr =
    given Span = one.span
    def on(inner: Expr) = expr(inner, names)
    one match
      case Expr.Text(parts) => Expr.Text(parts.map { case TextPiece.Value(value) => TextPiece.Value(on(value)); case text => text })
      case Expr.Name(name)                 => Expr.Name(renamed(name, names))
      case Expr.Select(target, name)       => Expr.Select(on(target), name)
      case Expr.Call(target, args)         => Expr.Call(on(target), args.map(argument(_, names)))
      case Expr.Brackets(target, index, typeArgs) => Expr.Brackets(on(target), index.map(on), typeArgs.map(_.map(tpe(_, names))))
      case Expr.Slice(start, end, step)    => Expr.Slice(start.map(on), end.map(on), step.map(on))
      case Expr.Tuple(elements)            => Expr.Tuple(elements.map(on))
      case Expr.Prefix(operator, operand)  => Expr.Prefix(operator, on(operand))
      case Expr.Infix(left, operator, right) => Expr.Infix(on(left), operator, on(right))
      case Expr.Between(value, low, high) =>
        Expr.Between(on(value), low.copy(value = on(low.value))(using low.span), high.copy(value = on(high.value))(using high.span))
      case Expr.Assign(target, operator, value) => Expr.Assign(on(target), operator, on(value))
      case Expr.PassUp(value)              => Expr.PassUp(on(value))
      case Expr.Lambda(params, body)       => Expr.Lambda(params.map(p => p.copy(tpe = p.tpe.map(tpe(_, names)))(using p.span)), on(body))
      case Expr.MatchLambda(cases)         => Expr.MatchLambda(cases.map(matchCase(_, names)))
      case Expr.ShortLambda(count, body)   => Expr.ShortLambda(count, on(body))
      case Expr.Repeated(args)             => Expr.Repeated(args.map(argument(_, names)))
      case Expr.Block(statements)          => Expr.Block(block(statements, names))
      case Expr.If(condition, thenBranch, elseBranch) => Expr.If(on(condition), on(thenBranch), elseBranch.map(on))
      case Expr.While(condition, body)     => Expr.While(on(condition), on(body))
      case Expr.For(sources, yields, body) =>
        Expr.For(sources.map(s => ForSource(pattern(s.target, names), on(s.values), s.filters.map(on))(using s.span)), yields, on(body))
      case Expr.Match(value, cases) => Expr.Match(on(value), cases.map(matchCase(_, names)))
      case _: (Expr.WholeNumber | Expr.DecimalNumber | Expr.Character | Expr.Bool | Expr.UnitValue | Expr.This | Expr.Super | Expr.Placeholder) => one
