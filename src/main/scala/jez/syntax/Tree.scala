package jez.syntax

/** What the parser produces: the source as written, before names are looked up
  * or types are checked. Spans are not part of a node's equality.
  */
sealed trait Node:
  def span: Span

final case class SourceFile(statements: List[Statement])(using val span: Span) extends Node:

  /** The names that other files can use, and whether they are private. Each file can have a `main` of its own. */
  lazy val definitions: Map[String, Boolean] =
    val found = statements.collect {
      case Definition.Function(modifiers, name, _, _, _, _, _) if name != "main" => name -> modifiers
      case Definition.Record(modifiers, name, _, _, _, _, _)                   => name -> modifiers
      case Definition.Class(modifiers, name, _, _, _, _, _)                   => name -> modifiers
      case Definition.Trait(modifiers, name, _, _, _)                         => name -> modifiers
      case Definition.Enum(modifiers, name, _, _, _, _)                        => name -> modifiers
      case Definition.Alias(modifiers, name, _, _)                            => name -> modifiers
      case Definition.Object(modifiers, name, _, _, _)                        => name -> modifiers
    }
    val values = for case Definition.Value(modifiers, _, target, _, _) <- statements; name <- target.names if name != "main" yield name -> modifiers
    (found ++ values).map((name, modifiers) => name -> modifiers(Modifier.Private)).toMap

  /** The names of the methods that extensions add, and whether all methods with this name are private. */
  lazy val extensionMethods: Map[String, Boolean] =
    val found = statements.collect { case extension: Definition.Extension => extension.members }.flatten
      .collect { case Definition.Function(modifiers, name, _, _, _, _, _) => name -> modifiers(Modifier.Private) }
    found.groupMapReduce(_._1)(_._2)(_ && _)

/** What may stand on its own line: an `Import`, a `Definition` or an `Expr`. */
sealed trait Statement extends Node

enum Modifier:
  case Private, Override, Infix, Weak

/** `import path.name`, `import path.{a, b as c}` or `import path.*`. */
final case class Import(path: List[String], selectors: List[ImportSelector])(using val span: Span) extends Statement

enum ImportSelector extends Node:
  case Named(name: String)(using val span: Span)

  /** `name as alias`. */
  case Renamed(name: String, alias: String)(using val span: Span)

  /** `name as _`, which leaves `name` out of a following `*`. */
  case Hidden(name: String)(using val span: Span)
  case All()(using val span: Span)

enum Definition extends Statement:
  /** `vl` or `mt`. The target is a `Bind`, or a pattern that takes the value apart. */
  case Value(modifiers: Set[Modifier], mutable: Boolean, target: Pattern, tpe: Option[Type], value: Expr)(using val span: Span)

  /** An operator has its symbol as its name, and indexing is called `[]`.
    * `params` is empty for a function called without parentheses, and holds an
    * empty list in `fn name()`. `body` is empty for a trait's unfinished method.
    */
  case Function(
      modifiers: Set[Modifier],
      name: String,
      typeParams: List[TypeParam],
      params: Option[List[Param]],
      result: Type,
      body: Option[Expr],
      annotations: List[Annotation] = Nil
  )(using val span: Span)
  case Alias(modifiers: Set[Modifier], name: String, typeParams: List[TypeParam], tpe: Type)(using val span: Span)
  case Record(
      modifiers: Set[Modifier],
      name: String,
      typeParams: List[TypeParam],
      params: List[Param],
      parents: List[Type],
      members: List[Statement],
      annotations: List[Annotation] = Nil
  )(using val span: Span)
  case Class(
      modifiers: Set[Modifier],
      name: String,
      typeParams: List[TypeParam],
      params: List[Param],
      parents: List[Type],
      members: List[Statement],
      annotations: List[Annotation] = Nil
  )(using val span: Span)
  case Trait(
      modifiers: Set[Modifier],
      name: String,
      typeParams: List[TypeParam],
      parents: List[Type],
      members: List[Statement]
  )(using val span: Span)

  /** Its cases are `EnumCase` members. */
  case Enum(
      modifiers: Set[Modifier],
      name: String,
      typeParams: List[TypeParam],
      parents: List[Type],
      members: List[Statement],
      annotations: List[Annotation] = Nil
  )(using val span: Span)

  /** One branch of an enum. `params` is empty in `case Red`, and holds an empty list in `case Red()`. */
  case EnumCase(name: String, params: Option[List[Param]], annotations: List[Annotation] = Nil)(using val span: Span)

  /** A standalone `object Name`. */
  case Object(modifiers: Set[Modifier], name: String, parents: List[Type], members: List[Statement], annotations: List[Annotation] = Nil)(using val span: Span)

  /** The unnamed `object` nested in a type. */
  case Companion(members: List[Statement])(using val span: Span)
  case Extension(typeParams: List[TypeParam], target: Param, parents: List[Type], members: List[Statement])(using val span: Span)

enum Variance:
  case Exact, In, Out

final case class TypeParam(name: String, variance: Variance, requirement: Option[Type])(using val span: Span) extends Node

final case class Param(
    name: String,
    tpe: Type,
    default: Option[Expr],
    kind: ParamKind,
    field: Option[Field],
    annotations: List[Annotation] = Nil
)(using val span: Span)
    extends Node

/** `@name("e-mail")` before a type, a function, a parameter, a field or a case. */
final case class Annotation(name: String, args: List[Argument])(using val span: Span) extends Node

enum ParamKind:
  case Single

  /** `name: T*`, which takes any number of arguments. */
  case Repeated

  /** `name: => T`, which is evaluated each time it is used. */
  case OnDemand

/** The `vl` or `mt` on a class parameter, which makes it a field. */
final case class Field(mutable: Boolean, isPrivate: Boolean)

enum Type extends Node:
  case Named(path: List[String], args: List[Type])(using val span: Span)
  case Tuple(elements: List[Type])(using val span: Span)
  case Function(params: List[Type], result: Type)(using val span: Span)

  /** `T+`. */
  case Optional(tpe: Type)(using val span: Span)

enum Expr extends Statement:
  /** `long` is true with the ending `L`. `hex` is kept because in Scala `0xFFFFFFFF` is the `Int` -1. */
  case WholeNumber(value: BigInt, hex: Boolean, long: Boolean)(using val span: Span)

  /** `precision` is given by the ending `f` or `d`. */
  case DecimalNumber(value: BigDecimal, precision: Option[Precision])(using val span: Span)

  /** A character in single quotes, as a Unicode code point. */
  case Character(codePoint: Int)(using val span: Span)
  case Bool(value: Boolean)(using val span: Span)
  case Text(parts: List[TextPiece])(using val span: Span)

  /** `()`. */
  case UnitValue()(using val span: Span)
  case This()(using val span: Span)

  /** `super`, or `super[Name]`, which picks one of several traits. It only stands before the `.` of a method. */
  case Super(from: Option[String])(using val span: Span)
  case Name(name: String)(using val span: Span)
  case Select(target: Expr, name: String)(using val span: Span)

  /** `target(args)`. In `target { ... }` and `target(args) { ... }` the block is the last argument. */
  case Call(target: Expr, args: List[Argument])(using val span: Span)

  /** `target[...]`, which is either indexing or a list of type arguments. Only
    * name resolution can tell, so the node holds each reading that is possible.
    * At least one is present.
    */
  case Brackets(target: Expr, index: Option[Expr], typeArgs: Option[List[Type]])(using val span: Span)

  /** `start:end:step` in brackets, as in Python. */
  case Slice(start: Option[Expr], end: Option[Expr], step: Option[Expr])(using val span: Span)
  case Tuple(elements: List[Expr])(using val span: Span)

  /** `-`, `!` or `~` before a value. */
  case Prefix(operator: String, operand: Expr)(using val span: Span)

  /** An operator, or an `infix fn` called without a dot. */
  case Infix(left: Expr, operator: String, right: Expr)(using val span: Span)

  /** `value between low and high`. */
  case Between(value: Expr, low: Bound, high: Bound)(using val span: Span)

  /** `target = value`, or with an operator `target += value`. */
  case Assign(target: Expr, operator: Option[String], value: Expr)(using val span: Span)

  /** `expr?`. */
  case PassUp(expr: Expr)(using val span: Span)
  case Lambda(params: List[LambdaParam], body: Expr)(using val span: Span)

  /** `{ case ... }`, a function that matches its argument. */
  case MatchLambda(cases: List[MatchCase])(using val span: Span)

  /** An expression with `_` in it, such as `_ * 2`. It takes one parameter for each `_`. */
  case ShortLambda(paramCount: Int, body: Expr)(using val span: Span)

  /** What a parameter with `*` gets. Only the type checker makes this. */
  case Repeated(args: List[Argument])(using val span: Span)

  /** A `_`, standing for the parameter with this index of the closest `ShortLambda` that it belongs to. */
  case Placeholder(index: Int)(using val span: Span)
  case Block(statements: List[Statement])(using val span: Span)
  case If(condition: Expr, thenBranch: Expr, elseBranch: Option[Expr])(using val span: Span)
  case While(condition: Expr, body: Expr)(using val span: Span)
  case For(sources: List[ForSource], yields: Boolean, body: Expr)(using val span: Span)
  case Match(value: Expr, cases: List[MatchCase])(using val span: Span)

/** A bound of `between`. */
final case class Bound(value: Expr, isIncluded: Boolean)(using val span: Span) extends Node

enum Precision:
  case Single, Double

enum TextPiece:
  case Characters(value: String)
  case Value(expr: Expr)

/** `spread` is true for `values*`, which passes each element as an argument.
  * An argument of `copy` can have a path as its name, such as `address.city`.
  */
final case class Argument(name: Option[String], value: Expr, spread: Boolean)(using val span: Span) extends Node

/** `name` is empty for `_`. */
final case class LambdaParam(name: Option[String], tpe: Option[Type])(using val span: Span) extends Node

/** `target : values`, with the `if` filters that follow it. */
final case class ForSource(target: Pattern, values: Expr, filters: List[Expr])(using val span: Span) extends Node

final case class MatchCase(pattern: Pattern, condition: Option[Expr], body: Expr)(using val span: Span) extends Node

enum Pattern extends Node:

  /** What the pattern gives a name, from left to right. */
  def names: List[String] = this match
    case Bind(name)           => List(name)
    case Alias(name, inner)   => name :: inner.names
    case Typed(name, _)       => name.toList
    case Constructor(_, args) => args.flatMap(_.names)
    case Tuple(elements)      => elements.flatMap(_.names)
    case Cons(head, tail)     => head.names ++ tail.names
    case Either(options)      => options.flatMap(_.names)
    case Rest(name)           => name.toList
    case _                    => Nil

  case Wildcard()(using val span: Span)

  /** A name starting with a small letter, which receives the value. */
  case Bind(name: String)(using val span: Span)

  /** A name to compare with, such as `Nil` or `Color.Red`. */
  case Reference(path: List[String])(using val span: Span)
  case Constructor(path: List[String], args: List[Pattern])(using val span: Span)
  case Literal(value: Expr)(using val span: Span)
  case Tuple(elements: List[Pattern])(using val span: Span)

  /** `head :: tail`. */
  case Cons(head: Pattern, tail: Pattern)(using val span: Span)

  /** `name: Type`, where the name may be `_`. */
  case Typed(name: Option[String], tpe: Type)(using val span: Span)

  /** `name*` or `_*`, the remaining elements. It can only be a constructor's last argument. */
  case Rest(name: Option[String])(using val span: Span)

  /** `name @ pattern`. */
  case Alias(name: String, pattern: Pattern)(using val span: Span)
  case Either(options: List[Pattern])(using val span: Span)
