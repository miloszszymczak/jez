package jez.typed

import jez.core.Effect
import jez.syntax.Span

/** What the type checker produces: a program in which every name is resolved,
  * every expression has a type, and every written number has its final value.
  * All other definitions are reached from `main`. `imported` are the packages of the library that its files import.
  * `others` are functions that belong to it too, although `main` may not use them, with types for their type parameters.
  */
final case class Program(main: Signature, imported: List[List[String]], others: List[(Signature, List[Type])] = Nil)

/** A function with `@test`, in the package `path`. */
final case class Test(name: String, text: String, path: List[String], file: String):
  def fullName: String = (path :+ name).mkString(".")

/** A value that a file defines outside of functions, also in an object. `origin` is the file, as in
  * `Signature`. It has a type and an expression once something has checked it.
  */
final class FileValue(val name: String, val origin: String, val isLibrary: Boolean, val span: Span, val isPrivate: Boolean = false):
  var tpe: Option[Type] = None
  var expr: Expr = Expr.Invalid

sealed trait Expr:
  def tpe: Type

object Expr:
  final case class WholeNumber(value: Long, tpe: Type) extends Expr
  final case class DecimalNumber(value: Double, tpe: Type) extends Expr
  /** Reads a value that is defined outside of functions. */
  final case class ReadValue(value: FileValue, tpe: Type) extends Expr
  final case class Bool(value: Boolean) extends Expr:
    def tpe = Type.Bool
  final case class Character(codePoint: Int) extends Expr:
    def tpe = Type.Char
  final case class Text(value: String) extends Expr:
    def tpe = Type.String
  case object UnitValue extends Expr:
    def tpe = Type.Unit
  final case class Read(variable: Variable) extends Expr:
    def tpe = variable.tpe
  final case class Assign(variable: Variable, value: Expr) extends Expr:
    def tpe = Type.Unit

  /** `typeArgs` belong to the function's `typeParams`. `receiver` is what a
    * method is called on. `args` are in the order in which they are written.
    * Parameters without one use their default. A trait's method stands for the
    * one that the receiver's type has instead, if there is one, unless
    * `isExact` is set, as `super` does.
    */
  final case class Call(
      function: Signature,
      typeArgs: List[Type],
      receiver: Option[Expr],
      args: List[Argument],
      isExact: Boolean
  )(val span: Span) extends Expr:
    def tpe = function.result.replace(function.typeParams.zip(typeArgs).toMap)

  /** Creates a record, an enum value or an object of a class. `args` are as in `Call`. `span` only matters for a class. */
  final case class Create(dataCase: DataCase, typeArgs: List[Type], args: List[Argument], span: Span = Span(0, 0)) extends Expr:
    def tpe = Type.Data(dataCase.definition, typeArgs)

  /** The default value of a field. */
  final case class Default(field: Parameter, dataCase: DataCase, typeArgs: List[Type]) extends Expr:
    def tpe = field.variable.tpe.replace(dataCase.definition.typeParams.zip(typeArgs).toMap)

  /** The default value of a function's parameter. */
  final case class DefaultArgument(parameter: Parameter, function: Signature, typeArgs: List[Type]) extends Expr:
    def tpe = parameter.variable.tpe.replace(function.typeParams.zip(typeArgs).toMap)

  /** A record like `original`, except for the fields in `args`. */
  final case class Copy(original: Expr, dataCase: DataCase, args: List[Argument]) extends Expr:
    def tpe = original.tpe
  final case class Field(target: Expr, dataCase: DataCase, index: Int, tpe: Type) extends Expr

  /** Reads what an object of a class holds. */
  final case class ReadObject(target: Expr, field: ObjectField, tpe: Type) extends Expr

  /** `target` is a variable that can't change. */
  final case class ChangeObject(target: Expr, field: ObjectField, value: Expr) extends Expr:
    def tpe = Type.Unit

  /** A function value. */
  final case class Lambda(params: List[Variable], body: Expr) extends Expr:
    def tpe = Type.Function(params.map(_.tpe), body.tpe)

  /** Evaluates `body`, in which `row` stands for a row of `columns`. Only the columns that `body` uses are read. */
  final case class WithRow(row: Variable, columns: Variable, index: Variable, body: Expr) extends Expr:
    def tpe = body.tpe

  /** Calls a function value. */
  final case class CallValue(function: Expr, args: List[Expr], tpe: Type) extends Expr

  /** Uses a value as the trait `tpe`, which its type extends. */
  /** A value as a more general type, such as a trait that its type extends. For a
    * `Box[Circle]` as a `Box[Shape]`, this makes a copy.
    */
  final case class AsGeneral(value: Expr, tpe: Type) extends Expr

  /** `Array(1, 2)`. */
  final case class MakeArray(element: Type, elements: List[Expr]) extends Expr:
    def tpe = Type.array(element)

  /** `Array.fill` and `Array.tabulate`. `value` is evaluated for each element, with its position in `index`. */
  final case class FillArray(element: Type, size: Expr, index: Variable, value: Expr) extends Expr:
    def tpe = Type.array(element)

  /** An element of an array, or a character of a string. */
  final case class Element(target: Expr, index: Expr, tpe: Type)(val span: Span) extends Expr
  final case class ChangeElement(array: Expr, index: Expr, value: Expr)(val span: Span) extends Expr:
    def tpe = Type.Unit

  /** The number of elements or characters. */
  final case class Size(target: Expr) extends Expr:
    def tpe = Type.Int

  /** The text that the pieces make together. */
  final case class Format(pieces: List[PrintPiece]) extends Expr:
    def tpe = Type.String

  /** `+` on two strings. */
  final case class Join(left: Expr, right: Expr) extends Expr:
    def tpe = Type.String

  /** The numbers from `start` to `end`, which are both `Int` or both `Long`. A `step` has the same type. */
  final case class MakeRange(start: Expr, end: Expr, includesEnd: Boolean, step: Option[Expr])(val span: Span) extends Expr:
    def tpe = Type.range

  /** Evaluates `body` for each number of a range, element of a collection or
    * character of a string, as long as `goesOn` is true. If `values` is an
    * `Option`, this evaluates it again each time until it is `None`.
    */
  final case class ForEach(variable: Variable, values: Expr, body: Expr, goesOn: Option[Expr] = None)(val span: Option[Span] = None) extends Expr:
    def tpe = Type.Unit

  /** The array of the values that `Collect` adds to `result` in `body`. `size` is how many there may be. */
  final case class Collected(result: Variable, element: Type, size: Option[Expr], body: Expr) extends Expr:
    def tpe = result.tpe
  final case class Collect(result: Variable, value: Expr) extends Expr:
    def tpe = Type.Unit

  /** The collection or string of type `tpe` with the elements of an array that nothing else uses. */
  final case class FromArray(array: Expr, tpe: Type) extends Expr

  /** Something that only the library can do. */
  final case class Builtin(operation: Operation, args: List[Expr], tpe: Type) extends Expr

  /** The body of a library function that is written in C. */
  final case class Native(tpe: Type, effects: Set[Effect]) extends Expr

  /** `-` on a number. */
  final case class Negate(operand: Expr)(val span: Span) extends Expr:
    def tpe = operand.tpe

  /** `!`. */
  final case class Not(operand: Expr) extends Expr:
    def tpe = Type.Bool

  /** An operator on two numbers of the same type, except that the right side of a shift can have any whole type. */
  final case class Arithmetic(op: ArithmeticOp, left: Expr, right: Expr)(val span: Span) extends Expr:
    def tpe = left.tpe

  /** An operator on two values of the same type. Types that aren't ordered have only `==` and `!=`. */
  final case class Compare(op: CompareOp, left: Expr, right: Expr) extends Expr:
    def tpe = Type.Bool

  /** `&&` and `||` evaluate the right side only if the left one doesn't decide. */
  final case class Both(left: Expr, right: Expr) extends Expr:
    def tpe = Type.Bool
  final case class Either(left: Expr, right: Expr) extends Expr:
    def tpe = Type.Bool

  /** `number.toLong` and the like. */
  final case class Convert(value: Expr, tpe: Type)(val span: Span) extends Expr
  final case class Block(statements: List[Statement], result: Expr) extends Expr:
    def tpe = result.tpe
  final case class If(condition: Expr, thenBranch: Expr, elseBranch: Expr) extends Expr:
    def tpe = thenBranch.tpe

  /** `value?`, on data of `dataCase`'s type. Gives the field of `dataCase`, or
    * ends the function with the result `other` if the value has another case. If
    * that case has a field too, `other` finds it in `error`.
    */
  final case class PassUp(value: Expr, dataCase: DataCase, error: Option[Variable], other: Expr, tpe: Type) extends Expr

  /** The cases cover every value. */
  final case class Match(value: Expr, cases: List[Branch]) extends Expr:
    def tpe = cases.head.body.tpe
  final case class While(condition: Expr, body: Expr)(val span: Option[Span] = None) extends Expr:
    def tpe = Type.Unit

  /** Evaluates all the values before it writes anything. */
  final case class Print(pieces: List[PrintPiece], endsLine: Boolean) extends Expr:
    def tpe = Type.Unit

  /** Stands for code with an error that is already reported. */
  case object Invalid extends Expr:
    def tpe = Type.Unknown

enum Statement:
  case Define(variable: Variable, value: Expr)

  /** `vl Point(x, y) = p`. The pattern fits every value. */
  case TakeApart(pattern: Pattern, value: Expr)
  case Run(expr: Expr)

final case class Branch(pattern: Pattern, guard: Option[Expr], body: Expr)

enum Pattern:
  case Anything
  case Bind(variable: Variable, pattern: Pattern)
  case Fits(dataCase: DataCase, fields: List[Pattern])

  /** A written number, `Bool`, character or string. */
  case Is(value: Expr)

  /** What is behind the trait `outer` has the type `tpe` and fits `pattern`. */
  case HasType(outer: Type, tpe: Type, pattern: Pattern)
  case OneOf(options: List[Pattern])

  /** Exactly these elements of an array or a vector, or at least these if there is a pattern for the rest. */
  case Items(elements: List[Pattern], rest: Option[Pattern], tpe: Type)

final case class Argument(parameter: Parameter, value: Expr)

enum PrintPiece:
  case Characters(text: String)
  case Value(expr: Expr)

/** What the library is made of. `array` and `index` are the first arguments, and the index must be in range. */
enum Operation:
  /** Reads or changes an element without a check of the index. */
  case Get, Set

  /** Like `Get` and `Set`, but the element moves out of the array and back in. */
  case Take, Put

  /** Sets the size of an array, without looking at the elements that this adds or cuts off. */
  case Resize

  /** An empty array with room for some elements. */
  case Room

  /** Adds a value to the array in a field. */
  case Push

  /** Lets other threads use a value from now on. */
  case Share

  /** Whether nothing else refers to an array or an object. */
  case IsOnly

  /** Whether nobody can notice when and on which thread a function runs. */
  case IsSafe

  /** Whether several threads can use values of the type. */
  case CanShare(tpe: Type)

  /** Whether the first value comes before the second one. */
  case Less
  /** Structural equality, including two NaNs of the same type. */
  case SameValue
  case Hash

  /** The same with 64 bits, and the same in each run of a program. */
  case LongHash

  /** Whether `Rank` works for values of a type. This is known when a function is compiled. */
  case HasRank(tpe: Type)

  /** Whether a type is `String`, which is known then too. */
  case IsText(tpe: Type)

  /** A value of a type for which `IsText` holds, as a `String`. */
  case AsText

  /** Whether a type is `Float` or `Double`, which is known then too. */
  case IsDecimal(tpe: Type)

  /** Whether a type is `Float`, which is known then too. */
  case IsFloat(tpe: Type)

  /** Whether calculations with whole numbers wrap around, which only release builds do. */
  case Wraps

  /** Stops the program where the library was called, because a result doesn't fit in a type. Release builds go on. */
  case TooBig(tpe: Type)

  /** A `Long` that has the same order as the number or character that it is made from. */
  case Rank

  /** `+` on numbers, which stops the program where the library was called if the result is too big. */
  case Add
  /** The caller checks the sum itself, even in release builds. */
  case WrappingAdd
  case Zero

  /** Stops the program with a message, or because of an index and a size. */
  case Stop, StopAt

  /** Like `Stop`, in place of a value. */
  case Fail
  case ToChar

  /** Which of 16 bytes in an array of `Long`, from an index on, have a value. The first byte gives the lowest bit. */
  case Matches

  /** The number of zeros below the lowest 1 in a number that isn't 0. */
  case Zeros

  /** Empty columns with room for some rows. */
  case MakeColumns

  /** Reads a row, or moves one into a place that has none. */
  case Row, PutRow

  /** Like `Resize`, for all columns. */
  case ResizeColumns

  /** The columns for the second value of rows that are pairs. They are not copied. */
  case SecondColumns

  /** The same columns, with copies of all texts in the first rows. The second argument tells how many rows. */
  case CopyTexts

  /** Columns of pairs, made of the rows that two arrays of the same size choose. */
  case PairColumns

  /** Copies rows to places that have none. With 5 arguments the rows lie next to each other, with 6 an array has their indexes. */
  case CopyRows

  /** The same for neighboring rows, which are gone from where they were. */
  case MoveRows

  /** What a row of a database needs for this type, the row as a value, and a value for a query. `SqlCode` makes the code. */
  case SqlFields(tpe: Type)
  case ReadRow(tpe: Type)
  case SqlValue(tpe: Type)

  /** Writes a value as a row of COPY. */
  case WriteRow(tpe: Type)

  /** The name of the table for a record, and the values of a row. */
  case SqlTable(tpe: Type)
  case SqlValues(tpe: Type)

  /** Turns a value of the type into JSON, or reads one, or the key of an object. `JsonCode` makes the code for it. */
  case WriteJson(tpe: Type)
  case ReadJson(tpe: Type)
  case CheckJson(tpe: Type)
  case ReadJsonKey(tpe: Type)

  /** Makes a `Json` from a value, or a value from one if there is a short way. */
  case MakeJson(tpe: Type)
  case TakeJson(tpe: Type)

  /** Adds the routes of a controller to a server. `Routes` makes the code. */
  case AddRoutes(controller: Type.Data)

  /** What a missing key stands for. `None` if it is an error. */
  case AbsentJson(tpe: Type)

  /** The JSON Schema of a type, as a text. */
  case SchemaJson(tpe: Type)

  /** The schema for a description in OpenAPI, and behind it a line for each type that it refers to. */
  case SchemaPart(tpe: Type)

  /** The Avro schema of a type, or of rows with some columns. */
  case SchemaAvro(tpe: Type, columns: List[(String, Type)] = Nil)

enum ArithmeticOp:
  case Add, Subtract, Multiply, Divide, Remainder
  case And, Or, Xor
  case ShiftLeft, ShiftRight, ShiftRightUnsigned

  def isShift: Boolean = this == ShiftLeft || this == ShiftRight || this == ShiftRightUnsigned

  /** Whether the operator works on the bits of whole numbers. */
  def isOnBits: Boolean = isShift || this == And || this == Or || this == Xor

enum CompareOp:
  case Equal, NotEqual, Less, LessOrEqual, Greater, GreaterOrEqual
