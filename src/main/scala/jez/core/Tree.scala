package jez.core

/** The compiler's internal program tree: the input to code generation.
  *
  * This is not the jez language. It holds only what a CPU offers directly, so
  * that it does not decide anything about jez's syntax, types or library.
  */
final case class Program(
    functions: List[Function],
    entry: String,
    layouts: List[Layout] = Nil,
    /** The types that arrays in the program have as their elements. */
    arrays: List[Type] = Nil,
    externals: List[External] = Nil,
    /** In the order in which they get their values, before `entry` starts. */
    globals: List[Global] = Nil,
    /** The function that runs a task, which C calls. It takes over its only argument. */
    taskRunner: Option[String] = None,
    /** More files in C that it needs, for `Clang.link`. */
    parts: Map[String, Array[Byte]] = Map.empty
):

  private val layoutsByName = layouts.map(l => l.name -> l).toMap

  def layout(name: String): Option[Layout] = layoutsByName.get(name)

  /** Whether values of this type hold references to the heap, which have to be counted. */
  def isCounted(tpe: Type): Boolean = tpe match
    case Type.Data(name) =>
      val layout = layoutsByName(name)
      layout.boxed || layout.cases.exists(_.exists(isCounted))
    case Type.Array(_) | Type.Text | Type.Weak(_) => true
    case _                         => false

/** A value that the whole program can read and that never changes. It is the
  * result of the function `start`, which must only read globals before this one.
  */
final case class Global(name: String, tpe: Type, start: String, isOwn: Boolean = false)

/** Data made of several values. Each case lists the types of its fields, and a
  * value holds the fields of one case. Data without a choice has one case.
  *
  * Boxed data lives on the heap behind a counted reference. Other data is
  * stored in place, so it can't contain itself without a box on the way.
  *
  * There can be `Weak` references to boxed data if `isObserved` is set. It then
  * lives until the end of every `Let` that names it or something that leads to
  * it, so that the program can tell when such a reference stops working. The
  * same goes for data with an `ending`, a function in C that gets its first
  * field just before the data is freed.
  *
  * If `isGuarded` is set, only one thread at a time uses what the data refers
  * to. So `Share` doesn't go on to that.
  */
final case class Layout(name: String, cases: List[List[Type]], boxed: Boolean, isObserved: Boolean = false, ending: Option[String] = None, isGuarded: Boolean = false)

final case class Function(
    name: String,
    params: List[Param],
    result: Type,
    body: Expr
)

/** If it `isLent`, the function has to borrow the argument, also if it keeps it on some of its ways. It then makes
  * a reference of its own there. That pays off if it seldom does. Otherwise, `Counting` decides.
  */
final case class Param(name: String, tpe: Type, isLent: Boolean = false)

/** A function in `runtime.c`. It borrows its arguments, except those whose
  * indexes are in `takes`, and its result belongs to the caller. If it
  * `stops`, it ends the program and never returns. If it `waits`, the work
  * of a `Future` can be cancelled in it. What `effects` doesn't say has to be expected.
  */
final case class External(name: String, params: List[Type], result: Type, takes: Set[Int] = Set.empty, stops: Boolean = false, effects: Set[Effect] = Set.empty):
  def waits: Boolean = effects(Effect.Waits) || effects(Effect.WaitsForParts)

/** What is known about a function in C. The library declares it with its name, as in
  * `_native("local", "ends")`. Without any, the compiler expects that others can notice when
  * and where it runs, and that it can stop the program or run forever.
  */
enum Effect(val word: String):
  /** It changes only what it gets, and what each thread has for itself. So nobody can notice when and on which thread it runs. */
  case Local extends Effect("local")

  /** It always comes back, whatever it gets. */
  case Ends extends Effect("ends")

  /** It comes back if it gets what the library gives it. */
  case Runs extends Effect("runs")

  /** The work of a `Future` can be cancelled in it. */
  case Waits extends Effect("waits")

  /** The same, but with the lock of a `Shared` it never waits, because the work then stays on one thread. */
  case WaitsForParts extends Effect("waits for parts")

  /** It takes over a `_Task` and its state, and runs them on some thread. */
  case Starts extends Effect("starts")

enum Type:
  case Bool, Int8, Int16, Int32, Int64, Float16, Float32, Float64

  /** The data that the program's layout with this name describes. */
  case Data(name: String)

  /** A counted reference to elements that lie next to each other on the heap.
    * Everything that refers to an array sees its changes.
    */
  case Array(element: Type)

  /** A counted reference to text in UTF-8, which never changes while something else refers to it. */
  case Text

  /** A reference that doesn't keep the boxed data of this layout alive, and that
    * tells whether the data still exists. The reference itself is counted.
    */
  case Weak(layout: String)

  /** A type with a single value, for code that only has an effect. It takes no space. */
  case Unit

  def isWhole: Boolean = this == Int8 || this == Int16 || this == Int32 || this == Int64
  def isDecimal: Boolean = this == Float16 || this == Float32 || this == Float64
  def isNumber: Boolean = isWhole || isDecimal

enum Expr:
  case UnitConst
  case BoolConst(value: Boolean)
  case Int32Const(value: Int)
  case IntConst(value: Long)
  case Float32Const(value: Float)
  case Float64Const(value: Double)

  /** Reads a parameter, or what `Let` or `LetMutable` bound. */
  case Local(name: String)

  /** Reads one of the program's globals. This is a place, like a `Local`. */
  case Global(name: String, tpe: Type)

  /** Evaluates `value`, then `body` with `name` bound to the result. */
  case Let(name: String, value: Expr, body: Expr)

  /** Like `Let`, but `body` can give `name` a new value with `Assign`. */
  case LetMutable(name: String, value: Expr, body: Expr)
  case Assign(name: String, value: Expr)

  /** Evaluates `first`, ignores its result, then evaluates `second`. */
  case Then(first: Expr, second: Expr)

  /** Evaluates only the branch that `condition` selects. */
  case If(condition: Expr, thenBranch: Expr, elseBranch: Expr)

  /** Evaluates `body` for as long as `condition` is true. The result is `Unit`. `place` is where the source has this loop, for a `Report`. */
  case While(condition: Expr, body: Expr)(val place: Option[Place] = None)

  /** Evaluates `left` before `right`. */
  case Binary(op: BinaryOp, left: Expr, right: Expr)

  /** Like the wrapping operation on whole numbers, but stops the program with
    * `message` if the exact result does not fit.
    */
  case Checked(op: CheckedOp, left: Expr, right: Expr, message: String)

  /** Turns one number type into another. Whole numbers are cut to their lowest
    * bits. Decimal numbers lose their fraction when they become whole numbers,
    * and go to the closest whole number if they are out of range, or to 0 if
    * they are not a number. With `isUnsigned`, all bits of a whole number count
    * for its value, so that it is never below 0. If such a number is the
    * result, everything below 0 becomes 0.
    */
  case Convert(value: Expr, to: Type, isUnsigned: Boolean = false)

  /** Evaluates `args` from first to last. */
  case Call(function: String, args: List[Expr])

  /** Data holding the given fields, which are evaluated from first to last. */
  case Make(layout: String, caseIndex: Int, fields: List[Expr])

  /** Reads a field of data that has the given case. `place` is a `Local`, a
    * `Global` or another `Field`, so that a path of fields is read without counting the
    * references along it.
    */
  case Field(place: Expr, caseIndex: Int, index: Int)

  /** Reads a field that `Store` can change, of boxed data. The result is not a
    * place, because the field can get another value while the result is in use.
    */
  case Load(place: Expr, caseIndex: Int, index: Int)

  /** Evaluates `value` and writes it to a field of the boxed data at `place`,
    * which everything that refers to the data sees. Such a field must only be
    * read with `Load`.
    */
  case Store(place: Expr, caseIndex: Int, index: Int, value: Expr)

  /** An array with room for `capacity` elements, an `Int32` that is not negative.
    * If `isFull` is set, it has that many elements, and each one must be set
    * before it is read. Such elements must not hold references. Otherwise it is
    * empty, and `Append` adds the elements.
    */
  case NewArray(element: Type, capacity: Expr, isFull: Boolean)

  /** Evaluates `value` and adds it to the array in the mutable local `name`,
    * which must hold the only reference to it.
    */
  case Append(name: String, value: Expr)

  /** Reads an element of the array at `place`. The index must be in range. Like `Load`, this is not a place.
    * If it `isSteady`, nothing can change the array for as long as something refers to what `place` starts from.
    * `Counting` can then borrow the element.
    */
  case Element(place: Expr, index: Expr)(val isSteady: Boolean = false)

  /** Evaluates `index` and `value`, and changes an element of the array at `place`. */
  case SetElement(place: Expr, index: Expr, value: Expr)

  /** Like `Append`, for an array in a field that `Store` can change. */
  case AppendTo(place: Expr, caseIndex: Int, index: Int, value: Expr)

  /** Moves an element out of the array at `place`. After that, the element must
    * be written with `Put` or cut off with `Resize` before anything reads it.
    */
  case Take(place: Expr, index: Expr)

  /** Moves `value` into an element that was taken or that `Resize` has added. */
  case Put(place: Expr, index: Expr, value: Expr)

  /** Changes the number of elements of the array at `place`, up to its capacity.
    * It neither frees the elements that this cuts off nor sets those that it adds.
    */
  case Resize(place: Expr, length: Expr)

  /** Whether the only reference to the array or the boxed data at `place` is the one that is read here. */
  case IsOnly(place: Expr)

  /** The address of the boxed data at `place`, as an `Int64`. */
  case AddressOf(place: Expr)

  /** Which of the 16 bytes that start with the element at `index` equal the lowest
    * byte of `byte`, for an array of `Int64`. The first byte decides the lowest bit
    * of the result.
    */
  case MatchingBytes(place: Expr, index: Expr, byte: Expr)

  /** The number of zeros below the lowest 1 in an `Int32`, which must not be 0. */
  case TrailingZeros(value: Expr)

  /** A weak reference to the observed data at `place`. */
  case WeakTo(place: Expr)

  /** A weak reference to nothing. */
  case WeakToNothing(layout: String)

  /** Whether the data that the weak reference at `place` refers to still exists. */
  case Exists(place: Expr)

  /** The data that the weak reference at `place` refers to, which must still exist. This is not a place. */
  case Strong(place: Expr)

  /** The bits of a `Float64`, as an `Int64`. */
  case Bits(value: Expr)

  /** The number of elements of an array, or of characters in a text, as an `Int32`. */
  case Length(place: Expr)

  /** The number of bytes in the text at `place`, as an `Int32`. */
  case ByteLength(place: Expr)

  /** One byte of the text at `place`, from 0 to 255, as an `Int32`. The index must be in range. */
  case ByteAt(place: Expr, index: Expr)
  case TextConst(value: String)

  /** Whether the places `left` and `right` hold references to the same boxed data. */
  case Same(left: Expr, right: Expr)

  /** The index of the case that the data at `place` has, as an `Int32`. */
  case CaseOf(place: Expr)

  /** Ends the function with the result `value`. `tpe` is the type that the
    * surroundings expect here. `jez.core.Exits` removes this.
    */
  case Return(value: Expr, tpe: Type)

  /** Evaluates `value` and adds one to the count of each reference in it.
    * `jez.core.Counting` inserts this, `Drop` and `Open`.
    */
  case Keep(value: Expr)

  /** Gives up the references in `value`, and frees the data that nothing refers to any more. */
  case Drop(value: Expr)

  /** Gives up the data in the local `data`, which has the given case, and
    * evaluates `body` with some of its fields bound to names. Each name comes
    * with the index of its field. This saves counting: if nothing else refers
    * to the data, its fields simply move to their names. With `room`, the memory
    * of the data then gets that name instead of being freed. `jez.core.Reuse`
    * adds that, `MakeIn` and `FreeRoom`.
    */
  case Open(data: String, caseIndex: Int, names: List[(String, Int)], body: Expr, room: Option[String] = None)

  /** Like `Make`, but uses the memory with the name `room`, if there is any. It has the right size. With `isSame`, it still
    * holds data of the same case, and the fields in `unchanged` still have their values.
    */
  case MakeIn(room: String, layout: String, caseIndex: Int, fields: List[Expr], isSame: Boolean, unchanged: Set[Int])

  /** Frees the memory with the name `room`, if there is any. It has `size` bytes. */
  case FreeRoom(room: String, size: Int)

  /** Writes a number or a `Bool` to the standard output, as text. With `isUnsigned`, all bits of a whole number count for its value. */
  case Write(value: Expr, isUnsigned: Boolean = false)
  case WriteText(text: String)

  /** Writes 8 hexadecimal digits that tell the boxed data at `place` apart from other data that exists at the time. */
  case WriteIdentity(place: Expr)

  /** Lets other threads use the value at `place` and everything that it refers to, from now on. */
  case Share(place: Expr)

  /** Ends the program with status 1, after writing `message` to the standard
    * error. Its type is `Unit`, so that it can stand in a branch without a result.
    */
  case Stop(message: String)

  /** Like `Stop`, for an index that is out of range. The message goes on with the index and the size, both `Int32`. */
  case StopAtIndex(message: String, index: Expr, size: Expr)

  /** The expressions directly inside this one, in the order in which they are written here. */
  def parts: List[Expr] =
    productIterator.flatMap {
      case part: Expr    => List(part)
      case many: List[?] => many.collect { case part: Expr => part }
      case _             => Nil
    }.toList

  /** The same expression with each of its `parts` changed. */
  def mapParts(change: Expr => Expr): Expr = this match
    case Let(name, value, body)               => Let(name, change(value), change(body))
    case LetMutable(name, value, body)        => LetMutable(name, change(value), change(body))
    case Assign(name, value)                  => Assign(name, change(value))
    case Then(first, second)                  => Then(change(first), change(second))
    case If(condition, yes, no)               => If(change(condition), change(yes), change(no))
    case loop @ While(condition, body)        => While(change(condition), change(body))(loop.place)
    case Binary(op, left, right)              => Binary(op, change(left), change(right))
    case Checked(op, left, right, message)    => Checked(op, change(left), change(right), message)
    case Convert(value, to, isUnsigned)       => Convert(change(value), to, isUnsigned)
    case Call(name, args)                     => Call(name, args.map(change))
    case Make(name, caseIndex, fields)        => Make(name, caseIndex, fields.map(change))
    case Field(place, caseIndex, index)       => Field(change(place), caseIndex, index)
    case Load(place, caseIndex, index)        => Load(change(place), caseIndex, index)
    case Store(place, caseIndex, index, value) => Store(change(place), caseIndex, index, change(value))
    case NewArray(element, capacity, isFull)  => NewArray(element, change(capacity), isFull)
    case Append(name, value)                  => Append(name, change(value))
    case element @ Element(place, index)      => Element(change(place), change(index))(element.isSteady)
    case SetElement(place, index, value)      => SetElement(change(place), change(index), change(value))
    case AppendTo(place, caseIndex, index, value) => AppendTo(change(place), caseIndex, index, change(value))
    case Take(place, index)                   => Take(change(place), change(index))
    case Put(place, index, value)             => Put(change(place), change(index), change(value))
    case Resize(place, length)                => Resize(change(place), change(length))
    case IsOnly(place)                        => IsOnly(change(place))
    case AddressOf(place)                     => AddressOf(change(place))
    case MatchingBytes(place, index, byte)    => MatchingBytes(change(place), change(index), change(byte))
    case TrailingZeros(value)                 => TrailingZeros(change(value))
    case WeakTo(place)                        => WeakTo(change(place))
    case Exists(place)                        => Exists(change(place))
    case Strong(place)                        => Strong(change(place))
    case Bits(value)                          => Bits(change(value))
    case Length(place)                        => Length(change(place))
    case ByteLength(place)                    => ByteLength(change(place))
    case ByteAt(place, index)                 => ByteAt(change(place), change(index))
    case Same(left, right)                    => Same(change(left), change(right))
    case CaseOf(place)                        => CaseOf(change(place))
    case Return(value, tpe)                   => Return(change(value), tpe)
    case Keep(value)                          => Keep(change(value))
    case Drop(value)                          => Drop(change(value))
    case Open(data, caseIndex, names, body, room) => Open(data, caseIndex, names, change(body), room)
    case MakeIn(room, name, caseIndex, fields, isSame, unchanged) => MakeIn(room, name, caseIndex, fields.map(change), isSame, unchanged)
    case Write(value, isUnsigned)             => Write(change(value), isUnsigned)
    case WriteIdentity(place)                 => WriteIdentity(change(place))
    case Share(place)                         => Share(change(place))
    case StopAtIndex(message, index, size)    => StopAtIndex(message, change(index), change(size))
    case UnitConst | BoolConst(_) | Int32Const(_) | IntConst(_) | Float32Const(_) | Float64Const(_) | TextConst(_) | Local(_) |
        _: Expr.Global | WeakToNothing(_) | WriteText(_) | Stop(_) | FreeRoom(_, _) =>
      this

/** Operations on two values of the same type. The names spell out the exact
  * behavior (wrapping on overflow, signed comparison), so jez's own operators
  * can be mapped to these or to others added later.
  */
enum BinaryOp(val accepts: Type => Boolean, val isComparison: Boolean = false):
  case WrappingAdd extends BinaryOp(_.isWhole)
  case WrappingSub extends BinaryOp(_.isWhole)
  case WrappingMul extends BinaryOp(_.isWhole)

  /** Rounds towards zero. The right operand must not be 0. */
  case WrappingDiv extends BinaryOp(_.isWhole)

  /** Has the sign of the left operand. The right operand must not be 0. */
  case Rem extends BinaryOp(_.isWhole)

  /** All bits of both operands count for their value. The right one must not be 0. */
  case UnsignedDiv extends BinaryOp(_.isWhole)
  case UnsignedRem extends BinaryOp(_.isWhole)
  case And extends BinaryOp(_.isWhole)
  case Or extends BinaryOp(_.isWhole)
  case Xor extends BinaryOp(_.isWhole)

  /** Shifts use only the lowest 5 or 6 bits of the right operand, so that they can't exceed the size of the type. */
  case ShiftLeft extends BinaryOp(_.isWhole)
  case SignedShiftRight extends BinaryOp(_.isWhole)
  case UnsignedShiftRight extends BinaryOp(_.isWhole)
  case DecimalAdd extends BinaryOp(_.isDecimal)
  case DecimalSub extends BinaryOp(_.isDecimal)
  case DecimalMul extends BinaryOp(_.isDecimal)
  case DecimalDiv extends BinaryOp(_.isDecimal)
  case DecimalRem extends BinaryOp(_.isDecimal)
  case Equal extends BinaryOp(t => t.isWhole || t == Type.Bool, isComparison = true)
  case NotEqual extends BinaryOp(t => t.isWhole || t == Type.Bool, isComparison = true)
  case SignedLess extends BinaryOp(_.isWhole, isComparison = true)
  case SignedLessOrEqual extends BinaryOp(_.isWhole, isComparison = true)
  case SignedGreater extends BinaryOp(_.isWhole, isComparison = true)
  case SignedGreaterOrEqual extends BinaryOp(_.isWhole, isComparison = true)
  case UnsignedLess extends BinaryOp(_.isWhole, isComparison = true)

  /** Decimal comparisons are false when an operand is not a number, except `DecimalNotEqual`. */
  case DecimalEqual extends BinaryOp(_.isDecimal, isComparison = true)
  case DecimalNotEqual extends BinaryOp(_.isDecimal, isComparison = true)
  case DecimalLess extends BinaryOp(_.isDecimal, isComparison = true)
  case DecimalLessOrEqual extends BinaryOp(_.isDecimal, isComparison = true)
  case DecimalGreater extends BinaryOp(_.isDecimal, isComparison = true)
  case DecimalGreaterOrEqual extends BinaryOp(_.isDecimal, isComparison = true)

enum CheckedOp:
  case Add, Sub, Mul, UnsignedAdd, UnsignedSub, UnsignedMul
