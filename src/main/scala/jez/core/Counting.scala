package jez.core

import java.util.IdentityHashMap

import scala.collection.mutable

/** Makes a program count the references to its boxed data, by inserting `Keep`,
  * `Drop` and `Open`. Until then, reading a local simply copies the value.
  *
  * Each expression hands its result over to whoever uses it. A local owns its
  * value and hands it over at its last use, so data is freed as early as
  * possible, and a value that is used once is never counted. `LetMutable`
  * locals keep their value until they get another one or go out of scope. So do
  * locals that lead to data with weak references or with an `ending`. Otherwise, the program could
  * see when the last use was. Names that start with a dot are not from the
  * source, so they don't count for this.
  *
  * A function takes over some of its arguments and only borrows the others.
  * Borrowed data stays alive during the call, because the caller holds it, so
  * the function and the names it gives to parts of the data don't count at all.
  *
  * Locals that hold references must have names that are unique in their function.
  */
object Counting:

  def insert(original: Program): Program =
    val parting = Parting(original, Ownership(original).isObserved)
    val program = original.copy(functions = original.functions.map(parting.change))
    val ownership = Ownership(program)
    // A new ownership decision changes how the callee binds its parameters
    // and how its direct callers pass arguments. Keep the original visit order
    // within each round, including for mutually recursive calls.
    def count(f: Function): Function = FunctionCounting(program, ownership, parting, f).insert()
    var result = program.functions.map(count)
    while ownership.changed.nonEmpty do
      val revisit = ownership.changed.toSet
      ownership.changed.clear()
      result = result.map(f => if revisit(f.name) then count(ownership.original(f.name)) else f)
    program.copy(functions = result.map { function =>
      val params = function.params.zipWithIndex.map((param, index) => param.copy(isLent = program.isCounted(param.tpe) && !ownership.takes(function.name, index)))
      function.copy(params = params)
    })

/** Knows which parameters functions take over. All others are borrowed. */
private final class Ownership(program: Program):
  private val taken = mutable.Set.from((for external <- program.externals; index <- external.takes yield external.name -> index) ++ program.taskRunner.map(_ -> 0))
  private val externals = program.externals.map(e => e.name -> e).toMap
  private val byName = program.functions.map(f => f.name -> f).toMap
  private val reachable = mutable.Map.empty[String, Set[String]]

  val changed = mutable.Set.empty[String]
  def original(name: String): Function = byName(name)
  def takes(function: String, param: Int): Boolean = taken(function -> param)

  /** Whether the function promises to borrow it. */
  def isLent(function: String, param: Int): Boolean = byName.get(function).exists(_.params(param).isLent)
  def take(function: String, param: Int): Unit =
    if !isLent(function, param) && taken.add(function -> param) then
      changed += function
      changed ++= callers.getOrElse(function, Nil)
  def result(function: String): Type = externals.get(function).fold(byName(function).result)(_.result)
  def isExternal(function: String): Boolean = externals.contains(function)

  val quickTypes: QuickTypes = QuickTypes(program)

  /** Whether giving up a value of this type can free data that a weak reference refers to. */
  def isObserved(tpe: Type): Boolean = tpe match
    case Type.Data(name)     => observed(name)
    case Type.Array(element) => isObserved(element)
    case _                   => false

  private lazy val observed: Set[String] =
    def dataIn(tpe: Type): Option[String] = tpe match
      case Type.Data(name)     => Some(name)
      case Type.Array(element) => dataIn(element)
      case _                   => None
    val users = program.layouts.flatMap(layout => layout.cases.flatten.flatMap(dataIn).map(_ -> layout.name)).groupMap(_._1)(_._2)
    Ownership.closure(program.layouts.filter(layout => layout.isObserved || layout.ending.isDefined).map(_.name), users)

  /** The functions that may change which references some array or object holds. */
  private lazy val noisy: Set[String] =
    def isNoisy(function: Function): Boolean =
      val locals = quickTypes.localsOf(function)
      def find(expr: Expr): Boolean = quickTypes.changesReferences(expr, locals.get) || expr.parts.exists(find)
      find(function.body)
    Ownership.closure(program.functions.filter(isNoisy).map(_.name), callers)

  /** Whether everything that is alive during a call of the function still holds the same references after it. */
  def isQuiet(function: String): Boolean = !noisy(function)

  private val usingField = mutable.Map.empty[(String, Int), Set[String]]
  private lazy val callers = program.functions.flatMap(f => Ownership.callees(f.body).map(_ -> f.name)).groupMap(_._1)(_._2)

  /** Whether a call of the function can read or change this field of some object. */
  def usesField(function: String, layout: String, index: Int): Boolean =
    usingField.getOrElseUpdate((layout, index), {
      def isUsing(function: Function): Boolean =
        lazy val locals = quickTypes.localsOf(function)
        def find(expr: Expr): Boolean = Ownership.usesField(expr, layout, index, name => locals.get(name), quickTypes) || expr.parts.exists(find)
        find(function.body)
      Ownership.closure(program.functions.filter(isUsing).map(_.name), callers)
    })(function)

  /** Whether a call of `from` can lead to a call of `to`. */
  def leadsTo(from: String, to: String): Boolean =
    !isExternal(from) && reachable.getOrElseUpdate(from, {
      val found = mutable.Set.empty[String]
      val waiting = mutable.Queue(from)
      while waiting.nonEmpty do
        for callee <- Ownership.callees(byName(waiting.dequeue()).body) if byName.contains(callee) && found.add(callee) do
          waiting.enqueue(callee)
      found.toSet
    })(to)

private object Ownership:

  /** Whether an expression itself, and not one inside it, reads or changes a field of objects with the layout. */
  def usesField(expr: Expr, layout: String, index: Int, locals: String => Option[Type], types: QuickTypes): Boolean =
    def isIn(place: Expr, field: Int) = field == index && types.of(place, locals).forall(_ == Type.Data(layout))
    expr match
      case Expr.Load(place, _, field)        => isIn(place, field)
      case Expr.Store(place, _, field, _)    => isIn(place, field)
      case Expr.AppendTo(place, _, field, _) => isIn(place, field)
      case _                                 => false

  /** Everything that can be reached from `start` over `next`, and `start` itself. */
  private def closure(start: List[String], next: Map[String, List[String]]): Set[String] =
    val found = mutable.Set.from(start)
    val waiting = mutable.Queue.from(found)
    while waiting.nonEmpty do for other <- next.getOrElse(waiting.dequeue(), Nil) if found.add(other) do waiting.enqueue(other)
    found.toSet

  /** The functions that an expression calls. */
  def callees(expr: Expr): Set[String] =
    val result = mutable.Set.empty[String]
    def visit(part: Any): Unit = part match
      case Expr.Call(name, args) =>
        result += name
        args.foreach(visit)
      case expr: Expr     => expr.productIterator.foreach(visit)
      case parts: List[?] => parts.foreach(visit)
      case _              => ()
    visit(expr)
    result.toSet

private final class FunctionCounting(program: Program, ownership: Ownership, parting: Parting, function: Function):

  /** `owned` holds the locals that the expression reads and that hand over
    * their value at their last use. `changed` holds the locals that it assigns to.
    */
  private case class Facts(tpe: Type, owned: Set[String], changed: Set[String])

  /** What a borrowed name stands for: a parameter, a part of one, or something
    * else that stays alive for as long as the name exists.
    */
  private case class Origin(param: Option[Int], isPart: Boolean)

  private val known = IdentityHashMap[Expr, Facts]()
  private val quiet = IdentityHashMap[Expr, Boolean]()
  private val localTypes = mutable.Map.empty[String, Type]
  private val mutableLocals = mutable.Set.empty[String]
  private val borrowed = mutable.Map.empty[String, Origin]

  /** The layouts of the data that the function creates. */
  private val created = mutable.Set.empty[String]
  private var temporaries = 0

  /** The names that `facts` is inside of, and those around the innermost loop there. */
  private var inScope = function.params.map(_.name).toSet
  private var aroundLoop = Set.empty[String]

  /** Also finds out which parameters the function should have taken over. */
  def insert(): Function =
    for (param, index) <- function.params.zipWithIndex do
      localTypes(param.name) = param.tpe
      if program.isCounted(param.tpe) && !ownership.takes(function.name, index) then
        borrowed(param.name) = Origin(Some(index), isPart = false)
    // `facts` finds the exact types later, but some questions come before that.
    localTypes ++= ownership.quickTypes.localsOf(function)
    val used = facts(function.body).owned
    val unused = function.params.map(_.name).filter(name => isOwned(name) && !used(name))
    val scoped = function.params.map(_.name).filter(isScoped)
    val body = count(function.body, Set.empty, isLast = scoped.isEmpty)
    function.copy(body = dropping(unused, if scoped.isEmpty then body else withTemporary(body)(dropping(scoped, _))))

  private def isCounted(expr: Expr): Boolean = program.isCounted(facts(expr).tpe)

  /** Whether a local gives up its value at its last use. */
  private def isOwned(name: String): Boolean =
    program.isCounted(localTypes(name)) && !mutableLocals(name) && !borrowed.contains(name) && !isScoped(name)

  /** Whether a local that never changes keeps its value until it goes out of scope. */
  private def isScoped(name: String): Boolean =
    !name.startsWith(".") && ownership.isObserved(localTypes(name)) && !mutableLocals(name) && !borrowed.contains(name)

  // Facts

  private def facts(expr: Expr): Facts =
    val found = known.get(expr)
    if found != null then found
    else
      val result = findFacts(expr)
      known.put(expr, result)
      result

  private def findFacts(expr: Expr): Facts =
    def all(tpe: Type, parts: Expr*): Facts =
      parts.map(facts).foldLeft(Facts(tpe, Set.empty, Set.empty)) { (sofar, part) =>
        Facts(tpe, sofar.owned ++ part.owned, sofar.changed ++ part.changed)
      }

    expr match
      case Expr.UnitConst       => all(Type.Unit)
      case Expr.BoolConst(_)    => all(Type.Bool)
      case Expr.Int32Const(_)   => all(Type.Int32)
      case Expr.IntConst(_)     => all(Type.Int64)
      case Expr.Float32Const(_) => all(Type.Float32)
      case Expr.Float64Const(_) => all(Type.Float64)
      case Expr.Local(name) =>
        Facts(localTypes(name), if isOwned(name) then Set(name) else Set.empty, Set.empty)
      case Expr.Global(_, tpe) => all(tpe)
      case Expr.Let(name, value, body) =>
        localTypes(name) = facts(value).tpe
        if isCounted(value) then
          for origin <- originOf(value) do borrowed(name) = origin
          if isHeld(value, body) then borrowed(name) = Origin(None, isPart = true)
        inScope += name
        val result = all(facts(body).tpe, value, body)
        inScope -= name
        result.copy(owned = facts(value).owned ++ (facts(body).owned - name))
      case Expr.LetMutable(name, value, body) =>
        localTypes(name) = facts(value).tpe
        mutableLocals += name
        if isCounted(value) && isWalk(name, value, body) then borrowed(name) = Origin(None, isPart = true)
        all(facts(body).tpe, value, body)
      case Expr.Assign(name, value) =>
        val result = all(Type.Unit, value)
        result.copy(changed = result.changed + name)
      case Expr.Then(first, second)         => all(facts(second).tpe, first, second)
      case Expr.If(condition, yes, no)      => all(facts(yes).tpe, condition, yes, no)
      case Expr.While(condition, body) =>
        val outside = aroundLoop
        aroundLoop = inScope
        val result = all(Type.Unit, condition, body)
        aroundLoop = outside
        result
      case Expr.Binary(op, left, right)     => all(if op.isComparison then Type.Bool else facts(left).tpe, left, right)
      case Expr.Checked(_, left, right, _)  => all(facts(left).tpe, left, right)
      case Expr.Convert(value, to, _)       => all(to, value)
      case Expr.TrailingZeros(value)        => all(Type.Int32, value)
      case Expr.Bits(value)                 => all(Type.Int64, value)
      case Expr.MatchingBytes(place, index, byte) => all(Type.Int32, place, index, byte)
      case Expr.Call(name, args)            => all(ownership.result(name), args*)
      case Expr.CaseOf(place)               => all(Type.Int32, place)
      case Expr.Write(value, _)             => all(Type.Unit, value)
      case Expr.WriteText(_) | Expr.Stop(_) => all(Type.Unit)
      case Expr.Make(name, _, fields) =>
        created += name
        all(Type.Data(name), fields*)
      case Expr.Field(place, caseIndex, index) => all(fieldType(place, caseIndex, index), place)
      case Expr.Load(place, caseIndex, index)  => all(fieldType(place, caseIndex, index), place)
      case Expr.Store(place, _, _, value)      => all(Type.Unit, place, value)
      case Expr.WriteIdentity(place)           => all(Type.Unit, place)
      case Expr.Share(place)                   => all(Type.Unit, place)
      case Expr.Same(left, right)              => all(Type.Bool, left, right)
      case Expr.NewArray(element, capacity, _) => all(Type.Array(element), capacity)
      case Expr.Append(name, value) =>
        val result = all(Type.Unit, value)
        result.copy(changed = result.changed + name)
      case Expr.Element(place, index) =>
        facts(place).tpe match
          case Type.Array(element) => all(element, place, index)
          case other               => throw IllegalArgumentException(s"$other has no elements")
      case Expr.SetElement(place, index, value)  => all(Type.Unit, place, index, value)
      case Expr.AppendTo(place, _, _, value)     => all(Type.Unit, place, value)
      case Expr.Take(place, index)               => all(facts(Expr.Element(place, index)()).tpe, place, index)
      case Expr.Put(place, index, value)         => all(Type.Unit, place, index, value)
      case Expr.Resize(place, length)            => all(Type.Unit, place, length)
      case Expr.WeakTo(place) =>
        val Type.Data(name) = facts(place).tpe: @unchecked
        all(Type.Weak(name), place)
      case Expr.WeakToNothing(layout) => all(Type.Weak(layout))
      case Expr.Exists(place)         => all(Type.Bool, place)
      case Expr.Strong(place) =>
        val Type.Weak(name) = facts(place).tpe: @unchecked
        all(Type.Data(name), place)
      case Expr.IsOnly(place)                    => all(Type.Bool, place)
      case Expr.AddressOf(place)                 => all(Type.Int64, place)
      case Expr.Length(place)                    => all(Type.Int32, place)
      case Expr.ByteLength(place)                => all(Type.Int32, place)
      case Expr.ByteAt(place, index)             => all(Type.Int32, place, index)
      case Expr.TextConst(_)                     => all(Type.Text)
      case Expr.StopAtIndex(_, index, size)      => all(Type.Unit, index, size)
      case Expr.Return(_, _)                     => stillReturns
      case _: (Expr.Keep | Expr.Drop | Expr.Open | Expr.MakeIn | Expr.FreeRoom) => alreadyCounted

  private def fieldType(place: Expr, caseIndex: Int, index: Int): Type = facts(place).tpe match
    case Type.Data(name) => program.layout(name).get.cases(caseIndex)(index)
    case other           => throw IllegalArgumentException(s"$other has no fields")

  private def stillReturns: Nothing = throw IllegalArgumentException("a function must end at its end")
  private def alreadyCounted: Nothing = throw IllegalArgumentException("references are already counted")

  /** Whether a mutable local only ever moves on to parts of what it holds, such
    * as the rest of a list. It then needs no references of its own, because
    * what it starts from keeps them all alive.
    */
  private def isWalk(name: String, start: Expr, body: Expr): Boolean =
    def isPart(value: Expr): Boolean = value match
      case Expr.Field(place, _, _) => place == Expr.Local(name) || isPart(place)
      case _                       => false
    def staysInside(expr: Expr): Boolean = expr match
      case Expr.Assign(`name`, value) => isPart(value)
      case Expr.Append(`name`, _)     => false
      case other                      => other.parts.forall(staysInside)
    def isFixed(place: Expr): Boolean = place match
      case Expr.Local(root)        => !mutableLocals(root) && localTypes.contains(root)
      case Expr.Global(_, _)       => true
      case Expr.Field(inner, _, _) => isFixed(inner)
      case _                       => false
    isFixed(start) && staysInside(body)

  /** Whether a name for `value` in `body` can do without counting, because
    * what `value` is read from keeps it alive. That goes for a constant, and
    * for something that can change if `body` changes no references.
    */
  private def isHeld(value: Expr, body: Expr): Boolean = value match
    case Expr.TextConst(_)                       => true
    case element @ Expr.Element(place, _) if element.isSteady && outlives(place) => true
    case Expr.Load(_, _, _) | Expr.Element(_, _) => isQuiet(body)
    // Data without memory of its own, such as the pair of a key and its value.
    case Expr.Make(name, _, fields) if !program.layout(name).exists(_.boxed) =>
      fields.exists(isCounted) && fields.forall {
        case field if isCounted(field)                               => originOf(field).exists(_.param.isEmpty)
        case Expr.Local(_) | Expr.Int32Const(_) | Expr.IntConst(_) | Expr.UnitConst => true
        case _                                                       => false
      }
    case _ => false

  /** Whether the current loop never gives up what the place starts from. Elsewhere, a
    * name for an element could keep the others alive for longer than the program needs them.
    */
  private def outlives(place: Expr): Boolean = place match
    case Expr.Local(name)        => !mutableLocals(name) && (borrowed.contains(name) || aroundLoop(name))
    case Expr.Global(_, _)       => true
    case Expr.Field(inner, _, _) => outlives(inner)
    case Expr.Load(inner, _, _)  => outlives(inner)
    case _                       => false

  private def isQuiet(expr: Expr): Boolean =
    def partsAre: Boolean = expr.productIterator.forall {
      case part: Expr     => isQuiet(part)
      case parts: List[?] => parts.forall { case part: Expr => isQuiet(part); case _ => true }
      case _              => true
    }
    def find: Boolean = expr match
      case Expr.Call(name, _)             => (ownership.isExternal(name) || ownership.isQuiet(name)) && partsAre
      case Expr.Assign(name, _)           => localTypes.get(name).exists(!program.isCounted(_)) && partsAre
      case _                              => !ownership.quickTypes.changesReferences(expr, localTypes.get) && partsAre
    val found = quiet.get(expr)
    if quiet.containsKey(expr) then found
    else
      val result = find
      quiet.put(expr, result)
      result

  /** Where the value at a place is borrowed from, if it is. */
  private def originOf(place: Expr): Option[Origin] = place match
    case Expr.Local(name)        => borrowed.get(name)
    case Expr.Global(_, _)       => Some(Origin(None, isPart = false))
    case Expr.Field(inner, _, _) => originOf(inner).map(_.copy(isPart = true))
    case _                       => None

  private def isPlace(expr: Expr): Boolean = expr match
    case Expr.Local(_) | Expr.Global(_, _) | Expr.Field(_, _, _) | Expr.TextConst(_) => true
    case _                                                                          => false

  // Counting

  /** Borrowed data has to be kept when something wants to own it. */
  private def keepBorrowed(place: Expr): Unit =
    for origin <- originOf(place); index <- origin.param do
      // Taking a parameter over costs nothing then. For a part of it, it pays
      // off when the function builds the same kind of data, since the old data
      // is often not needed any more.
      val isWorthTaking = !origin.isPart || (function.params(index).tpe match
        case Type.Data(name) => created(name)
        case _               => false
      )
      if isWorthTaking then ownership.take(function.name, index)

  /** `after` holds the locals that are still needed after the expression. The
    * result gives up all others that the expression reads. `isLast` is true if
    * the function returns the expression's result right away.
    */
  private def count(expr: Expr, after: Set[String], isLast: Boolean = false): Expr = expr match
    case Expr.Local(name) =>
      if !isCounted(expr) || isOwned(name) && !after(name) then expr
      else
        keepBorrowed(expr)
        Expr.Keep(expr)

    // The program holds a reference to what is in a global until it ends.
    case Expr.Global(_, _) => if isCounted(expr) then Expr.Keep(expr) else expr
    case Expr.TextConst(_) | Expr.WeakToNothing(_) => Expr.Keep(expr)
    case Expr.WeakTo(place) => finishing(place, after, expr)

    case element @ Expr.Element(place, index) =>
      val read = Expr.Element(place, count(index, after ++ facts(place).owned))(element.isSteady)
      finishing(place, after, if isCounted(expr) then Expr.Keep(read) else read)
    case Expr.MatchingBytes(place, index, byte) =>
      val held = after ++ facts(place).owned
      finishing(place, after, two(index, byte, held)(Expr.MatchingBytes(place, _, _)))
    case Expr.ByteAt(place, index) =>
      finishing(place, after, Expr.ByteAt(place, count(index, after ++ facts(place).owned)))

    case Expr.SetElement(place, index, value) =>
      val held = after ++ facts(place).owned
      val countedIndex = count(index, held ++ facts(value).owned)
      val countedValue = count(value, held)
      val changed =
        if !isCounted(value) then Expr.SetElement(place, countedIndex, countedValue)
        else
          withTemporary(countedIndex) { at =>
            withTemporary(countedValue) { replacement =>
              withTemporary(Expr.Element(place, at)()) { old =>
                Expr.Then(Expr.SetElement(place, at, replacement), Expr.Drop(old))
              }
            }
          }
      finishing(place, after, changed)

    case Expr.AppendTo(place, caseIndex, index, value) =>
      finishing(place, after, Expr.AppendTo(place, caseIndex, index, count(value, after ++ facts(place).owned)))
    case Expr.Take(place, index) =>
      finishing(place, after, Expr.Element(place, count(index, after ++ facts(place).owned))())
    case Expr.Put(place, index, value) =>
      val held = after ++ facts(place).owned
      finishing(place, after, Expr.SetElement(place, count(index, held ++ facts(value).owned), count(value, held)))
    case Expr.Resize(place, length) =>
      finishing(place, after, Expr.Resize(place, count(length, after ++ facts(place).owned)))

    case Expr.Append(name, value)                => Expr.Append(name, count(value, after))
    case Expr.NewArray(element, capacity, isFull) => Expr.NewArray(element, count(capacity, after), isFull)
    case Expr.StopAtIndex(message, index, size)  => two(index, size, after)(Expr.StopAtIndex(message, _, _))

    case Expr.Field(_, _, _) | Expr.Load(_, _, _) | Expr.CaseOf(_) | Expr.Same(_, _) | Expr.WriteIdentity(_) | Expr.Share(_) | Expr.Length(_) |
        Expr.ByteLength(_) | Expr.IsOnly(_) | Expr.AddressOf(_) | Expr.Exists(_) | Expr.Strong(_) =>
      val finished = facts(expr).owned -- after
      val read =
        if isCounted(expr) then
          keepBorrowed(expr)
          Expr.Keep(expr)
        else expr
      if finished.isEmpty then read
      else withTemporary(read)(result => dropping(finished, result))

    case Expr.Store(place @ Expr.Local(_), caseIndex, index, value) if canMoveOut(place, caseIndex, index, value) =>
      // As in `Assign`, the new value can use up the old one. Nothing reads the field in the meantime.
      val old = newTemporary()
      localTypes(old) = facts(value).tpe
      val next = parted(replacing(value, Expr.Load(place, caseIndex, index), Expr.Local(old)), old)
      val held = after ++ facts(place).owned
      finishing(place, after, Expr.Let(old, Expr.Load(place, caseIndex, index), Expr.Store(place, caseIndex, index, count(next, held))))

    case Expr.Store(place, caseIndex, index, value) =>
      val counted = count(value, after ++ facts(place).owned)
      val stored =
        if !isCounted(value) then Expr.Store(place, caseIndex, index, counted)
        else
          withTemporary(counted) { replacement =>
            // Without a `Keep`, this takes the old reference out of the field.
            withTemporary(Expr.Load(place, caseIndex, index)) { old =>
              Expr.Then(Expr.Store(place, caseIndex, index, replacement), Expr.Drop(old))
            }
          }
      val finished = facts(place).owned -- after
      if finished.isEmpty then stored else Expr.Then(stored, dropping(finished, Expr.UnitConst))

    case Expr.Let(name, value, body) if borrowed.contains(name) =>
      value match
        case element @ Expr.Element(place, index) =>
          val held = after ++ facts(place).owned
          val read = Expr.Element(place, count(index, held ++ facts(body).owned))(element.isSteady)
          Expr.Let(name, read, finishing(place, after, count(body, held)))
        case Expr.Load(place, _, _) => Expr.Let(name, value, finishing(place, after, count(body, after ++ facts(place).owned)))
        case _                      => Expr.Let(name, value, count(body, after, isLast))

    case Expr.Let(name, value, body) if isScoped(name) =>
      val counted = count(body, after)
      Expr.Let(name, count(value, after ++ facts(body).owned), withTemporary(counted)(result => dropping(Set(name), result)))

    case let: Expr.Let =>
      opening(let, after, isLast).orElse(later(let).map(count(_, after, isLast))).getOrElse {
        val Expr.Let(name, value, body) = let
        val isUnused = isCounted(value) && !facts(body).owned(name)
        // A field that a pattern names and nothing uses.
        if isUnused && isPlace(value) then
          dropping(facts(value).owned -- after -- facts(body).owned, count(body, after, isLast))
        else
          Expr.Let(
            name,
            count(value, after ++ (facts(body).owned - name)),
            dropping(if isUnused then Set(name) else Set.empty, count(body, after, isLast))
          )
      }

    case Expr.LetMutable(name, value, body) if borrowed.contains(name) =>
      Expr.LetMutable(name, value, finishing(value, after, count(body, after ++ facts(value).owned)))
    case Expr.Assign(name, _) if borrowed.contains(name) => expr

    case Expr.LetMutable(name, value, body) =>
      val counted = count(body, after, isLast && !isCounted(value))
      Expr.LetMutable(
        name,
        count(value, after ++ facts(body).owned),
        if isCounted(value) then withTemporary(counted)(result => dropping(Set(name), result)) else counted
      )

    case Expr.Assign(name, value) =>
      lazy val counted = count(value, after)
      if !isCounted(value) then Expr.Assign(name, counted)
      else if Parting.reads(value, name) && !facts(value).changed(name) then
        // The old value isn't needed after this, so the new one can use it up.
        // In `tree = insert(tree, 1)`, that lets `insert` have the only reference.
        val old = newTemporary()
        localTypes(old) = localTypes(name)
        val next = parted(Parting.reading(value, name, old), old)
        Expr.Let(old, Expr.Local(name), Expr.Assign(name, count(next, after)))
      else
        withTemporary(counted) { replacement =>
          withTemporary(Expr.Local(name))(old => Expr.Then(Expr.Assign(name, replacement), Expr.Drop(old)))
        }

    case Expr.Then(first, second) =>
      val counted = count(first, after ++ facts(second).owned)
      Expr.Then(if isCounted(first) then Expr.Drop(counted) else counted, count(second, after, isLast))

    case Expr.If(condition, yes, no) =>
      val both = facts(yes).owned ++ facts(no).owned
      def branch(tree: Expr): Expr = dropping(both -- facts(tree).owned -- after, count(tree, after, isLast))
      Expr.If(count(condition, after ++ both), branch(yes), branch(no))

    case original @ Expr.While(condition, body) =>
      // The next round needs the same locals again, so only the end of the loop gives them up.
      val all = facts(condition).owned ++ facts(body).owned
      val counted = count(body, after ++ all)
      val loop = Expr.While(count(condition, after ++ all), if isCounted(body) then Expr.Drop(counted) else counted)(original.place)
      val finished = all -- after
      if finished.isEmpty then loop else Expr.Then(loop, dropping(finished, Expr.UnitConst))

    case Expr.Binary(op, left, right)           => two(left, right, after)(Expr.Binary(op, _, _))
    case Expr.Checked(op, left, right, message) => two(left, right, after)(Expr.Checked(op, _, _, message))
    case Expr.Convert(value, to, isUnsigned)    => Expr.Convert(count(value, after), to, isUnsigned)
    case Expr.TrailingZeros(value)              => Expr.TrailingZeros(count(value, after))
    case Expr.Bits(value)                       => Expr.Bits(count(value, after))
    case Expr.Write(value, isUnsigned)          => Expr.Write(count(value, after), isUnsigned)
    case Expr.Call(name, args)                  => call(name, args, after, isLast)
    case Expr.Make(name, caseIndex, fields)     => Expr.Make(name, caseIndex, sequence(fields, after))
    case Expr.Return(_, _)                      => stillReturns
    case _: (Expr.Keep | Expr.Drop | Expr.Open | Expr.MakeIn | Expr.FreeRoom) => alreadyCounted
    case Expr.UnitConst | Expr.BoolConst(_) | Expr.Int32Const(_) | Expr.IntConst(_) | Expr.Float32Const(_) |
        Expr.Float64Const(_) | Expr.WriteText(_) | Expr.Stop(_) =>
      expr

  /** Turns names for the fields of a local, one after the other, into an `Open`
    * if the local is not needed after them.
    */
  private def opening(let: Expr.Let, after: Set[String], isLast: Boolean): Option[Expr] = let.value match
    case Expr.Field(Expr.Local(data), caseIndex, _) if isOwned(data) && !after(data) =>
      def fields(expr: Expr): (List[(String, Int)], Expr) = expr match
        case Expr.Let(name, Expr.Field(Expr.Local(`data`), `caseIndex`, index), body) =>
          val (others, rest) = fields(body)
          ((name, index) :: others, rest)
        case rest => (Nil, rest)
      val (names, body) = fields(let)
      val isDistinct = names.map(_._2).distinct.length == names.length
      Option.when(isDistinct && !facts(body).owned(data)) {
        val scoped = names.map(_._1).filter(isScoped)
        val used = names.filter((name, _) => !program.isCounted(localTypes(name)) || facts(body).owned(name) || scoped.contains(name))
        val counted = count(body, after, isLast && scoped.isEmpty)
        Expr.Open(data, caseIndex, used, if scoped.isEmpty then counted else withTemporary(counted)(result => dropping(scoped, result)))
      }
    case _ => None

  /** Moves the name for a field into the branches that use it, if some other
    * branch still needs the data as a whole. The branches that don't can then
    * take the data apart. Reading the field later makes no difference, because
    * neither the local nor its data can change.
    */
  private def later(let: Expr.Let): Option[Expr] =
    def isUsedIn(expr: Expr): Boolean = facts(expr).owned(let.name)
    def move(expr: Expr): Option[Expr] = expr match
      case Expr.Let(name, value, body) if isPlace(value) && !isUsedIn(value) => move(body).map(Expr.Let(name, value, _))
      case Expr.If(condition, yes, no) if !isUsedIn(condition) =>
        def branch(tree: Expr): Expr = if isUsedIn(tree) then Expr.Let(let.name, let.value, tree) else tree
        Some(Expr.If(condition, branch(yes), branch(no)))
      case _ => None
    let.value match
      case Expr.Field(Expr.Local(data), _, _) if isCounted(let.value) && isOwned(data) && facts(let.body).owned(data) =>
        move(let.body)
      case _ => None

  private def two(left: Expr, right: Expr, after: Set[String])(build: (Expr, Expr) => Expr): Expr =
    build(count(left, after ++ facts(right).owned), count(right, after))

  /** Counts expressions that are evaluated from first to last. */
  private def sequence(parts: List[Expr], after: Set[String]): List[Expr] =
    parts.foldRight((List.empty[Expr], after)) { case (part, (counted, needed)) =>
      (count(part, needed) :: counted, needed ++ facts(part).owned)
    }._1

  private def call(name: String, args: List[Expr], after: Set[String], isLast: Boolean): Expr =
    val lends = args.zipWithIndex.map((arg, index) => isCounted(arg) && !ownership.takes(name, index))
    if !lends.contains(true) then Expr.Call(name, sequence(args, after))
    else
      /** Whether the argument can be read where it is, without keeping it for the call. */
      def staysInPlace(index: Int): Boolean =
        val isStable = args(index) match
          case element @ Expr.Element(place, at) if element.isSteady => facts(at).owned.isEmpty
          case Expr.Element(place, at) => ownership.isQuiet(name) && isPlace(place) && facts(at).owned.isEmpty && args.drop(index + 1).forall(isQuiet)
          case Expr.Load(place, _, _)  => ownership.isQuiet(name) && args.drop(index + 1).forall(isQuiet)
          case other                   => isPlace(other)
        isStable && !args.drop(index + 1).exists(later => facts(later).changed.exists(isRootOf(_, args(index))))

      // What is lent has to live until the call is over.
      val lentInPlace = args.indices.filter(i => lends(i) && staysInPlace(i))
      val lentLocals = lentInPlace.flatMap(i => facts(args(i)).owned).toSet
      val counted = args.indices.foldRight((List.empty[Expr], after ++ lentLocals)) { case (index, (counted, needed)) =>
        val arg = args(index)
        if lentInPlace.contains(index) then
          val read = arg match
            case element @ Expr.Element(place, at) => Expr.Element(place, count(at, needed))(element.isSteady)
            case other                   => other
          (read :: counted, needed)
        else (count(arg, needed) :: counted, needed ++ facts(arg).owned)
      }._1
      val names = args.map(_ => newTemporary())
      val lentNames = names.zipWithIndex.collect { case (name, index) if lends(index) && !lentInPlace.contains(index) => name }
      val finished = (lentLocals -- after) ++ lentNames

      // Giving something up after the call would make a loop by recursion need more and more stack.
      if isLast && finished.nonEmpty && ownership.leadsTo(name, function.name) then
        for index <- args.indices if lends(index) do
          if lentNames.contains(names(index)) || (facts(args(index)).owned -- after).nonEmpty then
            if ownership.isLent(name, index) then throw IllegalArgumentException(s"'$name' calls itself, so it can't borrow its argument ${index + 1}")
            ownership.take(name, index)

      val result = Expr.Call(name, names.map(Expr.Local(_)))
      val complete = if finished.isEmpty then result else withTemporary(result)(value => dropping(finished, value))
      names.zip(counted).foldRight(complete) { case ((name, arg), rest) => Expr.Let(name, arg, rest) }

  /** Prepares an expression that got the local `old` instead of another value. */
  private def parted(expr: Expr, old: String): Expr =
    val next = parting.change(expr, localTypes.get, local => local == old || localTypes.contains(local) && !mutableLocals(local))
    // What was found out about its names doesn't have to be true any more.
    def forget(part: Expr): Unit =
      part match
        case Expr.Let(name, _, _)        => borrowed -= name
        case Expr.LetMutable(name, _, _) => borrowed -= name
        case _                           => ()
      part.parts.foreach(forget)
    forget(next)
    val _ = facts(next) // finds the types of the new names
    next

  /** Whether the value of a field can move out of it while `value`, the next one, is worked out. */
  private def canMoveOut(place: Expr, caseIndex: Int, index: Int, value: Expr): Boolean = facts(place).tpe match
    case Type.Data(layout) if isCounted(value) =>
      val field = Expr.Load(place, caseIndex, index)
      def uses(expr: Expr): Boolean = expr == field || expr.parts.exists(uses)
      def isUntouched(expr: Expr): Boolean = expr == field ||
        !Ownership.usesField(expr, layout, index, localTypes.get, ownership.quickTypes) && (expr match
          case Expr.Call(name, _) => !ownership.usesField(name, layout, index)
          case _                  => true
        ) && expr.parts.forall(isUntouched)
      (place match
        case Expr.Local(name) => !mutableLocals(name)
        case _                => false
      ) && !program.layout(layout).exists(_.ending.isDefined) && uses(value) && isUntouched(value)
    case _ => false

  private def replacing(expr: Expr, from: Expr, to: Expr): Expr = if expr == from then to else expr.mapParts(replacing(_, from, to))

  private def isRootOf(name: String, place: Expr): Boolean = place match
    case Expr.Local(root)        => root == name
    case Expr.Field(inner, _, _) => isRootOf(name, inner)
    case Expr.Load(inner, _, _)  => isRootOf(name, inner)
    case Expr.Element(inner, _)  => isRootOf(name, inner)
    case _                       => false

  /** Gives up the locals of a place after `result`, if nothing needs them afterwards. */
  private def finishing(place: Expr, after: Set[String], result: Expr): Expr =
    val finished = facts(place).owned -- after
    if finished.isEmpty then result else withTemporary(result)(value => dropping(finished, value))

  private def dropping(names: Iterable[String], result: Expr): Expr =
    names.toList.sorted.foldRight(result)((name, rest) => Expr.Then(Expr.Drop(Expr.Local(name)), rest))

  private def withTemporary(value: Expr)(body: Expr => Expr): Expr =
    val name = newTemporary()
    Expr.Let(name, value, body(Expr.Local(name)))

  private def newTemporary(): String =
    temporaries += 1
    s"..$temporaries" // no other name starts with two dots
