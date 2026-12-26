package jez.core

import java.util.IdentityHashMap

import scala.collection.mutable

/** Leaves out copies of parts of texts that a program only looks at.
  *
  * `line.split(",")[1].toInt` needs no text for each part of the line. A name for such a part becomes a view: three
  * locals with the text, and with where the part starts and ends in it, in bytes. In the same way, all parts that `split`
  * finds become the text and an array of places. Functions that only look at a text get a copy that takes a view.
  *
  * A view is not a value. This step only makes one if it sees everything that happens to it, and where something keeps the
  * part, the program copies it there. So a view can't end up in data, in a function value or in another thread. Since the
  * text itself is an ordinary local, `Counting` keeps it alive for as long as the view needs it.
  *
  * No way through the program copies more than before. There is no view if that could cost more elsewhere:
  * - Something else in its scope uses the text up, such as `text + "."`, which then couldn't add to it in place.
  * - Outside of loops, a loop follows that has nothing to do with the part. It would keep a large text for a small part.
  */
object Views:

  /** The version for a view of each function in C that only looks at its first argument. */
  private val versions: Map[String, String] =
    List("hash", "long_hash", "is_whole", "to_whole", "is_decimal", "to_decimal", "starts", "ends", "find", "characters")
      .map(name => s"jez_text_$name" -> s"jez_view_$name").toMap + ("jez_character_at" -> "jez_view_character_at") + ("jez_decimal_read" -> "jez_view_decimal_read")

  private val equal = "jez_text_equal"
  private val characterFrom = "jez_character_from"
  private val bytes = "jez_text_bytes"
  private val (cut, part, trim) = ("jez_text_cut", "jez_text_part", "jez_text_trim")

  /** `split` is written in jez. Its result is the same as that of `jez_view_split`. */
  private val split = "jez._Text.split"

  private val external: Map[String, External] =
    import Type.{Bool, Float64, Int32, Int64, Text, Unit}
    def one(name: String, result: Type, more: Type*) =
      s"jez_view_$name" -> External(s"jez_view_$name", List(Text, Int32, Int32) ++ more, result, effects = Set(Effect.Local, Effect.Runs))
    Map(
      one("hash", Int32), one("long_hash", Int64), one("is_whole", Bool, Int32), one("to_whole", Int64), one("is_decimal", Bool), one("to_decimal", Float64),
      one("starts", Bool, Text), one("ends", Bool, Text), one("find", Int32, Text, Int32), one("characters", Int32, Int32), one("character_at", Int32, Int32),
      one("decimal_read", Int32), one("size", Int32), one("write", Unit), one("equal", Bool, Text), one("equal_view", Bool, Text, Int32, Int32),
      one("position", Int32, Int32), one("position_after", Int32, Int32, Int32), one("trim_start", Int32), one("trim_end", Int32),
      one("parts", Int32, Text), one("split", Unit, Text, Type.Array(Int64)),
      // The program may only have used `trim`, but a view is copied with this.
      cut -> External(cut, List(Text, Int32, Int32), Text, effects = Set(Effect.Local, Effect.Runs))
    )

  def insert(program: Program): Program =
    val changed = Views(program).insert()
    val used = changed.functions.flatMap(function => calls(function.body)).toSet
    val added = external.values.filter(one => used(one.name) && !program.externals.exists(_.name == one.name)).toList.sortBy(_.name)
    if added.isEmpty then changed
    else changed.copy(externals = changed.externals ++ added, arrays = (changed.arrays :+ Type.Int64).distinct)

  private def calls(expr: Expr): List[String] = expr match
    case Expr.Call(name, args) => name :: args.flatMap(calls)
    case other                 => other.parts.flatMap(calls)

private final class Views(program: Program):
  import Views.*

  private type Named = List[(String, Expr)]

  private sealed trait Piece
  /** The bytes of the text from `start` up to `end`. All three can be read as often as needed. */
  private final case class View(text: Expr, start: Expr, end: Expr) extends Piece

  /** `places` is an array with the start of each part in the lower half and its end in the upper one. */
  private final case class Places(text: Expr, places: Expr) extends Piece

  /** What a question about a local is about. */
  private enum Kind:
    /** A part of a text, or a parameter for one. How often does the program need it as a text of its own? */
    case OfView

    /** The parts of a text. Which of them does the program need as texts of their own? */
    case OfPlaces

    /** A text that a view is in. How often does something use it up or keep it? */
    case Source

  /** The least and the most copies on the ways through some code. For `OfPlaces`, `parts` are those that it copies, as far as their index is known. */
  private final case class Copies(least: Int, most: Int, parts: List[Option[Int]] = Nil):
    def +(other: Copies): Copies =
      val isTwice = parts.exists(other.parts.contains) || parts.nonEmpty && other.parts.contains(None) || parts.contains(None) && other.parts.nonEmpty
      if isTwice then tooMany else Copies((least + other.least).min(tooMany.least), (most + other.most).min(tooMany.most), parts ++ other.parts)
    def or(other: Copies): Copies = Copies(least.min(other.least), most.max(other.most), (parts ++ other.parts).distinct)
  private val none = Copies(0, 0)
  private val once = Copies(1, 1)
  private val tooMany = Copies(1000, 1000)

  private val byName = program.functions.map(function => function.name -> function).toMap
  private val externals = program.externals.map(external => external.name -> external).toMap
  private var names = 0

  /** Functions that only give a part of their first argument, such as `take`. */
  private val makers: Map[String, Function] = program.functions.filter { function =>
    function.body match
      case Expr.Call(name, Expr.Local(text) :: rest) => Set(cut, part, trim)(name) && function.params.headOption.exists(_.name == text) && rest.forall(isPure)
      case _                                         => false
  }.map(function => function.name -> function).toMap

  private def isPure(expr: Expr): Boolean = expr match
    case _: (Expr.Local | Expr.Int32Const | Expr.Length | Expr.ByteLength | Expr.Binary | Expr.Call) => expr.parts.forall(isPure)
    case _                                                                                   => false

  private def isMaker(name: String): Boolean = Set(cut, part, trim)(name) || makers.contains(name)
  private def makesPart(expr: Expr): Boolean = expr match
    case Expr.Call(name, _) => isMaker(name)
    case _                  => false

  private val bodies = mutable.Map.empty[String, FunctionViews]
  private def viewsOf(function: Function): FunctionViews = bodies.getOrElseUpdate(function.name, FunctionViews(function))
  private val taking = mutable.LinkedHashMap.empty[(String, List[Int]), Function]
  private val waiting = mutable.Queue.empty[(Function, List[Int], String)]
  private val answers = mutable.Map.empty[(String, Int, Kind), Boolean]

  def insert(): Program =
    val makesAny = program.functions.exists(function => calls(function.body).exists(name => isMaker(name) || name == split))
    if !makesAny then program
    else
      val functions = program.functions.map(function => function.copy(body = viewsOf(function).change()))
      while waiting.nonEmpty do
        val (function, indexes, name) = waiting.dequeue()
        taking((function.name, indexes)) = viewsOf(function).taking(indexes, name)
      program.copy(functions = functions ++ taking.values)

  /** Whether a function only looks at an argument, so that it can also be a view, or a text with a view. */
  private def looksAt(name: String, index: Int, kind: Kind): Boolean = byName.get(name) match
    case None =>
      kind match
        case Kind.OfView   => name == equal || index == 0 && (versions.contains(name) || name == characterFrom || name == bytes)
        case Kind.OfPlaces => false
        case Kind.Source   => externals.get(name).exists(!_.takes(index))
    case Some(function) =>
      answers.getOrElse((name, index, kind), {
        answers((name, index, kind)) = false // for functions that lead to themselves
        val param = function.params(index)
        val fits = kind match
          case Kind.OfPlaces => param.tpe == Type.Array(Type.Text)
          case _             => param.tpe == Type.Text
        val answer = fits && {
          val copies = viewsOf(function).copiesOf(param.name, kind)
          // Such a parameter is there to be kept only seldom.
          copies.most == 0 || param.isLent && kind != Kind.OfPlaces && copies.least == 0 && copies.most <= 1
        }
        answers((name, index, kind)) = answer
        answer
      })

  private def nameFor(function: String, indexes: List[Int]): String =
    val name = s"$function with parts of texts in ${indexes.mkString(", ")}"
    if !taking.contains((function, indexes)) then
      taking((function, indexes)) = byName(function)
      waiting.enqueue((byName(function), indexes, name))
    name

  private final class FunctionViews(function: Function):
    private val body = raised(function.body)

    private val mutableLocals =
      val found = mutable.Set.empty[String]
      def visit(expr: Expr): Unit =
        expr match
          case Expr.LetMutable(name, _, _) => found += name
          case _                           => ()
        expr.parts.foreach(visit)
      visit(body)
      found

    /** The index that each name for a checked, written index stands for. */
    private val writtenIndexes: Map[String, Int] =
      val found = mutable.Map.empty[String, Int]
      def visit(expr: Expr): Unit =
        expr match
          case Expr.Let(name, Expr.If(Expr.Binary(BinaryOp.UnsignedLess, Expr.Int32Const(index), Expr.Length(_)), Expr.Int32Const(same), _), _) if index == same =>
            found(name) = index
          case _ => ()
        expr.parts.foreach(visit)
      visit(body)
      found.toMap

    private val decisions = IdentityHashMap[Expr, Boolean]()

    def change(): Expr = change(body, Map.empty, isInLoop = false)
    def copiesOf(param: String, kind: Kind): Copies = copies(body, param, kind, isInLoop = false)

    def taking(indexes: List[Int], name: String): Function =
      val known = Map.newBuilder[String, Piece]
      val params = function.params.zipWithIndex.flatMap { (param, index) =>
        if !indexes.contains(index) then List(param)
        else
          val text = Param(s".text of ${param.name}", Type.Text)
          if param.tpe == Type.Text then
            val (start, end) = (Param(s".start of ${param.name}", Type.Int32), Param(s".end of ${param.name}", Type.Int32))
            known += param.name -> View(Expr.Local(text.name), Expr.Local(start.name), Expr.Local(end.name))
            List(text, start, end)
          else
            val places = Param(s".places of ${param.name}", Type.Array(Type.Int64))
            known += param.name -> Places(Expr.Local(text.name), Expr.Local(places.name))
            List(text, places)
      }
      Function(name, params, function.result, change(body, known.result(), isInLoop = false))

    /** Takes names of the compiler for parts out of a value or an argument, so that they are around the use of the result. */
    private def raised(expr: Expr): Expr =
      def leading(expr: Expr): (Named, Expr) = expr match
        case Expr.Let(name, value, body) if name.startsWith(".") =>
          val (names, last) = leading(body)
          ((name, value) :: names, last)
        case other => (Nil, other)
      def isPart(names: Named, last: Expr): Boolean = names.exists((_, value) => makesPart(value) || isSplit(value)) && (last match
        case Expr.Element(Expr.Local(place), _) => names.exists(_._1 == place)
        case other                              => makesPart(other)
      )
      expr.mapParts(raised) match
        case let @ Expr.Let(name, value, body) =>
          val (names, last) = leading(value)
          if isPart(names, last) then around(names, Expr.Let(name, last, body)) else let
        case call @ Expr.Call(name, args) =>
          args.indexWhere(arg => !isConstant(arg)) match
            case -1 => call
            case index =>
              val (names, last) = leading(args(index))
              if isPart(names, last) then around(names, Expr.Call(name, args.updated(index, last))) else call
        case other => other

    private def isSplit(expr: Expr): Boolean = expr match
      case Expr.Call(`split`, _) => true
      case _                     => false

    private def isConstant(expr: Expr): Boolean = expr match
      case _: (Expr.Int32Const | Expr.IntConst | Expr.TextConst | Expr.BoolConst | Expr.Global) => true
      case _                                                                                   => false

    /** Whether reading it again gives the same without any work. */
    private def isSimple(expr: Expr): Boolean = expr match
      case Expr.Local(name) => !mutableLocals(name)
      case other            => isConstant(other)

    private def around(names: Named, body: Expr): Expr = names.foldRight(body) { case ((name, value), body) => Expr.Let(name, value, body) }

    // What becomes a view

    /** The text that a part is in, without what leads there. */
    private def sourceOf(value: Expr): Option[Expr] = value match
      case Expr.Call(name, text :: _) if isMaker(name) || name == split => Some(text)
      case _                                                          => None

    /** Whether the parts of a text can be in it for as long as they are needed. */
    private def canHold(text: Expr): Boolean = text match
      case Expr.Local(name)                                => !mutableLocals(name)
      case Expr.Global(_, _)                               => true
      case Expr.Field(place, _, _)                         => canHold(place)
      case element @ Expr.Element(place, _)                => element.isSteady && canHold(place)
      case Expr.Call(name, args) if isMaker(name)          => canHold(args.head)
      case Expr.Call(_, _)                                 => true
      case _                                               => false

    private def rootOf(text: Expr): Option[String] = text match
      case Expr.Local(name)                       => Some(name)
      case Expr.Field(place, _, _)                => rootOf(place)
      case Expr.Call(name, args) if isMaker(name) => rootOf(args.head)
      case _                                      => None

    /** Whether the text can stay as it is while `scope` runs. */
    private def leavesAlone(text: Expr, scope: Expr, isInLoop: Boolean): Boolean =
      rootOf(text).forall(root => copies(scope, root, Kind.Source, isInLoop).most == 0)

    /** Whether the name of a `Let` becomes a view or places. */
    private def isView(let: Expr.Let, isInLoop: Boolean): Boolean =
      if decisions.containsKey(let) then decisions.get(let)
      else
        val Expr.Let(name, value, body) = let
        def isUnused(expr: Expr): Boolean = expr != Expr.Local(name) && expr.parts.forall(isUnused)
        def hasOtherLoop(expr: Expr): Boolean = expr match
          case Expr.While(_, _) => isUnused(expr) || expr.parts.exists(hasOtherLoop)
          case other            => other.parts.exists(hasOtherLoop)
        def isWorthIt: Boolean =
          val found = copies(body, name, Kind.OfView, isInLoop)
          found.least == 0 && found.most <= 1 && (isInLoop || !hasOtherLoop(body))
        val answer = value match
          case Expr.Call(`split`, List(text, _)) =>
            canHold(text) && leavesAlone(text, body, isInLoop) && copies(body, name, Kind.OfPlaces, isInLoop).most < tooMany.most
          case Expr.Element(Expr.Local(_), _) => isWorthIt
          case _ => sourceOf(value).exists(text => canHold(text) && leavesAlone(text, body, isInLoop)) && isWorthIt
        decisions.put(let, answer)
        answer

    /** Whether an argument that is a part of a text can be a view. */
    private def isViewIn(call: Expr.Call, index: Int): Boolean =
      val arg = call.args(index)
      makesPart(arg) && looksAt(call.function, index, Kind.OfView) && sourceOf(arg).exists { text =>
        canHold(text) && leavesAlone(text, Expr.Call(call.function, call.args.updated(index, Expr.UnitConst)), isInLoop = false)
      }

    /** How often `expr` needs what the local stands for as something of its own. */
    private def copies(expr: Expr, local: String, kind: Kind, isInLoop: Boolean): Copies =
      def isLocal(expr: Expr): Boolean = expr == Expr.Local(local)
      def in(expr: Expr): Copies = copies(expr, local, kind, isInLoop)
      def sum(parts: List[Expr]): Copies = parts.map(in).foldLeft(none)(_ + _)
      /** For the places of parts: reads one of them. */
      def element(expr: Expr): Option[Expr] = expr match
        case Expr.Element(place, index) if kind == Kind.OfPlaces && isLocal(place) => Some(index)
        case _                                                                     => None
      def copied(index: Expr): Copies = Copies(1, 1, List(index match
        case Expr.Int32Const(value) => Some(value)
        case Expr.Local(name)       => writtenIndexes.get(name)
        case _                      => None
      ))
      expr match
        case Expr.Local(_) => if !isLocal(expr) then none else if kind == Kind.OfPlaces then tooMany else once
        case Expr.Let(name, value, body) if isLocal(value) => in(body) + copies(body, name, kind, isInLoop)
        case let @ Expr.Let(_, value, body) =>
          element(value) match
            // If this is worth a view, `isView` doesn't ask about the places, so it can't lead back here.
            case Some(index) => (if isView(let, isInLoop) then none else copied(index)) + in(index) + in(body)
            case None =>
              value match
                case Expr.Call(`split`, List(text, separator)) if isLocal(text) =>
                  (if isView(let, isInLoop) || kind == Kind.Source then none else once) + in(separator) + in(body)
                case _ => in(value) + in(body)
        case Expr.If(condition, yes, no) => in(condition) + in(yes).or(in(no))
        case Expr.While(condition, body) =>
          val found = copies(condition, local, kind, isInLoop = true) + copies(body, local, kind, isInLoop = true)
          if found.most > 0 then tooMany else none
        case Expr.Call(name, args) =>
          args.zipWithIndex.map { (arg, index) =>
            if isLocal(arg) then
              // A part of a part is a part of the whole text.
              if index == 0 && isMaker(name) && kind != Kind.OfPlaces || looksAt(name, index, kind) then none else in(arg)
            else element(arg).fold(in(arg))(at => (if looksAt(name, index, Kind.OfView) then none else copied(at)) + in(at))
          }.foldLeft(none)(_ + _)
        case Expr.Length(place) if isLocal(place) => none
        case _: (Expr.Length | Expr.ByteLength | Expr.ByteAt | Expr.Write) =>
          val place :: rest = expr.parts: @unchecked
          val found = if isLocal(place) && kind != Kind.OfPlaces then none else element(place).fold(in(place))(in)
          found + sum(rest)
        // The data around a text stays as it is, too.
        case _: (Expr.Field | Expr.CaseOf) if kind == Kind.Source && isLocal(expr.parts.head) => none
        case Expr.Element(_, _) if element(expr).isDefined => copied(element(expr).get) + in(element(expr).get)
        case _ => sum(expr.parts)

    // The change

    private def newName(): String =
      names += 1
      s".view.$names"

    /** Names a value, unless it can be read again and again. */
    private def named(value: Expr): (Named, Expr) =
      if isSimple(value) then (Nil, value)
      else
        val name = newName()
        (List(name -> value), Expr.Local(name))

    private def plus(left: Expr, right: Expr): Expr = (left, right) match
      case (Expr.Int32Const(0), _) => right
      case (_, Expr.Int32Const(0)) => left
      case _                       => Expr.Binary(BinaryOp.WrappingAdd, left, right)

    /** A text as a view of all of it, or a part as that of what it is in. */
    private def held(text: Expr, known: Map[String, Piece], isInLoop: Boolean): (Named, View) =
      def all(place: Expr) = View(place, Expr.Int32Const(0), Expr.ByteLength(place))
      text match
        case Expr.Local(name) =>
          known.get(name) match
            case Some(view: View) => (Nil, view)
            case _                => (Nil, all(text))
        case _: (Expr.Global | Expr.Field)          => (Nil, all(text))
        case Expr.Call(name, _) if isMaker(name)    => partOf(text, known, isInLoop)
        case _ =>
          val name = newName()
          (List(name -> change(text, known, isInLoop)), all(Expr.Local(name)))

    /** The view that an expression stands for which makes a part, or which reads one. */
    private def partOf(expr: Expr, known: Map[String, Piece], isInLoop: Boolean): (Named, View) = expr match
      case Expr.Element(Expr.Local(name), index) =>
        val Places(text, places) = known(name): @unchecked
        val both = newName()
        val (start, end) = (newName(), newName())
        val ends = Expr.Binary(BinaryOp.UnsignedShiftRight, Expr.Local(both), Expr.IntConst(32))
        (
          List(both -> Expr.Element(places, change(index, known, isInLoop))(), start -> Expr.Convert(Expr.Local(both), Type.Int32), end -> Expr.Convert(ends, Type.Int32)),
          View(text, Expr.Local(start), Expr.Local(end))
        )
      case Expr.Call(name, text :: args) =>
        val (before, View(source, from, to)) = held(text, known, isInLoop)
        makers.get(name) match
          case Some(maker) =>
            // The body of the function, with names for its arguments.
            val (names, values) = args.map(arg => named(change(arg, known, isInLoop))).unzip
            val whole = newName()
            val filling = maker.params.map(_.name).zip(Expr.Local(whole) :: values).toMap
            def filled(expr: Expr): Expr = expr match
              case Expr.Local(param) => filling(param)
              case other             => other.mapParts(filled)
            val (inner, view) = partOf(filled(maker.body), known + (whole -> View(source, from, to)), isInLoop)
            (before ++ names.flatten ++ inner, view)
          case None =>
            val (names, values) = args.map(arg => named(change(arg, known, isInLoop))).unzip
            val (startName, start) = named(name match
              case `cut`  => plus(from, values.head)
              case `part` => Expr.Call("jez_view_position", List(source, from, to, values.head))
              case _      => Expr.Call("jez_view_trim_start", List(source, from, to))
            )
            val (endName, end) = named(name match
              case `cut` => plus(from, values(1))
              // What ends before it starts is empty.
              case `part` => Expr.Call("jez_view_position_after", List(source, from, to, values(1), start))
              case _      => Expr.Call("jez_view_trim_end", List(source, start, to))
            )
            (before ++ names.flatten ++ startName ++ endName, View(source, start, end))
      case other => throw IllegalArgumentException(s"$other is not a part of a text")

    private def copy(view: View): Expr = Expr.Call(cut, List(view.text, view.start, view.end))

    private def change(expr: Expr, known: Map[String, Piece], isInLoop: Boolean): Expr =
      def inside(expr: Expr): Expr = change(expr, known, isInLoop)
      def isKnown(expr: Expr): Boolean = expr match
        case Expr.Local(name) => known.contains(name)
        case _                => false
      def isPlace(expr: Expr): Boolean = expr match
        case Expr.Element(place, _) => isKnown(place)
        case _                      => false
      /** The view that an operand stands for, if there is one. */
      def viewOf(operand: Expr): Option[(Named, View)] = operand match
        case Expr.Local(name)          => known.get(name).collect { case view: View => (Nil, view) }
        case other if isPlace(other)   => Some(partOf(other, known, isInLoop))
        case _                         => None
      expr match
        case Expr.Local(name) => known.get(name).fold(expr) {
            case view: View   => copy(view)
            case _: Places    => throw IllegalArgumentException(s"'$name' stands for places")
          }
        case Expr.Let(name, Expr.Local(other), body) if known.contains(other) => change(body, known.updated(name, known(other)), isInLoop)
        case let @ Expr.Let(name, value, body) if (value match { case Expr.Element(place, _) => isKnown(place); case Expr.Call(maker, _) => isMaker(maker) || maker == split; case _ => false }) && isView(let, isInLoop) =>
          value match
            case Expr.Call(`split`, List(text, separator)) =>
              val (before, view) = held(text, known, isInLoop)
              val (named1, by) = named(inside(separator))
              val places = newName()
              val args = List(view.text, view.start, view.end, by)
              val room = Expr.NewArray(Type.Int64, Expr.Call("jez_view_parts", args), isFull = true)
              val rest = change(body, known.updated(name, Places(view.text, Expr.Local(places))), isInLoop)
              around(before ++ named1 :+ (places -> room), Expr.Then(Expr.Call("jez_view_split", args :+ Expr.Local(places)), rest))
            case _ =>
              val (before, view) = partOf(value, known, isInLoop)
              around(before, change(body, known.updated(name, view), isInLoop))
        case loop @ Expr.While(condition, body) => Expr.While(change(condition, known, isInLoop = true), change(body, known, isInLoop = true))(loop.place)
        case Expr.Length(Expr.Local(name)) if known.contains(name) =>
          known(name) match
            case View(text, start, end) => Expr.Call("jez_view_size", List(text, start, end))
            case Places(_, places)      => Expr.Length(places)
        case _: (Expr.Length | Expr.ByteLength | Expr.ByteAt | Expr.Write) if viewOf(expr.parts.head).isDefined =>
          val (before, View(text, start, end)) = viewOf(expr.parts.head).get
          around(before, expr match
            case Expr.Length(_)        => Expr.Call("jez_view_size", List(text, start, end))
            case Expr.ByteLength(_)    => Expr.Binary(BinaryOp.WrappingSub, end, start)
            case Expr.ByteAt(_, index) => Expr.ByteAt(text, plus(start, inside(index)))
            case _                     => Expr.Call("jez_view_write", List(text, start, end))
          )
        case Expr.Element(_, _) if isPlace(expr) =>
          val (before, view) = partOf(expr, known, isInLoop)
          around(before, copy(view))
        case call: Expr.Call => changeCall(call, known, isInLoop)
        case other           => other.mapParts(inside)

    private def changeCall(call: Expr.Call, known: Map[String, Piece], isInLoop: Boolean): Expr =
      val Expr.Call(name, args) = call
      def isKnown(expr: Expr): Boolean = expr match
        case Expr.Local(name)                   => known.contains(name)
        case Expr.Element(Expr.Local(name), _) => known.contains(name)
        case _                                  => false
      if isMaker(name) && isKnown(args.head) then
        // The part of a part is only copied once.
        val (before, view) = partOf(call, known, isInLoop)
        around(before, copy(view))
      else
        val before = List.newBuilder[(String, Expr)]
        val isNaming = args.indices.lastIndexWhere(index => isViewIn(call, index) || args(index).isInstanceOf[Expr.Element] && isKnown(args(index)))
        val changed: List[Either[Piece, Expr]] = args.zipWithIndex.map { (arg, index) =>
          def part(found: (Named, Piece)): Either[Piece, Expr] =
            before ++= found._1
            Left(found._2)
          arg match
            case Expr.Local(local) if known.contains(local) && looksAt(name, index, known(local) match { case _: View => Kind.OfView; case _ => Kind.OfPlaces }) => Left(known(local))
            case Expr.Element(_, _) if isKnown(arg) && looksAt(name, index, Kind.OfView) => part(partOf(arg, known, isInLoop))
            case _ if isViewIn(call, index)                                             => part(partOf(arg, known, isInLoop))
            case _ =>
              val value = change(arg, known, isInLoop)
              // What names come later must not run before this.
              if index >= isNaming || isSimple(value) then Right(value)
              else
                val (names, local) = named(value)
                before ++= names
                Right(local)
        }
        val views = changed.zipWithIndex.collect { case (Left(_), index) => index }
        val flat = changed.flatMap {
          case Left(View(text, start, end)) => List(text, start, end)
          case Left(Places(text, places))   => List(text, places)
          case Right(value)                 => List(value)
        }
        val result = changed match
          case _ if views.isEmpty => Expr.Call(name, flat)
          case List(Left(View(text, start, end)), Right(position)) if name == characterFrom => Expr.Call(name, List(text, plus(start, position)))
          case List(Left(View(_, start, end))) if name == bytes                             => Expr.Binary(BinaryOp.WrappingSub, end, start)
          case List(Right(text), Left(View(part, start, end))) if name == equal             => Expr.Call("jez_view_equal", List(part, start, end, text))
          case _ if name == equal    => Expr.Call(if views.length == 2 then "jez_view_equal_view" else "jez_view_equal", flat)
          case _ if versions.contains(name) => Expr.Call(versions(name), flat)
          case _                     => Expr.Call(nameFor(name, views), flat)
        around(before.result(), result)
