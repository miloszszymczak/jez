package jez.typed

import java.util.IdentityHashMap

import scala.collection.mutable.ListBuffer

import jez.syntax.{Lifting, Span}

/** What the type checker writes down about a program for an editor. The
  * definitions that names stand for are objects such as `Variable`, `Signature`
  * and `DataType`. With a `marker`, the code has a name that ends with it, and
  * the only question is which names could stand there. With `onlyDefinitions`,
  * this is for the library.
  */
private[jez] final class Notes(val marker: Option[Notes.Marker] = None, onlyDefinitions: Boolean = false):
  import Notes.*

  /** Where the definitions are. */
  val definitions: IdentityHashMap[AnyRef, Defined] = IdentityHashMap()
  val uses: ListBuffer[Use] = ListBuffer.empty
  val calls: ListBuffer[Called] = ListBuffer.empty

  /** The places where a value is copied because its type is used as a more general one. */
  val copies: ListBuffer[(Span, Type)] = ListBuffer.empty

  /** The names that stand for nothing. */
  val undefined: ListBuffer[Undefined] = ListBuffer.empty

  /** The patterns that a `match` at some place lacks, and the methods that a type or an extension lacks. */
  val missingCases: ListBuffer[Missing] = ListBuffer.empty
  val missingMethods: ListBuffer[Missing] = ListBuffer.empty

  /** What each call of `inject` creates. */
  val injections: ListBuffer[Injection] = ListBuffer.empty

  /** What the parameters of services get from calls of `inject`. */
  val injected: ListBuffer[Injected] = ListBuffer.empty

  /** Texts that solve an error if they stand in the place of others. */
  val replacements: ListBuffer[Replacement] = ListBuffer.empty

  /** What could stand at the marker. */
  var candidates: List[Candidate] = Nil

  /** `span` is where the whole definition is. */
  def define(what: AnyRef, name: String, span: Span): Unit = definitions.put(what, Defined(Lifting.shown(name), span)): Unit

  /** Something in a function of a program. */
  def defineLocal(what: AnyRef, name: String, span: Span): Unit = if !onlyDefinitions then define(what, name, span)

  /** Something that stands for the same as `other`. */
  def defineLike(what: AnyRef, other: AnyRef): Unit = Option(definitions.get(other)).foreach(definitions.put(what, _))

  def use(what: AnyRef, span: Span, position: Position, tpe: Option[Type] = None): Unit = if !onlyDefinitions then uses += Use(what, span, position, tpe)

  def called(call: => Called): Unit = if !onlyDefinitions then calls += call

  def isMarked(name: String): Boolean = marker.exists(marker => name.endsWith(marker.text))

  /** Whether something needs the code in this place. */
  def needs(span: Span): Boolean = marker.forall(marker => span.start <= marker.offset && marker.offset <= span.end)

  def offer(found: => List[Candidate]): Unit =
    val some = found
    if some.length > candidates.length then candidates = some

private[jez] object Notes:
  final case class Marker(text: String, offset: Int)

  final case class Undefined(name: String, span: Span, isMember: Boolean)
  final case class Missing(span: Span, lines: List[String])
  final case class Replacement(title: String, span: Span, text: String)

  /** `source` is the class or function of the service, or the place of the value that was passed. */
  final case class Injected(parameter: Variable, source: DataType | Signature | Span)

  final case class Defined(name: String, span: Span)

  /** Where the name is in a span. */
  enum Position:
    /** The last name in it, as in `user.name`. */
    case Last

    /** The last one of those with dots in between, which it starts with, as in `Config.Item[Int]`. */
    case Path

    /** The first one that is the same as the name of the definition. */
    case Same

    /** The one with so many names before it, if it is the same as the name of the definition. */
    case At(index: Int)

  final case class Use(what: AnyRef, span: Span, position: Position, tpe: Option[Type])

  /** A call that has `args`, at the places in `spans`. */
  final case class Called(name: String, params: List[Parameter], types: List[Type], args: List[(Option[String], Span)], span: Span)

  enum Kind:
    case Variable, Field, Value, Function, Method, Type, Case, Package, Word

  /** A name for a completion. `detail` tells its type. */
  final case class Candidate(name: String, kind: Kind, detail: String, what: Option[AnyRef] = None)
