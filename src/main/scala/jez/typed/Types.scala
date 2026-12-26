package jez.typed

import jez.syntax.{ParamKind, Span}

/** The type of an expression. */
sealed abstract class Type:

  /** Follows what type inference has found out, so an `Open` result is not known yet. */
  final def known: Type = this match
    case open: Type.Open => open.solution.fold(open)(_.known)
    case same: Type.Same => same.resolved
    case other           => other

  /** Whether calculations have whole numbers of this type as their results. */
  final def isWhole: Boolean = known == Type.Int || known == Type.Long || known == Type.ULong

  /** Whether this type only stores numbers, such as `Byte`. Calculations turn them into `Int`, `Long` or `Float`. */
  final def onlyStores: Boolean = known match
    case whole: Type.Whole => whole.calculatesAs != whole
    case Type.Half         => true
    case _                 => false

  /** The type that calculations turn values of this type into. */
  final def calculated: Type = known match
    case whole: Type.Whole => whole.calculatesAs
    case Type.Half         => Type.Float
    case other             => other

  /** Whether all values are whole numbers. */
  final def holdsWhole: Boolean = known.isInstanceOf[Type.Whole]

  /** Whether values can be numbers with a fraction, also if this type only stores them. */
  final def holdsDecimal: Boolean = isDecimal || known == Type.Half

  /** Whether this is a type of whole numbers that has none below 0. */
  final def isUnsigned: Boolean = known match
    case whole: Type.Whole => !whole.isSigned
    case _                 => false

  /** Whether calculations have results of this type. */
  final def isNumber: Boolean = isWhole || known == Type.Float || known == Type.Double

  final def isDecimal: Boolean = isNumber && !isWhole

  /** Whether this is `Decimal`. Its values are records, so what works on the basic types needs a method for it. */
  final def isExact: Boolean = known == Type.exact

  /** Whether this is a type of numbers, which can be converted to the others. */
  final def isNumeric: Boolean = isNumber || onlyStores

  /** Whether `<` and the like work on values of this type. */
  final def isOrdered: Boolean = isNumeric || known == Type.Char || known == Type.String

  final def replace(params: Map[TypeParam, Type]): Type = known match
    case param: Type.Param            => params.getOrElse(param.param, param)
    case Type.Data(definition, args)  => Type.Data(definition, args.map(_.replace(params)))
    case Type.Function(inputs, result) => Type.Function(inputs.map(_.replace(params)), result.replace(params))
    case Type.Same(container, element) => Type.Same(container.replace(params), element.replace(params)).known
    case other                        => other

  /** The type as it is written in jez. */
  final def show: String = shown(_.name)

  /** The type as it is written in jez, with `name` giving the names of definitions. */
  final def shown(name: DataType => String): String =
    def inside(tpe: Type): String = tpe.known match
      case function: Type.Function => s"(${function.shown(name)})"
      case other                   => other.shown(name)
    known match
      case basic: Type.Basic                                         => basic.name
      case Type.Data(DataType.Option, List(value))                   => s"${inside(value)}+"
      case Type.Data(definition, args) if definition.isTuple         => args.map(_.shown(name)).mkString("(", ", ", ")")
      case Type.Data(definition, Nil)                                => name(definition)
      case Type.Data(definition, args)                               => s"${name(definition)}[${args.map(_.shown(name)).mkString(", ")}]"
      case Type.Param(param)                                         => param.name
      case Type.Function(List(input), result)                        => s"${inside(input)} => ${result.shown(name)}"
      case Type.Function(inputs, result)                             => s"${inputs.map(_.shown(name)).mkString("(", ", ", ")")} => ${result.shown(name)}"
      case _: Type.Open | _: Type.Same | Type.Unknown                => "_"

object Type:
  sealed abstract class Basic(val name: String) extends Type

  /** A type of whole numbers. Those that are not `Int`, `Long` or `ULong` only store numbers, and calculations turn them into `Int` or `Long`. */
  sealed abstract class Whole(name: String, val bits: Int, val isSigned: Boolean) extends Basic(name):
    def lowest: BigInt = if isSigned then -(BigInt(1) << (bits - 1)) else BigInt(0)
    def highest: BigInt = (BigInt(1) << (if isSigned then bits - 1 else bits)) - 1
    final def calculatesAs: Whole = if bits == 64 then this else if highest <= (BigInt(1) << 31) - 1 then Int else Long

    /** The bits, as a number below 0 for a type without a sign. Functions of the library that read numbers get them like this. */
    def signedBits: Int = if isSigned then bits else -bits

  case object Byte extends Whole("Byte", 8, isSigned = false)
  case object SByte extends Whole("SByte", 8, isSigned = true)
  case object Short extends Whole("Short", 16, isSigned = true)
  case object UShort extends Whole("UShort", 16, isSigned = false)
  case object Int extends Whole("Int", 32, isSigned = true)
  case object UInt extends Whole("UInt", 32, isSigned = false)
  case object Long extends Whole("Long", 64, isSigned = true)
  case object ULong extends Whole("ULong", 64, isSigned = false)

  /** All types of whole numbers. */
  val wholes: List[Whole] = List(Byte, SByte, Short, UShort, Int, UInt, Long, ULong)

  /** Decimal numbers with 16 bits, which are only stored. */
  case object Half extends Basic("Half")
  case object Float extends Basic("Float")
  case object Double extends Basic("Double")
  case object Bool extends Basic("Bool")
  case object Unit extends Basic("Unit")
  case object Char extends Basic("Char")
  case object String extends Basic("String")

  /** `Bytes` is only another name for this. */
  def bytes: Type = Data(DataType.Vector, List(Byte))

  /** `Decimal`, for exact numbers with a fraction. */
  val exact: Type.Data = Data(DataType.Exact, Nil)

  def array(element: Type): Type = Data(DataType.Array, List(element))
  val range: Type = Data(DataType.Range, Nil)
  def option(value: Type): Type = Data(DataType.Option, List(value))
  def tuple(elements: List[Type]): Type.Data = Data(DataType.tuple(elements.length), elements)

  /** The kind of collection that `container` is, but with other elements. This
    * is the result of methods such as `map`. A map stays a map only if the
    * elements are pairs, and a string stays a string only if they are
    * characters. Those become a `Vector` otherwise, and so does every
    * collection that can't be written with its elements, such as a range.
    */
  final case class Same(container: Type, element: Type) extends Type:
    def resolved: Type = container.known match
      case Data(definition, args) =>
        def unless(fitting: PartialFunction[Type, Type]): Type = element.known match
          case _: (Open | Same | Param) => this
          case Unknown          => Unknown
          case found            => fitting.applyOrElse(found, _ => Data(DataType.Vector, List(element)))
        definition match
          // Only `toSortedMap` has `Unit` here. Other methods of a sorted map give a `Vector`, because their results can have any order.
          case DataType.SortedMap if args.head == Unit => unless { case Data(pair, args) if pair eq DataType.tuple(2) => Data(definition, args) }
          case DataType.Map | DataType.MtMap => unless { case Data(pair, args) if pair eq DataType.tuple(2) => Data(definition, args) }
          case DataType.Text                 => unless { case Char => String }
          case _ if DataType.creatable(definition) => Data(definition, List(element))
          case _                                   => Data(DataType.Vector, List(element))
      case String  => Same(Data(DataType.Text, Nil), element).resolved
      case Unknown => Unknown
      case _       => this

  /** A record, an enum, a class, a trait, or one of the types in the companion of `DataType`. */
  final case class Data(definition: DataType, args: List[Type]) extends Type
  final case class Function(params: List[Type], result: Type) extends Type

  /** A type parameter, inside the definition that has it. */
  final case class Param(param: TypeParam) extends Type

  /** What a type parameter stands for in one use of a definition. It starts without a solution. */
  final class Open(val param: TypeParam) extends Type:
    var solution: Option[Type] = None

  /** The type of code with an error that is already reported. It fits everywhere. */
  case object Unknown extends Type

final class TypeParam(val name: String, val variance: jez.syntax.Variance):

  /** The trait that every type must extend to stand here. Filled in once all definitions are known. */
  var requirement: Option[Type.Data] = None

/** A `vl`, an `mt` or a parameter. Two of them can have the same name. */
final class Variable(val name: String, val tpe: Type, val mutable: Boolean):
  /** For a parameter of the library: the function has to borrow it. */
  var isLent: Boolean = false

enum DataKind:
  case Record, Enum, Class, Trait, Array

/** A record has one case, with its own name. So has a class, whose case holds
  * the parameters that create an object. A trait has none. The parts that can
  * refer to other definitions are filled in once all of them are known.
  * `origin` is the name of its file, or empty in the main file. In the library
  * it is the package, or empty for what needs no import.
  */
final class DataType(
    val name: String,
    val typeParams: List[TypeParam],
    val kind: DataKind,
    val isLibrary: Boolean = false,
    val origin: String = ""
):
  var cases: List[DataCase] = Nil

  /** The key that tells the cases of an enum apart in a file. */
  var tag: String = "type"
  var methods: Map[String, Signature] = Map.empty
  var companion: Map[String, Signature] = Map.empty

  /** The traits after `extends`. */
  var parents: List[Type.Data] = Nil

  /** The extensions that add traits to some of its types, such as `Box[Int]`. For a
    * trait, those that add it to types that aren't from the program.
    */
  var added: List[Added] = Nil

  /** What an object of a class holds. */
  var fields: List[ObjectField] = Nil

  /** Set for a class. */
  var constructor: Option[Constructor] = None

  def isFuture: Boolean = this eq DataType.Future
  def isShared: Boolean = this eq DataType.Shared
  def isChannel: Boolean = this eq DataType.Channel

  /** Whether an object of this stands for a socket of the system, which has to be closed when it is freed. */
  def isSocket: Boolean = isLibrary && name == "_Socket"

  /** Whether an object of this stands for something in C that knows how to end itself. */
  def isHandle: Boolean = isLibrary && name == "_Handle"
  def isRecord: Boolean = kind == DataKind.Record
  def isEnum: Boolean = kind == DataKind.Enum
  def isClass: Boolean = kind == DataKind.Class
  def isTrait: Boolean = kind == DataKind.Trait
  def isTuple: Boolean = DataType.isTuple(this)

  /** Whether it is in a package of the library. Programs use such a type like one of their own. */
  def isImported: Boolean = isLibrary && origin.nonEmpty

  /** Whether its values are stored exactly as their only field. */
  def isTransparent: Boolean = DataType.transparent(this)

  /** Whether it has elements that `for` can go through. */
  def isCollection: Boolean = extendsDirectly(DataType.Collection)

  /** Whether it has slices. In a type that finds values by a key, an index would stand for the key. A lazy one may have no end. */
  def isSequence: Boolean = isCollection && !(this eq DataType.Lazy) && !isUnordered && !extendsDirectly(DataType.Sorted) && !extendsDirectly(DataType.Keyed)

  /** Whether it is a collection whose elements have no positions. */
  def isUnordered: Boolean = extendsDirectly(DataType.Unordered)

  /** Whether it is a collection whose content can change. */
  def isChangeable: Boolean = extendsDirectly(DataType.Changeable)

  private def extendsDirectly(definition: DataType): Boolean = parents.exists(_.definition eq definition)

  /** The type as its own members see it. */
  val self: Type.Data = Type.Data(this, typeParams.map(Type.Param(_)))

  /** Whether it is an `object` with a name. It has one case without parameters, which stands for its only value. */
  var isObject: Boolean = false

  /** The values of an object, or those in the companion of another type. */
  var values: Map[String, FileValue] = Map.empty

  /** What `@table` calls the table of a record in a database. */
  var table: Option[String] = None

  /** What the paths of a controller start with. */
  var path: Option[String] = None

  /** Stands for the type that extends this trait, in the trait's own methods. */
  lazy val extender: TypeParam =
    val param = TypeParam(name, jez.syntax.Variance.Exact)
    param.requirement = Some(self)
    param

  def findCase(name: String): Option[DataCase] = cases.find(_.name == name)

/** The types of the library that the compiler knows. Their members are in `library.jez`. */
object DataType:
  import jez.syntax.Variance.{In, Out, Exact as Fixed}

  private def library(name: String, kind: DataKind, params: (String, jez.syntax.Variance)*): DataType =
    DataType(name, params.map(TypeParam(_, _)).toList, kind, isLibrary = true)

  val Array: DataType = library("Array", DataKind.Array, "T" -> Fixed)
  val Range: DataType = library("Range", DataKind.Record)
  val LongRange: DataType = library("LongRange", DataKind.Record)
  val Option: DataType = library("Option", DataKind.Enum, "T" -> Out)
  val Result: DataType = library("Result", DataKind.Enum, "T" -> Out, "E" -> Out)
  val Ordered: DataType = library("Ordered", DataKind.Trait, "T" -> In)
  val List: DataType = library("List", DataKind.Enum, "T" -> Out)
  val Vector: DataType = library("Vector", DataKind.Record, "T" -> Out)
  val Map: DataType = library("Map", DataKind.Record, "K" -> Fixed, "V" -> Out)
  val Set: DataType = library("Set", DataKind.Record, "T" -> Fixed)
  val MtList: DataType = library("MtList", DataKind.Class, "T" -> Fixed)
  val MtVector: DataType = library("MtVector", DataKind.Class, "T" -> Fixed)
  val MtMap: DataType = library("MtMap", DataKind.Record, "K" -> Fixed, "V" -> Fixed)
  val MtSet: DataType = library("MtSet", DataKind.Record, "T" -> Fixed)

  val SortedMap: DataType = library("SortedMap", DataKind.Record, "K" -> Fixed, "V" -> Out)
  val SortedSet: DataType = library("SortedSet", DataKind.Record, "T" -> Fixed)
  val MtPriorityQueue: DataType = library("MtPriorityQueue", DataKind.Class, "T" -> Fixed)

  /** Steps such as `map` that run for one element after the other, when something needs it. */
  val Lazy: DataType = library("Lazy", DataKind.Record, "T" -> Out)

  // The names of those that only the library itself can name start with `_`.

  /** The trait of all collections. */
  val Collection: DataType = library("_Collection", DataKind.Trait, "T" -> Out)

  /** What a collection extends to say more about itself. `library.jez` explains them. */
  val Unordered: DataType = library("_Unordered", DataKind.Trait)
  val Keyed: DataType = library("_Keyed", DataKind.Trait, "K" -> Fixed)
  val Sorted: DataType = library("_Sorted", DataKind.Trait, "K" -> Fixed)
  val Changeable: DataType = library("_Changeable", DataKind.Trait)

  /** Stands for any kind of collection in a parameter. */
  val Items: DataType = library("_Items", DataKind.Record, "T" -> Out)

  /** What the entries of a map or a set are stored in. */
  val Table: DataType = library("_Table", DataKind.Class, "K" -> Fixed, "V" -> Fixed)
  val Node: DataType = library("_Node", DataKind.Class, "T" -> Fixed)

  /** A part of a priority queue. */
  val Bucket: DataType = library("_Bucket", DataKind.Class, "T" -> Fixed)

  /** Rows that are stored by column, in a chain of steps that runs only when it is needed. */
  val Dataset: DataType = library("Dataset", DataKind.Class, "T" -> Fixed)

  /** An array for each field of the rows. */
  val Columns: DataType = library("_Columns", DataKind.Record, "T" -> Fixed)

  /** The result of `groupBy`. */
  val Grouped: DataType = library("_Grouped", DataKind.Class, "K" -> Fixed, "T" -> Fixed)

  /** The same for rows that come in chunks, because all of them may not fit in memory. */
  val ChunkedDataset: DataType = library("ChunkedDataset", DataKind.Class, "T" -> Fixed)
  val ChunkedGroups: DataType = library("_ChunkedGroups", DataKind.Class, "K" -> Fixed, "T" -> Fixed)

  /** Work that runs at the same time as the rest of the program. */
  val Future: DataType = library("Future", DataKind.Class, "T" -> Out)

  /** Changeable data that only one thread at a time can use. */
  val Shared: DataType = library("Shared", DataKind.Class, "T" -> Fixed)

  /** Takes values from some threads to others. */
  val Channel: DataType = library("Channel", DataKind.Class, "T" -> Fixed)

  /** The methods of basic types. */
  val Text: DataType = library("_Text", DataKind.Record)
  val Character: DataType = library("_Character", DataKind.Record)
  val Whole: DataType = library("_Whole", DataKind.Record)

  /** The methods of a `Vector[Byte]`, which is also called `Bytes`. */
  val Bytes: DataType = library("_Bytes", DataKind.Record)

  /** `Decimal`. The name without "Exact" belongs to the trait of `Float` and `Double`. */
  val Exact: DataType = library("Decimal", DataKind.Record)

  /** The traits that stand for basic types in 'jez.math'. */
  val Number: DataType = library("_Number", DataKind.Trait)
  val Integer: DataType = library("_Integer", DataKind.Trait)
  val Decimal: DataType = library("_Decimal", DataKind.Trait)

  val known: scala.List[DataType] = scala.List(
    Array, Range, LongRange, Option, Result, Ordered, List, Vector, Map, Set, MtList, MtVector, MtMap, MtSet, SortedMap, SortedSet, MtPriorityQueue, Lazy, Collection, Unordered, Keyed, Sorted, Changeable, Items, Table, Node, Bucket, Dataset, Columns, Grouped, ChunkedDataset, ChunkedGroups, Future, Shared, Channel, Text, Character, Whole, Bytes, Exact, Number, Integer, Decimal
  )

  private val transparent = scala.collection.immutable.Set(Vector, Map, Set, MtMap, MtSet, SortedMap, SortedSet, Items, Text, Character, Whole, Bytes)

  /** The collections that methods such as `map` can give. */
  val creatable = scala.collection.immutable.Set(Array, Dataset, List, Vector, Map, Set, MtList, MtVector, MtMap, MtSet)

  /** The collections that can be written with their elements, as in `List(1, 2)`. */
  val writable = creatable ++ scala.List(SortedMap, SortedSet)

  val largestTuple = 22
  private val tuples = (2 to largestTuple).map { size =>
    val data = library(s"_Tuple$size", DataKind.Record, (1 to size).map(i => s"T$i" -> Out)*)
    val fields = data.typeParams.map(param => Parameter(Variable("_", Type.Param(param), mutable = false), writesDefault = false))
    data.cases = scala.List(DataCase(data, "", 0, Some(fields)))
    data
  }
  def tuple(size: Int): DataType = tuples(size - 2)
  private def isTuple(data: DataType): Boolean = data.name.startsWith("_Tuple") && data.isLibrary

enum Access:
  case Public, Private

  /** A class parameter without `vl` or `mt`. */
  case Unmarked

/** A field of a class, or a value in the body of a record. An object doesn't keep alive
  * what a weak field refers to. Such a field is `None` once that is gone.
  */
final class ObjectField(val name: String, val mutable: Boolean, val access: Access, val isWeak: Boolean = false, val span: Span = Span(0, 0)):
  /** Empty until the value of a field without a written type is checked. */
  var tpe: Option[Type] = None

  /** Whether a method reads it. An unmarked parameter takes no space otherwise. */
  var isRead: Boolean = false

  def isStored: Boolean = access != Access.Unmarked || isRead

/** How a class creates an object. */
final class Constructor:
  /** Runs until every field has a value. */
  var before: List[Statement] = Nil

  /** The variable that holds each field's first value after that. */
  var values: Map[ObjectField, Variable] = Map.empty

  /** The object, for the rest of the class body. */
  var self: Option[Variable] = None
  var after: List[Statement] = Nil

/** `params` is empty for a case without parentheses. */
final class DataCase(val definition: DataType, val name: String, val index: Int, val params: Option[List[Parameter]]):
  def parameters: List[Parameter] = params.getOrElse(Nil)
  var naming: Naming = Naming(name)

  /** What defines it: a record and its case are the same. */
  def defined: DataType | DataCase = if definition.isEnum then this else definition

  /** How the case is written outside its enum. */
  def fullName: String = if definition.isEnum && !definition.isLibrary then s"${definition.name}.$name" else name

  def fieldTypes(typeArgs: List[Type]): List[Type] =
    val types = definition.typeParams.zip(typeArgs).toMap
    parameters.map(_.variable.tpe.replace(types))

/** A function's parameter, or a field. The variable of `xs: T*` is a `Vector[T]`, and
  * that of `x: => T` is a function without parameters.
  */
final class Parameter(val variable: Variable, writesDefault: Boolean, val kind: ParamKind = ParamKind.Single):
  def name: String = variable.name
  def hasDefault: Boolean = writesDefault || inherited.isDefined

  /** For a method that replaces one of a trait: the parameter there, if it has a default. */
  var inherited: Option[InheritedDefault] = None

  /** Annotations of a field change this. */
  var naming: Naming = Naming(name)

  /** Where a route finds the value, if an annotation says it. */
  var origin: Option[RequestPart] = None

  /** Filled in once all definitions are known. */
  var default: Option[Expr] = None

/** The default of a trait's method. `typeArgs` says what its type parameters stand for in the method that replaces it. */
final case class InheritedDefault(parameter: Parameter, function: Signature, typeArgs: Map[TypeParam, Type])

/** An extension that adds `parents` to every type that fits `target`, if `params` stand for types with what they require. */
final class Added(val params: List[TypeParam], val target: Type, val parents: List[Type.Data]):

  /** The methods that the extension defines for the traits. */
  var methods: Map[String, Signature] = Map.empty

  /** The added traits, with those that they extend. */
  def traits: List[Type.Data] = parents.flatMap(one => one :: Members.ancestors(one)).distinct

/** An `extension`. `target` is the type that it adds methods to. */
final class Extension(val typeParams: List[TypeParam], val target: Type)

enum Place:
  case File
  case Extended(extension: Extension)
  case Method(owner: DataType)
  case Companion(owner: DataType)

  /** In another function. `outer` are all type parameters around it, which come before its own. */
  case Local(outer: List[TypeParam])

/** `params` is empty for a function called without parentheses. `origin` is as in `DataType`. */
final class Signature(
    val name: String,
    val place: Place,
    val ownTypeParams: List[TypeParam],
    val params: Option[List[Parameter]],
    val result: Type,
    val isPrivate: Boolean,
    val isInfix: Boolean,
    val isOverride: Boolean,

    /** False for a method that a trait leaves to the types that extend it. */
    val isFinished: Boolean,
    val isLibrary: Boolean = false,
    val origin: String = "",

    /** The name that an extension gives to the value that its methods are called on. */
    val receiverName: Option[String] = None
):
  /** `this`, in a method. In an extension it has another name. */
  val self: Option[Variable] = place match
    case Place.Method(owner) =>
      val tpe = if owner.isTrait then Type.Param(owner.extender) else owner.self
      Some(Variable(receiverName.getOrElse("this"), tpe, mutable = false))
    case Place.Extended(extension) => Some(Variable(receiverName.getOrElse("this"), extension.target, mutable = false))
    case _ => None

  /** Which requests a method of a controller answers. */
  var route: Option[Route] = None

  /** The text of `@test`, which can be empty. */
  var testText: Option[String] = None

  /** Whether `inject` can call it to create something. */
  var isService: Boolean = false

  private var checkedBody: Expr = Expr.Invalid
  @volatile private var bodyCheck: Option[() => Expr] = None

  /** Filled in once all definitions are known. */
  def body: Expr =
    if bodyCheck.isDefined then
      // Several programs can be compiled at the same time.
      Library.synchronized {
        for check <- bodyCheck do
          checkedBody = check()
          bodyCheck = None
      }
    checkedBody

  def body_=(expr: Expr): Unit = checkedBody = expr

  /** Leaves the body until something reads it. */
  def checkBodyLater(check: () => Expr): Unit = bodyCheck = Some(check)

  def parameters: List[Parameter] = params.getOrElse(Nil)

  def owner: Option[DataType] = place match
    case Place.File | Place.Extended(_) | Place.Local(_) => None
    case Place.Method(owner)    => Some(owner)
    case Place.Companion(owner) => Some(owner)

  /** Those of the type or the extension come first in a method. Before them, a trait's method has
    * one for the type that extends the trait. A companion doesn't see them.
    */
  def typeParams: List[TypeParam] = place match
    case Place.Method(owner) if owner.isTrait => owner.extender :: owner.typeParams ++ ownTypeParams
    case Place.Method(owner)                  => owner.typeParams ++ ownTypeParams
    case Place.Extended(extension)            => extension.typeParams ++ ownTypeParams
    case Place.Local(outer)                   => outer ++ ownTypeParams
    case _                                    => ownTypeParams
