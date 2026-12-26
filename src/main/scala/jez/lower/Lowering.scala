package jez.lower

import scala.collection.mutable

import jez.core
import jez.core.{BinaryOp, CheckedOp, Effect, Pass, Report}
import jez.core.Expr as Core
import jez.llvm.NativeCode
import jez.syntax.{SourceError, Sources, Span}
import jez.typed.*

enum BuildMode:
  /** Whole numbers that get too big stop the program. */
  case Development

  /** Whole numbers that get too big wrap around. */
  case Release

/** Turns a type-checked program into the compiler's internal tree, which is
  * where jez's rules for numbers become machine operations. Each generic
  * definition becomes a copy for every list of types that it is used with.
  *
  * The compiler sees the whole program, so a function type and a trait become
  * data with a case for everything that can be behind them. A function value is
  * the case of its lambda, with the values that it uses from outside as fields. These
  * are the values from when the lambda was created. A
  * trait's case holds a value of a type that extends the trait. Calling either
  * one looks at the case and then calls the right function directly.
  */
object Lowering:

  /** `sources` serve to say where a program stopped. Fails if the
    * program needs endlessly many copies of a generic definition, or if a
    * generic definition compares or prints functions.
    */
  def lower(program: Program, mode: BuildMode, sources: Sources, without: Set[Pass] = Set.empty, report: Option[Report] = None): Either[String, core.Program] =
    attempt(program, mode, sources, without, report)(_.program(program.main, program.others)).map(_.copy(parts = NativeCode.of(Library.nativesIn(program.imported))))

  /** What the compiler decides about the steps of `Dataset`s and of chains, for tests. */
  private[jez] def decisions(program: Program, mode: BuildMode, sources: Sources): Either[String, List[Boolean]] =
    attempt(program, mode, sources) { lowering =>
      val _ = lowering.program(program.main)
      lowering.decisions.toList.map(_._2)
    }

  private def attempt[A](program: Program, mode: BuildMode, sources: Sources, without: Set[Pass] = Set.empty, report: Option[Report] = None)(run: Lowering => A): Either[String, A] =
    try Right(run(Lowering(mode, sources, Library.standard.stopsWith(program.imported), without, report)))
    catch
      case unsupported: Unsupported => Left(s"${sources.main}: ${unsupported.getMessage}")
      case mistake: Mistake         => Left(sources.render(mistake.error))

  /** The functions in `runtime.c` that programs call. */
  private object Runtime:
    import core.{External, Type as CoreType}
    val writeString = "jez_write_string"
    val writeCharacter = "jez_write_character"
    val beginText = "jez_begin_text"
    val endText = "jez_end_text"
    val beginLine = "jez_begin_line"
    val endLine = "jez_end_line"
    val cancelFuture = "jez_future_cancel"

    /** Closes what a `_Socket` stands for. */
    val dropSocket = "jez_net_drop"

    /** The same for a `_Handle`. */
    val dropHandle = "jez_handle_drop"

    val characterFrom = "jez_character_from"
    val characterAt = "jez_character_at"
    val equal = "jez_text_equal"
    val compare = "jez_text_compare"
    val copy = "jez_text_copy"
    val join = "jez_text_join"
    val joinCharacter = "jez_text_join_character"
    val stop = "jez_stop_with"
    val stopAtIndex = "jez_stop_with_index"
    val hashText = "jez_text_hash"
    val longHashText = "jez_text_long_hash"

    private val running = Set(Effect.Local, Effect.Runs)
    private val ending = Set(Effect.Local, Effect.Ends)

    val all: List[External] = List(
      External(writeString, List(CoreType.Text), CoreType.Unit, effects = running),
      External(writeCharacter, List(CoreType.Int32), CoreType.Unit, effects = running),
      External(beginText, Nil, CoreType.Unit, effects = running),
      External(endText, Nil, CoreType.Text, effects = running),
      External(beginLine, Nil, CoreType.Unit),
      External(endLine, Nil, CoreType.Unit),
      External(cancelFuture, List(CoreType.Array(CoreType.Int64)), CoreType.Unit),
      External(dropSocket, List(CoreType.Int64), CoreType.Unit),
      External(dropHandle, List(CoreType.Int64), CoreType.Unit),
      External(characterFrom, List(CoreType.Text, CoreType.Int32), CoreType.Int32, effects = running),
      External(characterAt, List(CoreType.Text, CoreType.Int32), CoreType.Int32, effects = running),
      External(equal, List(CoreType.Text, CoreType.Text), CoreType.Bool, effects = ending),
      External(compare, List(CoreType.Text, CoreType.Text), CoreType.Int32, effects = ending),
      External(copy, List(CoreType.Text), CoreType.Text, effects = running),
      External(join, List(CoreType.Text, CoreType.Text), CoreType.Text, takes = Set(0), effects = ending),
      External(joinCharacter, List(CoreType.Text, CoreType.Int32), CoreType.Text, takes = Set(0), effects = ending),
      External(stop, List(CoreType.Text, CoreType.Text), CoreType.Unit, stops = true),
      External(stopAtIndex, List(CoreType.Text, CoreType.Int32, CoreType.Int32), CoreType.Unit, stops = true),
      External(hashText, List(CoreType.Text), CoreType.Int32, effects = ending),
      External(longHashText, List(CoreType.Text), CoreType.Int64, effects = ending)
    )

  /** What the names of functions from CORE-MATH start with. */
  val exact = "cr_"

  /** What the names of functions in `vector.c` start with. */
  val vector = "jez_vector_"

  /** Types with more parts than this come from a definition that uses itself with ever larger types. */
  private val largestType = 300

  /** The parameter that tells a function of the library from where in the program it was called. */
  private val placeParam = ".place"

  /** A function value that is known while the program is compiled. `fields` are
    * the locals that hold what it uses from outside, and `uses` describes them.
    */
  private final case class KnownFunction(name: String, tpe: Type.Function, fields: List[core.Param], uses: List[Use])

  /** Code that must not use changeable data from outside, because several threads
    * could then change it. `kind` says what it is for. For a `use`, `result` is
    * what leaves the `Shared`.
    */
  private final case class Isolated(kind: Isolation, work: KnownFunction, result: Option[Type], span: Span)

  private enum Isolation(val subject: String):
    case InFuture extends Isolation("a Future")
    case ForShared extends Isolation("the start of a Shared")
    case InUse extends Isolation("a 'use' of a Shared")
    case InParallel extends Isolation("the work of 'parallel'")
    // The library would find these mistakes too, but only in its own code.
    case InRoute extends Isolation("a route of a Server")
    case InServe extends Isolation("the work of a Listener")
    /** The steps of a stream can run in other futures. */
    case InStream extends Isolation("a step of a Stream")

  /** The steps of a chain, as `this` of a method that goes through their results. */
  private final case class Chain(source: Source, steps: List[Step]):
    /** The values that the steps use, for the parameters of a function. */
    def params: List[core.Param] = source.params ++ steps.flatMap(_.fields)
    def name: String = source.name + steps.map(step => s" ${step.name}").mkString

  private enum Source:
    case Items(tpe: Type, place: core.Param, shown: String)

    /** The numbers from `start` until `end`. */
    case Numbers(start: core.Param, end: core.Param)

    def params: List[core.Param] = this match
      case Items(_, place, _)  => List(place)
      case Numbers(start, end) => List(start, end)
    def name: String = this match
      case Items(_, _, shown) => shown
      case Numbers(_, _)      => "until"

  /** A method in the middle of a chain. */
  private enum Step:
    case Apply(kind: String, work: KnownFunction)

    /** `take` and `drop`. `count` is a value that can be read at any time. */
    case Count(kind: String, count: Core)

    /** `zipWithIndex`, which makes pairs of this type. */
    case Number(pair: Type.Data)

    def name: String = this match
      case Apply(kind, work) => s"$kind ${work.name}"
      case Count(kind, _)    => kind
      case Number(_)         => Chains.numbering

    /** The name of the method. */
    def method: String = this match
      case Apply(kind, _) => kind
      case Count(kind, _) => kind
      case Number(_)      => Chains.numbering

    def function: Option[KnownFunction] = this match
      case Apply(_, work) => Some(work)
      case _              => None

    /** The values that it needs, with their types. */
    def values: List[(Core, core.Type)] = this match
      case Apply(_, work)  => work.fields.map(field => Core.Local(field.name) -> field.tpe)
      case Count(_, count) => List(count -> core.Type.Int32)
      case Number(_)       => Nil

    def fields: List[core.Param] = values.map {
      case (Core.Local(name), tpe) => core.Param(name, tpe)
      case (_, tpe)                => core.Param("value", tpe)
    }

    /** The same step with values from parameters that start with `prefix`. */
    def renamed(prefix: String): Step = this match
      case Apply(kind, work) => Apply(kind, work.copy(fields = work.fields.zipWithIndex.map((field, i) => core.Param(s"$prefix.$i", field.tpe))))
      case Count(kind, _)    => Count(kind, Core.Local(s"$prefix.0"))
      case Number(_)         => this

    /** Whether each element gives exactly one. */
    def keepsSize: Boolean = this match
      case Apply(kind, _) => kind == "map"
      case Count(_, _)    => false
      case Number(_)      => true

    /** Whether nothing gets through any more after some element. */
    def endsEarly: Boolean = this match
      case Apply(kind, _) => kind == "takeWhile"
      case Count(kind, _) => kind == "take"
      case Number(_)      => false

  /** What the name of a function starts with that gives an answer from the end of the lowering. */
  private val answerName = ".answer "

  /** A mistake in the program that only shows here. */
  private final class Mistake(val error: SourceError) extends Exception(error.message, null, false, false)

  private final class Unsupported(message: String) extends Exception(message, null, false, false)

/** Something that a function value uses from the code around it. */
private final case class Use(name: String, tpe: Type, isInLibrary: Boolean)

private final class Lowering(mode: BuildMode, sources: Sources, stops: Stops, without: Set[Pass], report: Option[Report] = None):
  import Lowering.{Chain, Isolated, Isolation, KnownFunction, Mistake, Runtime, Source, Step, Unsupported, answerName, largestType, placeParam}

  private val library = Library.standard
  private lazy val json = JsonCode(keyOf)
  private lazy val sql = SqlCode(json)
  private lazy val components = JsonSchemas.Components()

  private val functions = List.newBuilder[core.Function]
  private val requested = mutable.Set.empty[String]

  /** The functions that come from the program, and not from the library. */
  private val ofProgram = mutable.Set.empty[String]
  private val waiting = mutable.Queue.empty[() => core.Function]
  private val dataTypes = DataTypes()
  private var temporaries = 0

  /** Functions that look at every case of a function type or a trait, so they
    * can only be finished when all cases are known.
    */
  private val overCases = mutable.LinkedHashMap.empty[String, () => core.Function]

  /** The types behind each trait, and the lambdas behind each function type, in the order of their cases. */
  private val typesBehind = mutable.Map.empty[String, Vector[Type]]
  private val lambdasBehind = mutable.Map.empty[String, Vector[String]]

  /** What the lambdas behind each function type use. */
  private val usesBehind = mutable.Map.empty[String, Vector[List[Use]]]

  /** To be checked once all types and functions are known. */
  private val isolated = mutable.ListBuffer.empty[Isolated]

  /** The collections that `parallel` stands after. */
  private val spread = mutable.ListBuffer.empty[(Type, Span)]

  /** Functions that say whether several threads can do something, once all types and functions are known. */
  private val answers = mutable.ListBuffer.empty[(String, Answers => Boolean)]
  private val decisions = mutable.LinkedHashMap.empty[String, Boolean]

  /** What to tell about chains of steps, once the functions are known. */
  private val chainNotes = mutable.ListBuffer.empty[Answers => Option[(core.Place, String)]]

  /** Whether the code that is being lowered runs, for a chain whose steps may not share a loop with what follows. */
  private var isUsed: Answers => Boolean = _ => true

  /** Whether that is a chain without its last step, which the note about the whole one covers already. */
  private var isPart = false

  /** What each `Channel` or `Topic` takes from one `Future` to another, and where. */
  private val sent = mutable.ListBuffer.empty[(String, Type, Span)]

  /** The function that is being lowered. */
  private var current = ""
  private var lambdas = 0

  /** Whether that function belongs to the library, where whole numbers always wrap around. */
  private var isInLibrary = false

  /** The values outside of functions that the program reads. */
  private val fileValues = mutable.LinkedHashMap.empty[FileValue, core.Global]

  /** What the functions with `choosing` do for each case of the layout that they look at. */
  private val choices = mutable.Map.empty[String, (String, Seq[Core])]

  /** The parameters of the current copy that stand for known functions. */
  private var knownFunctions = Map.empty[Variable, KnownFunction]

  /** The variable of the current copy that stands for the results of a chain. */
  private var knownChain = Option.empty[(Variable, Chain)]
  private val collectionMethods = Chains.Methods()

  /** The functions of lambdas in chains, which can be lowered twice, with the function around them and the values that they use. */
  private val chained = java.util.IdentityHashMap[Expr.Lambda, (String, List[Core], KnownFunction)]

  /** The function that runs the work of a `Future`, if the program has one. */
  private var taskRunner = Option.empty[String]

  /** The functions of the library that are written in C. */
  private val natives = mutable.LinkedHashMap.empty[String, core.External]

  private def externals: List[core.External] = (Runtime.all ++ natives.values).distinctBy(_.name)

  /** What the type parameters of the current copy stand for. */
  private var typeParams = Map.empty[TypeParam, Type]
  private val names = mutable.Map.empty[Variable, String]
  private var named = 0
  /** Tells functions inside functions with the same name apart. */
  private val localNumbers = mutable.Map.empty[Signature, Int]

  /** What functions inside functions use from the code around them. */
  private val capturedBy = mutable.Map.empty[Signature, List[Variable]]
  private val mutableNames = mutable.Set.empty[String]

  def program(main: Signature, others: List[(Signature, List[Type])] = Nil): core.Program =
    val entry = request(main, Nil)
    val all = others.map((function, types) => request(function, types))
    // Going over the cases can ask for functions, and those can add cases.
    var finished = List.empty[core.Function]
    var before = -1
    while waiting.nonEmpty || before != progress do
      while waiting.nonEmpty do functions += waiting.dequeue()()
      before = progress
      finished = overCases.values.toList.map(_())
    val written = functions.result() ++ finished
    val found = Answers(written)
    checkIsolation(found)
    val globals = ordered(written)
    for (name, answer) <- answers do decisions(name) = answer(found)
    for report <- report; note <- chainNotes; (place, text) <- note(found) do report.add(place, text)
    val used = decided(written, entry :: all ++ globals.map(_.start) ++ taskRunner)
    core.Program(used, entry, dataTypes.layouts, dataTypes.arrays.toList, externals, globals, taskRunner)

  /** Puts in what `later` has asked for. Only the functions that something still uses stay. */
  private def decided(functions: List[core.Function], roots: List[String]): List[core.Function] =
    def fill(expr: Core): Core = expr match
      case Core.If(Core.Call(name, _), yes, no) if decisions.contains(name) => fill(if decisions(name) then yes else no)
      case Core.Call(name, _) if decisions.contains(name)                   => Core.BoolConst(decisions(name))
      case other                                                            => other.mapParts(fill)
    val byName = functions.map(function => function.name -> function).toMap
    val used = mutable.LinkedHashMap.empty[String, core.Function]
    val waiting = mutable.Queue.from(roots)
    def visit(expr: Core): Unit =
      expr match
        case Core.Call(name, _) => waiting += name
        case _                  => ()
      expr.parts.foreach(visit)
    while waiting.nonEmpty do
      val name = waiting.dequeue()
      for function <- byName.get(name) if !used.contains(name) do
        val finished = function.copy(body = fill(function.body))
        used(name) = finished
        visit(finished.body)
    functions.flatMap(function => used.get(function.name))

  /** The values outside of functions, each after those that it needs. Otherwise, they keep the order of the source. */
  private def ordered(functions: List[core.Function]): List[core.Global] =
    val needs = Needs(functions, choices.toMap, fileValues.values.map(global => global.name -> global.start).toMap)
    val result = mutable.LinkedHashSet.empty[core.Global]
    val bySource = fileValues.toList.sortBy(_._1.span.start)
    val needed = bySource.map((_, global) => global.name -> needs.of(global)).toMap
    for (value, global) <- bySource if needed(global.name)(global.name) do
      throw Mistake(SourceError(s"'${value.name}' can't get a value, because it needs itself for that", value.span))
    def add(global: core.Global): Unit =
      if !result(global) then
        for (_, other) <- bySource if needed(global.name)(other.name) do add(other)
        result += global
    for (_, global) <- bySource do add(global)
    result.toList

  /** Reads a value outside of functions. */
  private def fileValue(value: FileValue, tpe: Type): Core = value.expr match
    // A written value is the same everywhere.
    case _: (Expr.WholeNumber | Expr.DecimalNumber | Expr.Bool | Expr.Character | Expr.Text) => expr(value.expr)
    case _ =>
      val global = fileValues.getOrElseUpdate(value, {
        val name = (if value.isLibrary then "jez." else "") + prefix(value.origin) + value.name
        val found = coreType(tpe)
        val start = requestOnce(s"$name (value)") {
          typeParams = Map.empty
          isInLibrary = value.isLibrary
          core.Function(s"$name (value)", Nil, found, expr(value.expr))
        }
        // Such a value of the library, like the generator behind 'Random.int', is not for the program to share.
        val isOwn = value.isLibrary && (tpe match
          case Type.Data(data, _) => data.isChangeable || storedFields(data).exists(_.mutable)
          case _                  => false)
        core.Global(name, found, start, isOwn)
      })
      Core.Global(global.name, global.tpe)

  private def progress: Int =
    requested.size + overCases.size + typesBehind.values.map(_.length).sum + lambdasBehind.values.map(_.length).sum

  // Functions. Names in jez can't have dots, brackets or spaces in them, so the ones made here are free.

  /** Asks for a function once, and returns its name. */
  private def requestOnce(name: String)(make: => core.Function): String =
    if requested.add(name) then
      waiting.enqueue { () =>
        current = name
        isInLibrary = false
        knownFunctions = Map.empty
        knownChain = None
        chainPlace = None
        make
      }
    name

  /** The same for a function that looks at every case of a function type or a trait. */
  private def requestOver(name: String)(make: => core.Function): String =
    if !overCases.contains(name) then
      overCases(name) = { () =>
        current = name
        isInLibrary = false
        knownFunctions = Map.empty
        knownChain = None
        chainPlace = None
        make
      }
    name

  /** `known` holds the parameters that get a function which is already known. The
    * library's functions have a copy for each one, so that `xs.map(f)` calls `f`
    * directly. What such a function uses from outside are further parameters.
    */
  private def request(function: Signature, typeArgs: List[Type], known: Map[Variable, KnownFunction] = Map.empty, chain: Option[Chain] = None, usedAt: Option[core.Place] = None): String =
    function.body match
      case Expr.Native(_, effects) =>
        // C has a function for each type.
        val isFloat = typeArgs.exists(_.known == Type.Float)
        val suffix = if isFloat then "f" else ""
        val name = function.name match
          case s"_llvm_$name"  => s"llvm.$name.${if isFloat then "f32" else "f64"}"
          case s"_exact_$name" => s"${Lowering.exact}$name$suffix"
          case s"_c_$name"     => name + suffix
          case name            => s"jez$name$suffix"
        def typeOf(tpe: Type) = coreType(tpe.replace(function.typeParams.zip(typeArgs).toMap))
        natives.getOrElseUpdate(name, {
          val startsTask = effects(Effect.Starts)
          if startsTask then taskRunner = Some(request(library.function("_run_task"), Nil))
          core.External(name, function.parameters.map(p => typeOf(p.variable.tpe)), typeOf(function.result), takes = if startsTask then Set(0, 1) else Set.empty, effects = effects)
        })
        name
      case body =>
        val all = function.self.toList ++ function.parameters.map(_.variable)
        val inside = all.filter(known.contains).zipWithIndex.map { (param, index) =>
          val function = known(param)
          param -> function.copy(fields = function.fields.zipWithIndex.map((field, i) => core.Param(s"function$index.$i", field.tpe)))
        }.toMap
        val through = chain.map { chain =>
          val source = chain.source match
            case Source.Items(tpe, place, shown) => Source.Items(tpe, place.copy(name = "source.0"), shown)
            case Source.Numbers(start, end)      => Source.Numbers(start.copy(name = "source.0"), end.copy(name = "source.1"))
          Chain(source, chain.steps.zipWithIndex.map((step, i) => step.renamed(s"step$i")))
        }
        val name = nameOf(function, typeArgs) + all.flatMap(known.get).map(f => s" with ${f.name}").mkString + through.fold("")(chain => s" over ${chain.name}")
        if !function.isLibrary then ofProgram += name
        requestOnce(name) {
          typeParams = function.typeParams.zip(typeArgs).toMap
          isInLibrary = function.isLibrary
          knownFunctions = inside
          knownChain = function.self.zip(through)
          chainPlace = usedAt
          val params = through.fold(Nil)(_.params) ++ all.filter(p => through.isEmpty || !function.self.contains(p)).flatMap(p => inside.get(p).fold(List(core.Param(nameFor(p), coreType(p.tpe), p.isLent)))(_.fields)) ++ outside(function).map(p => core.Param(nameFor(p), coreType(p.tpe)))
          val place = if stops.canStop(function) then List(placeOfCall) else Nil
          core.Function(name, params ++ place, coreType(function.result), expr(body))
        }

  private def placeOfCall: core.Param = core.Param(placeParam, core.Type.Text)

  /** Where in the program the current code was called from, as the start of a message. */
  private def callPlace(span: Span): Core = if isInLibrary then Core.Local(placeParam) else Core.TextConst(message("", span))

  /** Calls a function of the library that can't stop the program. */
  private def callLibrary(name: String, typeArgs: List[Type], args: Core*): Core =
    Core.Call(request(library.function(name), typeArgs), args.toList)

  private def nameOf(function: Signature, typeArgs: List[Type]): String =
    val place = function.place match
      case Place.File             => prefix(function.origin)
      case Place.Method(owner)    => s"${uniqueName(owner)}."
      case Place.Extended(extension) => s"${prefix(function.origin)}(${keyOf(extension.target)})."
      case Place.Companion(owner) => s"${uniqueName(owner)}.object."
      case Place.Local(_)         => s"(${localNumbers.getOrElseUpdate(function, localNumbers.size)})."
    (if function.isLibrary && function.owner.isEmpty then "jez." else "") + place + function.name + shown(typeArgs, function.name)

  /** A program can define a type with the name of one in the library, or two with the same name in different files. */
  private def uniqueName(definition: DataType): String =
    if definition.isLibrary then s"jez.${prefix(definition.origin)}${definition.name}" else prefix(definition.origin) + definition.name

  private def prefix(origin: String): String = if origin.isEmpty then "" else s"$origin:"

  private def keyOf(tpe: Type): String = tpe.shown(uniqueName)

  private def shown(types: List[Type], user: String): String =
    def size(tpe: Type): Int = tpe match
      case Type.Data(_, args)            => 1 + args.map(size).sum
      case Type.Function(params, result) => 1 + (result :: params).map(size).sum
      case _                             => 1
    if types.map(size).sum > largestType then throw Unsupported(s"'$user' uses itself with endlessly many different types")
    if types.isEmpty then "" else types.map(keyOf).mkString("[", ", ", "]")

  /** Calls the function that evaluates a parameter's default. */
  private def default(parameter: Parameter, owner: String, params: Map[TypeParam, Type]): Core = parameter.inherited match
    case Some(InheritedDefault(from, function, typeArgs)) =>
      val types = typeArgs.map((param, tpe) => param -> tpe.replace(params))
      default(from, nameOf(function, function.typeParams.map(types)), types)
    case None => ownDefault(parameter, owner, params)

  private def ownDefault(parameter: Parameter, owner: String, params: Map[TypeParam, Type]): Core =
    // Only a default inside a function can use something from around it.
    val used = captured(Nil, parameter.default.get)
    val name = requestOnce(s"$owner.${parameter.name}.default") {
      typeParams = params
      core.Function(s"$owner.${parameter.name}.default", used.map(p => core.Param(nameFor(p), coreType(p.tpe))), coreType(parameter.variable.tpe), expr(parameter.default.get))
    }
    Core.Call(name, used.map(p => expr(Expr.Read(p))))

  // Types

  /** The type without type parameters, for the current copy. */
  private def actual(tpe: Type): Type = tpe.replace(typeParams)

  private def coreType(tpe: Type): core.Type = actual(tpe) match
    case whole: Type.Whole => whole.bits match
      case 8  => core.Type.Int8
      case 16 => core.Type.Int16
      case 32 => core.Type.Int32
      case _  => core.Type.Int64
    case Type.Half                        => core.Type.Float16
    case Type.Float                       => core.Type.Float32
    case Type.Double                      => core.Type.Float64
    case Type.Bool                     => core.Type.Bool
    case Type.Unit                        => core.Type.Unit
    case Type.Char                        => core.Type.Int32
    case Type.String                      => core.Type.Text
    case data @ Type.Data(DataType.Array, List(element)) =>
      shown(List(data), current): Unit
      val found = coreType(element)
      dataTypes.arrays += found
      core.Type.Array(found)
    case Type.Data(definition, args) if definition.isTransparent => coreType(definition.cases.head.fieldTypes(args).head)
    case data: Type.Data                  => core.Type.Data(layoutOf(data))
    case function: Type.Function          => core.Type.Data(layoutOf(function))
    case _: Type.Param | _: Type.Open | _: Type.Same | Type.Unknown => throw IllegalArgumentException(s"the type $tpe is not known")

  private def layoutOf(data: Type.Data): String =
    shown(List(data), data.definition.name)
    data.definition.kind match
      case _ if data.definition eq DataType.Columns =>
        // On the heap, there is only one reference to count for all of them, which makes threads wait less for each other.
        val columns = columnTypes(columnsFor(data.args.head))
        def arrays = columns.map(tpe => coreType(Type.array(tpe)))
        if columns.length == 1 then dataTypes.add(keyOf(data), List(arrays)) else dataTypes.addShared(keyOf(data), arrays)
      case DataKind.Trait => dataTypes.addOpen(keyOf(data))
      case DataKind.Class =>
        val types = data.definition.typeParams.zip(data.args).toMap
        if data.definition.isFuture then dataTypes.end(keyOf(data), Runtime.cancelFuture)
        if data.definition.isSocket then dataTypes.end(keyOf(data), Runtime.dropSocket)
        if data.definition.isHandle then dataTypes.end(keyOf(data), Runtime.dropHandle)
        if data.definition.isShared || data.definition.isChannel then dataTypes.guard(keyOf(data))
        dataTypes.addShared(keyOf(data), storedFields(data.definition).map(field => fieldType(field, field.tpe.get.replace(types))))
      case DataKind.Array => throw IllegalArgumentException("an array has no layout")
      case DataKind.Record | DataKind.Enum =>
        dataTypes.add(keyOf(data), data.definition.cases.map(_.fieldTypes(data.args).map(coreType) ++ bodyTypes(data).map(coreType)))

  private def layoutOf(function: Type.Function): String =
    shown(List(function), current)
    dataTypes.addOpen(keyOf(function))

  private def fieldType(field: ObjectField, tpe: Type): core.Type =
    if !field.isWeak then coreType(tpe)
    else weakTrait(tpe).fold(core.Type.Weak(observed(tpe)))(data => core.Type.Data(weakLayout(data, field.span)))

  /** The trait that a weak field refers to, if its type is one. */
  private def weakTrait(tpe: Type): Option[Type.Data] = actual(tpe) match
    case Type.Data(_, List(value: Type.Data)) if value.definition.isTrait => Some(value)
    case _                                                                => None

  /** Data for a weak reference to any type behind a trait. The first case refers to nothing, and then there is one for each type. */
  private def weakLayout(data: Type.Data, span: Span): String =
    val name = dataTypes.addOpen(s"${keyOf(data)} (weak)")
    if weakTraits.add(name) then
      dataTypes.addCase(name, Nil): Unit
      weakSpans(name) = span
    name

  private val weakTraits = mutable.Set.empty[String]
  private val weakSpans = mutable.Map.empty[String, Span]

  /** Adds the cases for all types behind a trait, and returns the types. */
  private def weakCases(data: Type.Data, layout: String): Vector[Type] =
    val types = behind(data)
    for tpe <- types.drop(dataTypes.countCases(layout) - 1) do
      tpe match
        case one: Type.Data if one.definition.isClass && !one.definition.isLibrary =>
          val target = layoutOf(one)
          dataTypes.observe(target)
          dataTypes.addCase(layout, List(core.Type.Weak(target))): Unit
        case other =>
          throw Mistake(SourceError(s"a 'weak' field needs an object of a class, but ${other.show}, which extends ${data.show}, isn't one", weakSpans(layout)))
    types

  /** The function that makes a weak reference to what is behind a trait. */
  private def toWeak(data: Type.Data, layout: String): String =
    val name = s"${keyOf(data)} (to weak)"
    requestOver(name) {
      val params = List(core.Param("value", coreType(data)))
      val place = Core.Local("value")
      val choices = weakCases(data, layout).indices.map(index => Core.Make(layout, index + 1, List(Core.WeakTo(Core.Field(place, index, 0)))))
      core.Function(name, params, core.Type.Data(layout), choosing(place, choices, name, params))
    }

  /** The function that gives what such a reference refers to, if it still exists. */
  private def fromWeak(data: Type.Data, layout: String): String =
    val name = s"${keyOf(data)} (from weak)"
    requestOver(name) {
      val params = List(core.Param("value", core.Type.Data(layout)))
      val place = Core.Local("value")
      val option = layoutOf(Type.option(data).asInstanceOf[Type.Data])
      val List(some, none) = DataType.Option.cases: @unchecked
      val nothing = Core.Make(option, none.index, Nil)
      val choices = weakCases(data, layout).zipWithIndex.map { (tpe, index) =>
        val link = Core.Field(place, index + 1, 0)
        Core.If(Core.Exists(link), Core.Make(option, some.index, List(asTrait(tpe, data, Core.Strong(link)))), nothing)
      }
      core.Function(name, params, core.Type.Data(option), choosing(place, nothing +: choices, name, params))
    }

  /** The layout of what a weak field with this type refers to. */
  private def observed(tpe: Type): String =
    val Type.Data(_, List(value)) = actual(tpe): @unchecked
    val layout = layoutOf(dataOf(value))
    dataTypes.observe(layout)
    layout

  /** Reads a field of the object at `place`. `tpe` is the field's type. */
  private def readObject(place: Core, field: ObjectField, index: Int, tpe: Type): Core =
    val read = if field.mutable then Core.Load(place, 0, index) else Core.Field(place, 0, index)
    if !field.isWeak then read
    else if weakTrait(tpe).isDefined then
      val data = weakTrait(tpe).get
      Core.Call(fromWeak(data, weakLayout(data, field.span)), List(read))
    else
      at(read) { link =>
        val option = layoutOf(dataOf(tpe))
        val List(some, none) = DataType.Option.cases: @unchecked
        Core.If(Core.Exists(link), Core.Make(option, some.index, List(Core.Strong(link))), Core.Make(option, none.index, Nil))
      }

  /** What a field holds for a value of the type `tpe`. */
  private def stored(value: Core, field: ObjectField, tpe: Type): Core =
    if !field.isWeak then value
    else
      once(value) { option =>
        val some = DataType.Option.cases.head
        val exists = Core.Binary(BinaryOp.Equal, Core.CaseOf(option), Core.Int32Const(some.index))
        val target = Core.Field(option, some.index, 0)
        weakTrait(tpe) match
          case None => Core.If(exists, Core.WeakTo(target), Core.WeakToNothing(observed(tpe)))
          case Some(data) =>
            val layout = weakLayout(data, field.span)
            Core.If(exists, Core.Call(toWeak(data, layout), List(target)), Core.Make(layout, 0, Nil))
      }

  private def storedFields(definition: DataType): List[ObjectField] = definition.fields.filter(_.isStored)

  /** The types of the values in the body of a record, which stand after its fields. */
  private def bodyTypes(data: Type.Data): List[Type] =
    if !data.definition.isRecord then Nil
    else storedFields(data.definition).map(_.tpe.get.replace(data.definition.typeParams.zip(data.args).toMap))

  /** Where the data of a type holds a field. */
  private def indexOf(definition: DataType, field: ObjectField): Int =
    storedFields(definition).indexOf(field) + (if definition.isRecord then definition.cases.head.parameters.length else 0)

  /** Creates a record from its fields. That works out the values in its body. */
  private def makeRecord(data: Type.Data, values: List[Core], span: Span): Core =
    if data.definition.fields.isEmpty then Core.Make(layoutOf(data), 0, values)
    else Core.Call(constructor(data), values ++ Option.when(stops.canStop(data.definition))(callPlace(span)))

  // Expressions

  private def nameFor(variable: Variable): String =
    val name = names.getOrElseUpdate(variable, {
      named += 1
      s"${variable.name}.$named"
    })
    if variable.mutable then mutableNames += name
    name

  /** The variables that a lambda uses from the code around it. */
  private def captured(lambda: Expr.Lambda): List[Variable] = captured(lambda.params, lambda.body)

  /** The variables from outside that code uses. A function inside a function needs what it uses wherever it is called. */
  private def captured(params: List[Variable], code: Any): List[Variable] =
    val uses = usesOf(params, code)
    (uses.used ++ uses.calls.flatMap(outside)).distinct.filterNot(uses.own)

  /** What a function inside a function uses from the code around it, which it gets as further parameters. */
  private def outside(function: Signature): List[Variable] = function.place match
    case Place.Local(_) =>
      if !capturedBy.contains(function) then
        // Such functions can call each other in a circle, so this goes on until nothing is added.
        val found = mutable.LinkedHashMap.empty[Signature, Uses]
        def find(one: Signature): Unit =
          if !found.contains(one) then
            val uses = usesOf(one.parameters.map(_.variable), List(one.body, one.parameters.map(_.default)))
            found(one) = uses
            uses.calls.foreach(find)
        find(function)
        val result = mutable.Map.from(found.map((one, uses) => one -> uses.used.filterNot(uses.own)))
        var goesOn = true
        while goesOn do
          goesOn = false
          for (one, uses) <- found do
            val all = (result(one) ++ uses.calls.flatMap(result)).distinct.filterNot(uses.own)
            if all.length > result(one).length then
              result(one) = all
              goesOn = true
        capturedBy ++= result
      capturedBy(function)
    case _ => Nil

  /** The variables that code uses, those that it defines, and the functions inside functions that it calls. */
  private final case class Uses(used: List[Variable], own: Set[Variable], calls: List[Signature])

  private def usesOf(params: List[Variable], code: Any): Uses =
    val used = mutable.LinkedHashSet.empty[Variable]
    val own = mutable.Set.from(params)
    val calls = mutable.LinkedHashSet.empty[Signature]
    def visit(part: Any): Unit = part match
      case Expr.Read(variable) => used += variable
      case Expr.Call(function, _, receiver, args, _) =>
        if function.place.isInstanceOf[Place.Local] then
          calls += function
          // A call can leave out what has a default.
          visit(function.parameters.filter(p => !args.exists(_.parameter eq p)).map(_.default))
        visit(receiver)
        visit(args)
      // A function inside a function can use something from around it in a default.
      case Expr.DefaultArgument(parameter, _, _) => visit(parameter.default)
      case Expr.Assign(variable, value) =>
        used += variable
        visit(value)
      case Statement.Define(variable, value) =>
        own += variable
        visit(value)
      case Expr.ForEach(variable, values, body, goesOn) =>
        own += variable
        visit(values)
        visit(body)
        visit(goesOn)
      case Expr.FillArray(_, size, index, value) =>
        own += index
        visit(size)
        visit(value)
      case Expr.Collected(result, _, size, body) =>
        own += result
        visit(size)
        visit(body)
      case Expr.PassUp(value, _, error, other, _) =>
        own ++= error
        visit(value)
        visit(other)
      case Pattern.Bind(variable, pattern) =>
        own += variable
        visit(pattern)
      case Expr.Lambda(params, body) =>
        own ++= params
        visit(body)
      case Expr.WithRow(row, _, _, body) =>
        own += row
        visit(body)
      case _: (Type | Signature | DataCase | Parameter) => ()
      case parts: Iterable[?] => parts.foreach(visit)
      case part: Product      => part.productIterator.foreach(visit)
      case _                  => ()
    visit(code)
    Uses(used.toList, own.toSet, calls.toList)

  /** The loop of the program that is being lowered right now, but not while its values and its body are. */
  private var loopPlace = Option.empty[core.Place]

  /** Where the program uses the current function, for the steps of a chain in a method of the library. */
  private var chainPlace = Option.empty[core.Place]

  private def loop(condition: Core, body: Core): Core = Core.While(condition, body)(loopPlace)

  private def placeAt(span: Span): Option[core.Place] = report.map { _ =>
    val (file, line, column) = sources.position(span)
    core.Place(file, line, column)
  }

  private def placeOfLoop(tree: Expr): Option[core.Place] = tree match
    case _ if report.isEmpty       => None
    case loop: Expr.ForEach        => if isInLibrary then chainPlace else loop.span.flatMap(placeAt)
    case loop: Expr.While          => if isInLibrary then chainPlace else loop.span.flatMap(placeAt)
    case collected: Expr.Collected => placeOfLoop(collected.body)
    case _                         => None

  private def expr(tree: Expr): Core =
    val around = loopPlace
    loopPlace = placeOfLoop(tree)
    try lowered(tree)
    finally loopPlace = around

  private def lowered(tree: Expr): Core = tree match
    case Expr.WholeNumber(value, tpe)   => whole(value, tpe)
    case Expr.DecimalNumber(value, tpe) =>
      tpe.known match
        case Type.Half  => Core.Convert(Core.Float32Const(value.toFloat), core.Type.Float16)
        case Type.Float => Core.Float32Const(value.toFloat)
        case _          => Core.Float64Const(value)
    case Expr.Bool(value)               => Core.BoolConst(value)
    case Expr.Character(codePoint)      => Core.Int32Const(codePoint)
    case Expr.Text(value)               => Core.TextConst(value)
    case Expr.UnitValue                 => Core.UnitConst
    case Expr.Read(variable)            => knownFunctions.get(variable).fold(Core.Local(nameFor(variable)))(functionValue)
    case Expr.ReadValue(value, tpe)     => fileValue(value, tpe)
    case Expr.Assign(variable, value)   => Core.Assign(nameFor(variable), expr(value))

    case OnChain(made) => made

    case call: Expr.Call => directCall(call)

    case Expr.Create(dataCase, typeArgs, args, span) =>
      val types = typeArgs.map(actual)
      val data = Type.Data(dataCase.definition, types)
      val params = dataCase.definition.typeParams.zip(types).toMap
      withArguments(dataCase.parameters, args)(default(_, s"${keyOf(data)}.object.${dataCase.name}", params)) { values =>
        if data.definition.isTransparent then values.head
        else if data.definition.isClass then Core.Call(constructor(data), values ++ Option.when(stops.canStop(data.definition))(callPlace(span)))
        else if data.definition.isRecord then makeRecord(data, values, span)
        else Core.Make(layoutOf(data), dataCase.index, values)
      }

    case Expr.DefaultArgument(parameter, function, typeArgs) =>
      val types = typeArgs.map(actual)
      default(parameter, nameOf(function, types), function.typeParams.zip(types).toMap)
    case Expr.Default(field, dataCase, typeArgs) =>
      val data = Type.Data(dataCase.definition, typeArgs.map(actual))
      default(field, s"${keyOf(data)}.object.${dataCase.name}", dataCase.definition.typeParams.zip(data.args).toMap)

    case Expr.Copy(original, dataCase, args) =>
      once(expr(original)) { record =>
        withArguments(dataCase.parameters, args)(p => Core.Field(record, dataCase.index, dataCase.parameters.indexOf(p))) { values =>
          makeRecord(dataOf(original.tpe), values, Span(0, 0))
        }
      }

    case InRow(place, columns)                                                   => readColumns(columns, place)
    case Expr.WithRow(row, columns, index, body) =>
      val place = RowPlace(Core.Local(nameFor(columns)), Core.Local(nameFor(index)))
      val all = columnsFor(actual(row.tpe))
      names -= row
      if needsWhole(row, body) then Core.Let(nameFor(row), readColumns(all, place), expr(body))
      else
        rows(row) = (place, all)
        val result = expr(body)
        rows -= row
        result

    case Expr.Field(target, dataCase, _, _) if dataCase.definition.isTransparent => expr(target)
    case Expr.Field(target, dataCase, index, _) => at(expr(target))(Core.Field(_, dataCase.index, index))
    case Expr.ReadObject(target, field, tpe) =>
      val index = indexOf(dataOf(target.tpe).definition, field)
      at(expr(target))(readObject(_, field, index, tpe))
    case Expr.ChangeObject(target, field, value) =>
      val index = storedFields(dataOf(target.tpe).definition).indexOf(field)
      once(expr(target))(Core.Store(_, 0, index, stored(expr(value), field, value.tpe)))

    case lambda: Expr.Lambda => makeLambda(lambda)
    case Expr.CallValue(Expr.Read(variable), args, _) if knownFunctions.contains(variable) =>
      val found = knownFunctions(variable)
      Core.Call(found.name, found.fields.map(field => Core.Local(field.name)) ++ args.map(expr))
    case Expr.CallValue(function, args, _) =>
      actual(function.tpe) match
        case tpe: Type.Function => Core.Call(caller(tpe), expr(function) :: args.map(expr))
        case other              => throw IllegalArgumentException(s"$other is not a function")
    case Expr.AsGeneral(value, tpe) => asGeneral(actual(value.tpe), actual(tpe), expr(value))

    case Expr.MakeArray(element, elements)          => makeArray(element, elements)
    case Expr.FillArray(element, size, index, value) => fillArray(element, size, index, value)
    case element: Expr.Element                      => readElement(element)
    case change: Expr.ChangeElement                 => changeElement(change)
    case Expr.Size(target)                          => at(expr(target))(Core.Length(_))
    case range: Expr.MakeRange                      => makeRange(range)
    case Expr.ForEach(variable, values, body, goesOn) => forEach(variable, values, body, goesOn)
    case collected: Expr.Collected                  => collect(collected)
    case Expr.Collect(result, value) => Core.Append(nameFor(result), expr(value))
    case Expr.FromArray(array, tpe)  => fromArray(array, actual(tpe))
    case builtin: Expr.Builtin       => this.builtin(builtin)
    case Expr.Native(_, _)           => throw IllegalArgumentException("a function in C has no body")
    case Expr.Format(pieces)         => format(pieces)
    case Expr.Join(left, right)      => join(expr(left), right)

    case negate @ Expr.Negate(operand) =>
      val value = expr(operand)
      // Subtracting from -0.0 instead of 0.0 gives the right sign for zero.
      operand.tpe.known match
        case Type.Float  => Core.Binary(BinaryOp.DecimalSub, Core.Float32Const(-0.0f), value)
        case Type.Double => Core.Binary(BinaryOp.DecimalSub, Core.Float64Const(-0.0), value)
        case tpe         => wholeArithmetic(ArithmeticOp.Subtract, tpe, whole(0, tpe), value, negate.span)

    case Expr.Not(operand) => not(expr(operand))

    case arithmetic @ Expr.Arithmetic(op, left, right) =>
      if op.isShift then Core.Binary(plainOp(op, left.tpe), expr(left), Core.Convert(expr(right), coreType(left.tpe)))
      else if left.tpe.isWhole then wholeArithmetic(op, left.tpe.known, expr(left), expr(right), arithmetic.span)
      else Core.Binary(decimalOp(op), expr(left), expr(right))

    case Expr.Compare(CompareOp.Equal, left, right)    => equal(actual(left.tpe), expr(left), expr(right))
    case Expr.Compare(CompareOp.NotEqual, left, right) => not(equal(actual(left.tpe), expr(left), expr(right)))
    case Expr.Compare(op, left, right) => compare(op, actual(left.tpe), expr(left), expr(right))

    case Expr.Both(left, right)   => both(expr(left), expr(right))
    case Expr.Either(left, right) => Core.If(expr(left), Core.BoolConst(true), expr(right))
    case convert: Expr.Convert    => conversion(convert)

    case Expr.Block(statements, result) =>
      val parts = statements.map(statement) // in the order of the source
      parts.foldRight(expr(result))(_(_))

    // Only one of the branches is compiled.
    case Expr.If(Expr.Builtin(Operation.HasRank(tpe), _, _), thenBranch, elseBranch) =>
      expr(if hasRank(actual(tpe)) then thenBranch else elseBranch)
    case Expr.If(Expr.Builtin(Operation.IsText(tpe), _, _), thenBranch, elseBranch) =>
      expr(if actual(tpe) == Type.String then thenBranch else elseBranch)
    case Expr.If(Expr.Builtin(Operation.IsDecimal(tpe), _, _), thenBranch, elseBranch) =>
      expr(if actual(tpe).isDecimal then thenBranch else elseBranch)
    case Expr.If(Expr.Builtin(Operation.IsFloat(tpe), _, _), thenBranch, elseBranch) =>
      expr(if actual(tpe) == Type.Float then thenBranch else elseBranch)
    case Expr.If(condition, thenBranch, elseBranch) => Core.If(expr(condition), expr(thenBranch), expr(elseBranch))
    case pass: Expr.PassUp                          => passUp(pass)
    case Expr.Match(value, cases)                   => once(expr(value))(matching(_, cases))
    case Expr.While(condition, body)                => loop(expr(condition), expr(body))
    case Expr.Print(pieces, endsLine)               => print(pieces, endsLine)
    case Expr.Invalid                               => throw IllegalArgumentException("a program with errors can't be lowered")

  /** A call that evaluates its receiver first. */
  private def directCall(call: Expr.Call): Core =
    val Expr.Call(function, typeArgs, receiver, _, isExact) = call
    val types = typeArgs.map(actual)
    val name = nameOf(function, types)
    val params = function.typeParams.zip(types).toMap
    // In a function with type parameters, the type is only known here.
    if !isInLibrary then
      for (param, tpe) <- params; needed <- param.requirement; problem <- JsonCode.message(needed.definition, tpe) do throw Mistake(SourceError(problem, call.span))
    val isolation = function.owner.filter(_ => function.isLibrary).flatMap { owner =>
      if owner.isFuture && function.name == "_create" then Some(Isolation.InFuture)
      else if (owner eq DataType.Collection) && function.name.startsWith("_parallel") then Some(Isolation.InParallel)
      else if owner.isImported && !isInLibrary && owner.name == "Server" then Some(Isolation.InRoute)
      else if owner.isImported && !isInLibrary && owner.name == "Listener" then Some(Isolation.InServe)
      else if owner.isImported && !isInLibrary && owner.name == "Stream" then Option.when(!Set("foreach", "foldLeft")(function.name))(Isolation.InStream)
      else if !owner.isShared then None
      else if function.name == "_create" then Some(Isolation.ForShared)
      else Option.when(function.name == "use")(Isolation.InUse)
    }
    if function.isLibrary && function.name == "_create" && function.owner.exists(_.isChannel) then sent += (("Channel", types.head, call.span))
    if !isInLibrary && function.name == "send" && function.owner.exists(owner => owner.isImported && owner.isLibrary && owner.name == "Topic") then sent += (("Topic", types.head, call.span))
    if isolation.contains(Isolation.InStream) && Set("ahead", "from", "groupedWithin", "mapParallel", "merge", "timeout")(function.name) then
      for tpe <- types do sent += ((s"Stream with '${function.name}'", tpe, call.span))
    // In a lambda, the checks see where a function value comes from.
    def isUnnamed(value: Expr) = !value.isInstanceOf[Expr.Read]
    // For the work of a server, only if that doesn't evaluate anything again for each request.
    val isAgain = isolation.exists(kind => kind == Isolation.InServe || kind == Isolation.InRoute) && call.args.lastOption.exists(arg => isUnnamed(arg.value))
    val args = if !isAgain && isolation.exists(kind => kind != Isolation.InFuture && kind != Isolation.ForShared) then call.args.map(arg => arg.copy(value = asLambda(arg.value))) else call.args
    // Behind a trait, the function to call only shows while the program runs.
    val isChosen = !isExact && !function.isPrivate && function.owner.exists(_.isTrait) && types.headOption.exists {
      case data: Type.Data => data.definition.isTrait
      case _               => false
    }
    val known = if function.isLibrary && !isChosen then args.flatMap(arg => knownFunction(arg.value).map(arg.parameter -> _)) else Nil
    val others = args.filter(arg => !known.exists(_._1.eq(arg.parameter)))
    for kind <- isolation; (_, work) <- known do
      isolated += Isolated(kind, work, Option.when(kind == Isolation.InFuture || kind == Isolation.InUse)(types.last), call.span)
    // Each result has only one owner, so it can be changeable. But the elements are used by several threads.
    if isolation.contains(Isolation.InParallel) then spread += actual(receiver.get.tpe) -> call.span
    // The data of a `Shared` can refer to what its functions use from outside, so other threads can reach it.
    val shares = if isolation.exists(kind => kind == Isolation.ForShared || kind == Isolation.InUse) then known.flatMap((_, work) => work.fields.map(field => Core.Share(Core.Local(field.name)))) else Nil
    def complete(self: List[Core]): Core =
      withArguments(function.parameters.filter(p => !known.exists(_._1.eq(p))), others)(default(_, name, params)) { values =>
        val made = callFunction(function, types, self ++ values, known.map((parameter, found) => function.parameters.indexOf(parameter) -> found).toMap, isExact, call.span)
        shares.foldRight(made)(Core.Then(_, _))
      }
    receiver match
      case None                       => complete(Nil)
      case Some(self) if args.isEmpty => complete(List(expr(self)))
      case Some(self)                 => once(expr(self))(value => complete(List(value)))

  private def passUp(pass: Expr.PassUp): Core =
    once(expr(pass.value)) { value =>
      val hasValue = Core.Binary(BinaryOp.Equal, Core.CaseOf(value), Core.Int32Const(pass.dataCase.index))
      val other = pass.error match
        case None => expr(pass.other)
        case Some(error) =>
          names -= error
          bind(error, Core.Field(value, 1 - pass.dataCase.index, 0), expr(pass.other))
      Core.If(hasValue, Core.Field(value, pass.dataCase.index, 0), Core.Return(other, coreType(pass.tpe)))
    }

  /** Returns a function that puts the statement in front of the rest of its block. */
  private def statement(statement: Statement): Core => Core = statement match
    case Statement.Define(variable, InRow(place, columns: Columns.Several)) if !variable.mutable =>
      // Another name for a row, or for a record in it. `needsWhole` has found that only its fields are used.
      rows(variable) = (place, columns)
      identity
    case Statement.Define(variable, value) =>
      expr(value) match
        // Another name for something that has one. Counting a second reference would be useless.
        case Core.Local(name) if !variable.mutable && !mutableNames(name) =>
          names(variable) = name
          identity
        case initial =>
          // In another copy of a generic function, it can have had the name of something else.
          names -= variable
          bind(variable, initial, _)
    case Statement.Run(value) =>
      val first = expr(value)
      Core.Then(first, _)
    case Statement.TakeApart(pattern, value) =>
      val whole = expr(value)
      rest => once(whole)(binding(pattern, _, rest))

  private def bind(variable: Variable, value: Core, rest: Core): Core =
    val (before, last) = split(value)
    before(bindLast(variable, last, rest))

  private def bindLast(variable: Variable, value: Core, rest: Core): Core =
    if variable.mutable then Core.LetMutable(nameFor(variable), value, rest) else Core.Let(nameFor(variable), value, rest)

  private def nameTemporary(): String =
    temporaries += 1
    s".$temporaries" // can't clash with a name in jez

  private def dataOf(tpe: Type): Type.Data = actual(tpe) match
    case data: Type.Data => data
    case other           => throw IllegalArgumentException(s"$other is not data")

  private def both(left: Core, right: Core): Core = (left, right) match
    case (Core.BoolConst(true), other) => other
    case (other, Core.BoolConst(true)) => other
    case _                             => Core.If(left, right, Core.BoolConst(false))

  private def not(value: Core): Core = Core.If(value, Core.BoolConst(false), Core.BoolConst(true))

  private def whole(value: Long, tpe: Type): Core =
    tpe.known match
      case Type.Int                 => Core.Int32Const(value.toInt)
      case small if small.onlyStores => Core.Convert(Core.Int32Const(value.toInt), coreType(small))
      case _                        => Core.IntConst(value)

  /** Evaluates `value` once and gives `body` a way to read it several times. */
  private def once(value: Core)(body: Core => Core): Core =
    val (before, last) = split(value)
    if isFixed(last) then before(body(last))
    else
      val name = nameTemporary()
      before(Core.Let(name, last, body(Core.Local(name))))

  /** Splits a value into what is evaluated before it, such as the check of an
    * index, and the value itself. `jez.core.Counting` can only see that it needs
    * no reference of its own to an element if the name is given to that directly.
    */
  private def split(value: Core): (Core => Core, Core) = value match
    case Core.Then(first, second) =>
      val (before, last) = split(second)
      (rest => Core.Then(first, before(rest)), last)
    // Only the names made here are never used twice.
    case Core.Let(name, inner, body) if name.startsWith(".") =>
      val (before, last) = split(body)
      (rest => Core.Let(name, inner, before(rest)), last)
    case _ => (identity, value)

  /** Lets `body` read a part of `value`, which can change while it has a name. */
  private def at(value: Core)(body: Core => Core): Core = value match
    case place: (Core.Local | Core.Global | Core.Field | Core.TextConst) => body(place)
    case _ =>
      val (before, last) = split(value)
      last match
        case place: (Core.Local | Core.Global | Core.Field | Core.TextConst) => before(body(place))
        case _                                                               => once(value)(body)

  /** Whether the value is a constant, or a part of something that has a name and can't change. */
  private def isFixed(value: Core): Boolean = value match
    case Core.Int32Const(_) | Core.IntConst(_) | Core.TextConst(_) | Core.Global(_, _) => true
    case Core.Local(name)       => !mutableNames(name)
    case Core.Field(place, _, _) => isFixed(place)
    case _                      => false

  /** Evaluates the arguments in the order in which they are written, then what `otherwise` gives for the rest. */
  private def withArguments(params: List[Parameter], args: List[Argument])(otherwise: Parameter => Core)(
      build: List[Core] => Core
  ): Core =
    def evaluate(rest: List[Argument], values: Map[Parameter, Core]): Core = rest match
      case Argument(parameter, value) :: more => once(expr(value))(read => evaluate(more, values.updated(parameter, read)))
      case Nil                                => build(params.map(p => values.getOrElse(p, otherwise(p))))
    if args.map(_.parameter) == params then build(args.map(arg => expr(arg.value))) else evaluate(args, Map.empty)

  // Arrays and strings

  private def newArray(element: Type, capacity: Core, isFull: Boolean): Core =
    val core.Type.Array(found) = coreType(Type.array(element)): @unchecked
    Core.NewArray(found, capacity, isFull)

  /** Lets `fill` give an array its elements. Elements without references can be
    * written to a full array, which makes faster loops than adding them does.
    */
  private def building(element: Type, size: Core)(fill: ((Core, Core) => Core) => Core): Core =
    val isFull = !holdsReferences(actual(element))
    val name = nameTemporary()
    val array = newArray(element, size, isFull)
    if isFull then
      Core.Let(name, array, Core.Then(fill(Core.SetElement(Core.Local(name), _, _)), Core.Local(name)))
    else
      Core.LetMutable(name, array, Core.Then(fill((_, value) => Core.Append(name, value)), Core.Local(name)))

  /** Whether values of this type can hold references. This is also true for some that turn out not to. */
  private def holdsReferences(tpe: Type): Boolean = tpe match
    case Type.Data(DataType.Columns, _)                                => true
    case basic: Type.Basic                                             => basic == Type.String
    case data @ Type.Data(definition, args) if definition.isRecord && !visiting(data) =>
      visiting += data
      val result = (definition.cases.head.fieldTypes(args) ++ bodyTypes(data)).exists(holdsReferences) || countValues(data) > DataTypes.mostInPlace
      visiting -= data
      result
    case _ => true

  /** The records that `holdsReferences` is looking into. */
  private val visiting = mutable.Set.empty[Type]

  private def countValues(tpe: Type): Int = tpe match
    case data @ Type.Data(definition, args) if definition.isRecord => (definition.cases.head.fieldTypes(args) ++ bodyTypes(data)).map(countValues).sum
    case _                                                  => 1

  private def makeArray(element: Type, elements: List[Expr]): Core =
    // The elements come first, because evaluating them can use the array's own memory or stop the program.
    def evaluate(rest: List[Expr], values: List[Core]): Core = rest match
      case value :: others => once(expr(value))(read => evaluate(others, read :: values))
      case Nil =>
        building(element, Core.Int32Const(elements.length)) { set =>
          inOrder(values.reverse.zipWithIndex.map((value, index) => set(Core.Int32Const(index), value)))
        }
    evaluate(elements, Nil)

  private def fillArray(element: Type, size: Expr, index: Variable, value: Expr): Core =
    once(expr(size)) { wanted =>
      val positive = Core.If(Core.Binary(BinaryOp.SignedLess, wanted, Core.Int32Const(0)), Core.Int32Const(0), wanted)
      once(positive) { size =>
        building(element, size) { set =>
          names -= index
          counting(size)(position => Core.Let(nameFor(index), position, set(Core.Local(nameFor(index)), expr(value))))
        }
      }
    }

  /** Evaluates `body` for every number from 0 up to `size`, without `size`. */
  private def counting(size: Core)(body: Core => Core): Core =
    val name = nameTemporary()
    val position = Core.Local(name)
    val next = Core.Assign(name, Core.Binary(BinaryOp.WrappingAdd, position, Core.Int32Const(1)))
    Core.LetMutable(
      name,
      Core.Int32Const(0),
      loop(Core.Binary(BinaryOp.SignedLess, position, size), Core.Then(once(position)(body), next))
    )

  /** Lets `read` use an element, after a check that it exists. The target is evaluated before the index. */
  private def withElement(target: Expr, index: Expr, span: Span)(read: (Core, Core) => Core): Core =
    val found = expr(target)
    val position = expr(index)
    def checked(data: Core): Core = once(position)(index => once(insideOf(data, index, span))(read(data, _)))
    // A variable only needs a second name if the index can give it another value.
    if changesNothing(position) then at(found)(checked) else once(found)(checked)

  /** The position that an index stands for, which can count from the end. Stops the program if there is none. */
  private def insideOf(data: Core, index: Core, span: Span): Core =
    val size = Core.Length(data)
    // For an index below 0 or too large, the sum is in range only if the index counts from the end.
    val fromEnd = once(Core.Binary(BinaryOp.WrappingAdd, index, size)) { position =>
      val stop = Core.StopAtIndex(message("", span), index, size)
      Core.Then(Core.If(Core.Binary(BinaryOp.UnsignedLess, position, size), Core.UnitConst, stop), position)
    }
    Core.If(Core.Binary(BinaryOp.UnsignedLess, index, size), index, fromEnd)

  /** Whether an expression is only a calculation, so that no variable changes. */
  private def changesNothing(value: Core): Boolean = value match
    case Core.Local(_) | Core.Global(_, _) | Core.Int32Const(_) | Core.IntConst(_) => true
    case Core.Binary(_, left, right)                          => changesNothing(left) && changesNothing(right)
    case Core.Checked(_, left, right, _)                      => changesNothing(left) && changesNothing(right)
    case Core.Convert(value, _, _)                            => changesNothing(value)
    case Core.Field(place, _, _)                              => changesNothing(place)
    case Core.Load(place, _, _)                               => changesNothing(place)
    case Core.Length(place)                                   => changesNothing(place)
    case _                                                    => false

  /** Whether the array is that of a `Vector`, whose elements never change. */
  private def isVector(array: Expr): Boolean = array match
    case Expr.Field(vector, _, _, _) => actual(vector.tpe) match
        case Type.Data(DataType.Vector, _) => true
        case _                             => false
    case _ => false

  /** Whether an object can't get something else at this place. */
  private def isStill(place: Core): Boolean = place match
    case Core.Local(_)           => true
    case Core.Field(place, _, _) => isStill(place)
    case _                       => false

  private def readElement(element: Expr.Element): Core =
    withElement(element.target, element.index, element.span) { (data, index) =>
      if element.target.tpe.known != Type.String then Core.Element(data, index)(isVector(element.target) && isStill(data))
      else
        // If every character is one byte, its index is also its position.
        val isPlain = Core.Binary(BinaryOp.Equal, Core.Length(data), Core.ByteLength(data))
        Core.If(isPlain, Core.ByteAt(data, index), Core.Call(Runtime.characterAt, List(data, index)))
    }

  private def changeElement(change: Expr.ChangeElement): Core =
    val value = expr(change.value)
    val found = expr(change.array)
    val position = expr(change.index)
    def store(array: Core): Core =
      once(position) { index =>
        once(value)(value => once(insideOf(array, index, change.span))(Core.SetElement(array, _, value)))
      }
    if changesNothing(position) && changesNothing(value) then at(found)(store) else once(found)(store)

  /** Adds a string to another one. If it is written with values inside, each
    * piece is added on its own, so that no string is made only to be copied.
    */
  private def join(left: Core, right: Expr): Core = right match
    case Expr.Format(pieces) if pieces.forall(isText) =>
      once(left) { start =>
        withValues(pieces) { read =>
          read.foldLeft(start) {
            case (text, (PrintPiece.Characters(more), _))                             => Core.Call(Runtime.join, List(text, Core.TextConst(more)))
            case (text, (PrintPiece.Value(value), found)) if value.tpe.known == Type.Char => Core.Call(Runtime.joinCharacter, List(text, found))
            case (text, (_, found))                                                   => Core.Call(Runtime.join, List(text, found))
          }
        }
      }
    case _ => Core.Call(Runtime.join, List(left, expr(right)))

  private def isText(piece: PrintPiece): Boolean = piece match
    case PrintPiece.Characters(_) => true
    case PrintPiece.Value(value)  => List(Type.Char, Type.String).contains(actual(value.tpe))

  private def format(pieces: List[PrintPiece]): Core = pieces match
    case List(PrintPiece.Value(value)) if actual(value.tpe) == Type.String => expr(value)
    case List(PrintPiece.Value(value)) if actual(value.tpe) == Type.Char   => join(Core.TextConst(""), Expr.Format(pieces))
    case _ =>
      withPieces(pieces) { writes =>
        Core.Then(Core.Call(Runtime.beginText, Nil), Core.Then(inOrder(writes), Core.Call(Runtime.endText, Nil)))
      }

  // Loops

  /** The first number of a range, the last one that can be in it, the step, and
    * whether there are any. A range ends before it gets past the last number.
    */
  private final case class RangeParts(start: Core, last: Core, step: Core, isFilled: Core, tpe: Type)

  private def rangeParts(range: Expr.MakeRange)(use: RangeParts => Core): Core =
    val tpe = range.start.tpe.known
    val (zero, one) = (whole(0, tpe), whole(1, tpe))
    once(expr(range.start)) { start =>
      once(expr(range.end)) { end =>
        once(range.step.fold(one)(expr)) { step =>
          val goesUp = compareWhole(BinaryOp.SignedGreater, step, zero)
          def choose(up: Core, down: Core): Core = goesUp match
            case Core.BoolConst(isUp) => if isUp then up else down
            case test                 => Core.If(test, up, down)
          val isFilled =
            if range.includesEnd then
              choose(Core.Binary(BinaryOp.SignedLessOrEqual, start, end), Core.Binary(BinaryOp.SignedGreaterOrEqual, start, end))
            else choose(Core.Binary(BinaryOp.SignedLess, start, end), Core.Binary(BinaryOp.SignedGreater, start, end))
          // If the range isn't empty, there is a number before the end, so this can't get too big.
          val last =
            if range.includesEnd then end
            else choose(Core.Binary(BinaryOp.WrappingSub, end, one), Core.Binary(BinaryOp.WrappingAdd, end, one))
          val complete = once(last)(last => use(RangeParts(start, last, step, isFilled, tpe)))
          step match
            case Core.Int32Const(value) if value != 0 => complete
            case Core.IntConst(value) if value != 0   => complete
            case _ => stopIf(Core.Binary(BinaryOp.Equal, step, zero), "the step of a range can't be 0", range.span)(complete)
        }
      }
    }

  /** Compares two whole numbers, right away if both are constants. */
  private def compareWhole(op: BinaryOp, left: Core, right: Core): Core = (op, left, right) match
    case (BinaryOp.SignedGreater, Core.Int32Const(a), Core.Int32Const(b)) => Core.BoolConst(a > b)
    case (BinaryOp.SignedGreater, Core.IntConst(a), Core.IntConst(b))     => Core.BoolConst(a > b)
    case _                                                                => Core.Binary(op, left, right)

  private def makeRange(range: Expr.MakeRange): Core =
    val layout = layoutOf(dataOf(Type.range))
    rangeParts(range) { parts =>
      val none = Core.Make(layout, 0, List(1, 0, 1).map(Core.Int32Const(_)))
      Core.If(parts.isFilled, Core.Make(layout, 0, List(parts.start, parts.last, parts.step)), none)
    }

  private def forEach(variable: Variable, values: Expr, body: Expr, goesOn: Option[Expr]): Core =
    going(goesOn.map(expr)) { and =>
      names -= variable
      // Two ways through a chain have the same body, so that nested loops don't take twice as long to compile.
      lazy val inside = expr(body)
      def passing(value: Core): Core = Core.Let(nameFor(variable), value, inside)
      values match
        case call: Expr.Call if !call.isExact && stepsOf(call).isDefined =>
          withStart(stepsOf(call).get._1) { start =>
            val chain = startingAt(call, start)
            forEachOf(chain, start, stepsOf(chain).get._2, passing, and)
          }
        case Expr.Read(ChainOf(chain)) => overChain(chain, passing, and)
        // The most common loop gets the simplest form.
        case Expr.MakeRange(start, end, false, None) =>
          val tpe = start.tpe.known
          val name = nameTemporary()
          val current = Core.Local(name)
          once(expr(start)) { start =>
            once(expr(end)) { end =>
              val next = Core.Assign(name, Core.Binary(BinaryOp.WrappingAdd, current, whole(1, tpe)))
              Core.LetMutable(name, start, loop(and(Core.Binary(BinaryOp.SignedLess, current, end)), Core.Then(passing(current), next)))
            }
          }
        case range: Expr.MakeRange => rangeParts(range)(overRange(_, passing, and))
        case _                     => overElements(actual(values.tpe), expr(values), passing, and)
    }

  /** Gives `body` a way to add the condition of a loop in the library to another one. */
  private def going(condition: Option[Core])(body: (Core => Core) => Core): Core =
    body(test => condition.fold(test)(both(test, _)))

  private def overElements(tpe: Type, values: Core, body: Core => Core, and: Core => Core): Core =
    /** Goes through elements whose number can change. */
    def upTo(size: Core)(body: Core => Core): Core =
      val name = nameTemporary()
      val position = Core.Local(name)
      val next = Core.Assign(name, Core.Binary(BinaryOp.WrappingAdd, position, Core.Int32Const(1)))
      Core.LetMutable(name, Core.Int32Const(0), loop(and(Core.Binary(BinaryOp.SignedLess, position, size)), Core.Then(once(position)(body), next)))
    /** Reads the array in a field of an object. */
    def inField(place: Core, index: Int)(use: Core => Core): Core = at(Core.Load(place, 0, index))(use)
    def reading(place: Core, field: Int, index: Core): Core = inField(place, field)(Core.Element(_, index)())

    tpe match
      case Type.String => once(values)(overText(_, body, and))
      case Type.Data(definition @ (DataType.Range | DataType.LongRange), _) =>
        val number = if definition eq DataType.Range then Type.Int else Type.Long
        once(values) { range =>
          val List(start, last, step) = List.tabulate(3)(Core.Field(range, 0, _))
          val goesUp = Core.Binary(BinaryOp.SignedGreater, step, whole(0, number))
          val isFilled = Core.If(goesUp, Core.Binary(BinaryOp.SignedLessOrEqual, start, last), Core.Binary(BinaryOp.SignedGreaterOrEqual, start, last))
          overRange(RangeParts(start, last, step, isFilled, number), body, and)
        }
      case Type.Data(definition @ (DataType.Array | DataType.Vector | DataType.Items), _) =>
        once(values)(array => once(Core.Length(array))(size => upTo(size)(index => body(Core.Element(array, index)(definition eq DataType.Vector)))))
      case Type.Data(DataType.MtVector, _) =>
        once(values)(vector => upTo(inField(vector, 0)(Core.Length(_)))(index => body(reading(vector, 0, index))))
      // The table of these two never changes, so its arrays only have to be read once.
      case Type.Data(DataType.Set, _) =>
        once(values)(table => once(Core.Load(table, 0, 1))(keys => once(Core.Length(keys))(size => upTo(size)(index => body(Core.Element(keys, index)(true))))))
      case Type.Data(DataType.Map, args) =>
        val pair = layoutOf(Type.tuple(args))
        once(values) { table =>
          once(Core.Load(table, 0, 1)) { keys =>
            once(Core.Load(table, 0, 2)) { all =>
              once(Core.Length(keys)) { size =>
                upTo(size)(index => once(Core.Element(keys, index)(true))(key => once(Core.Element(all, index)(true))(value => body(Core.Make(pair, 0, List(key, value))))))
              }
            }
          }
        }
      case Type.Data(DataType.MtSet, _) =>
        once(values)(table => upTo(inField(table, 1)(Core.Length(_)))(index => body(reading(table, 1, index))))
      case Type.Data(DataType.MtMap, args) =>
        val pair = layoutOf(Type.tuple(args))
        once(values) { table =>
          upTo(inField(table, 1)(Core.Length(_))) { index =>
            once(reading(table, 1, index))(key => once(reading(table, 2, index))(value => body(Core.Make(pair, 0, List(key, value)))))
          }
        }
      case Type.Data(DataType.List, _) =>
        val name = nameTemporary()
        val rest = Core.Local(name)
        val isCons = Core.Binary(BinaryOp.Equal, Core.CaseOf(rest), Core.Int32Const(0))
        once(values) { list =>
          Core.LetMutable(name, list, loop(and(isCons), Core.Then(body(Core.Field(rest, 0, 0)), Core.Assign(name, Core.Field(rest, 0, 1)))))
        }
      case Type.Data(DataType.Option, _) =>
        // Nothing holds on to a value while the loop waits for the next one.
        val name = nameTemporary()
        val current = Core.Local(name)
        val none = Core.Make(layoutOf(dataOf(tpe)), 1, Nil)
        val isSome = Core.Binary(BinaryOp.Equal, Core.CaseOf(current), Core.Int32Const(0))
        val value = nameTemporary()
        val round = Core.Let(value, Core.Field(current, 0, 0), Core.Then(Core.Assign(name, none), body(Core.Local(value))))
        Core.LetMutable(name, none, loop(and(Core.Then(Core.Assign(name, values), isSome)), round))
      case Type.Data(DataType.MtList, args) =>
        val name = nameTemporary()
        val next = Core.Local(name)
        val isNode = Core.Binary(BinaryOp.Equal, Core.CaseOf(next), Core.Int32Const(0))
        once(values) { list =>
          val round = once(Core.Field(next, 0, 0))(node => Core.Then(body(Core.Load(node, 0, 0)), Core.Assign(name, Core.Load(node, 0, 1))))
          Core.LetMutable(name, Core.Load(list, 0, 0), loop(and(isNode), round))
        }
      case Type.Data(DataType.Lazy, args) =>
        val current = nameTemporary()
        val none = Core.Make(layoutOf(Type.option(args.head).asInstanceOf[Type.Data]), 1, Nil)
        once(callLibrary("_started", args, values)) { next =>
          val found = Core.Then(Core.Assign(current, callLibrary("_nextOf", args, next)), Core.Binary(BinaryOp.Equal, Core.CaseOf(Core.Local(current)), Core.Int32Const(0)))
          val value = nameTemporary()
          val round = Core.Let(value, Core.Field(Core.Local(current), 0, 0), Core.Then(Core.Assign(current, none), body(Core.Local(value))))
          // The steps must not run for another element if the loop has all that it needs.
          Core.LetMutable(current, none, loop(both(and(Core.BoolConst(true)), found), round))
        }
      case data @ Type.Data(definition, _) if definition.isCollection =>
        // The loop holds the array, so the collection can change meanwhile.
        once(callMethod(data, "_toArray", values))(array => once(Core.Length(array))(size => upTo(size)(index => body(Core.Element(array, index)()))))
      case other => throw IllegalArgumentException(s"$other has no elements")

  // Columns

  /** The columns for the values of a type. The fields of records and tuples
    * have columns of their own, also if they are in another record.
    */
  private enum Columns:
    case One(index: Int, tpe: Type)
    case Several(tpe: Type.Data, parts: List[Columns])

  /** A row of some columns. Both parts can be read several times. */
  private final case class RowPlace(columns: Core, index: Core)

  /** Where the rows are that are read by column. */
  private val rows = mutable.Map.empty[Variable, (RowPlace, Columns)]

  private def columnsFor(tpe: Type): Columns =
    var count = 0
    def visit(tpe: Type, around: Set[Type]): Columns = tpe match
      case data @ Type.Data(definition, args)
          if definition.isRecord && (definition.isTuple || !definition.isLibrary) && !around(data)
            && definition.cases.head.parameters.nonEmpty && !definition.cases.head.fieldTypes(args).contains(Type.Unit) =>
        Columns.Several(data, definition.cases.head.fieldTypes(args).map(visit(_, around + data)))
      case other =>
        count += 1
        Columns.One(count - 1, other)
    visit(actual(tpe), Set.empty)

  private def isStoredByField(tpe: Type): Boolean = columnsFor(tpe) match
    case _: Columns.Several => true
    case _: Columns.One     => false

  private def columnTypes(columns: Columns): List[Type] = columns match
    case Columns.One(_, tpe)       => List(tpe)
    case Columns.Several(_, parts) => parts.flatMap(columnTypes)

  private def readColumns(columns: Columns, place: RowPlace): Core = columns match
    case Columns.One(index, _)       => Core.Element(Core.Field(place.columns, 0, index), place.index)()
    case Columns.Several(tpe, parts) => makeRecord(tpe, parts.map(readColumns(_, place)), Span(0, 0))

  /** A row that is read by column, or a field in one. */
  private object InRow:
    def unapply(value: Expr): Option[(RowPlace, Columns)] = value match
      case Expr.Read(variable) => rows.get(variable)
      case Expr.Field(target, _, index, _) =>
        unapply(target).collect { case (place, Columns.Several(_, parts)) => (place, parts(index)) }
      case _ => None

  /** Whether code uses a row other than by its fields. A function value inside it can only hold the whole row. */
  private def needsWhole(row: Variable, code: Any): Boolean =
    // Variables that are only other names for the row or a record in it.
    val same = mutable.Set(row)
    def isRecord(value: Expr): Boolean = value match
      case Expr.Read(variable)        => same(variable) && isStoredByField(variable.tpe)
      case Expr.Field(target, _, _, tpe) => isRecord(target) && isStoredByField(tpe)
      case _                          => false
    def visit(part: Any, isInside: Boolean): Boolean = part match
      case Statement.Define(variable, value) if !variable.mutable && isRecord(value) =>
        same += variable
        false
      case Expr.Field(Expr.Read(variable), _, _, _) if same(variable) => isInside
      case Expr.Read(variable)                   => same(variable)
      case Expr.Lambda(_, body)                  => visit(body, true)
      case _: (Type | Signature | DataCase | Parameter) => false
      case parts: Iterable[?]                    => parts.exists(visit(_, isInside))
      case part: Product                         => part.productIterator.exists(visit(_, isInside))
      case _                                     => false
    visit(code, false)

  // Collections

  /** Puts the results of a loop in an array. */
  private def collect(collected: Expr.Collected): Core =
    val Expr.Collected(result, element, size, body) = collected
    /** The number of rounds and the way to go through them, if every one gives an element. */
    body match
      case Expr.ForEach(variable, Expr.Read(ChainOf(chain)), Expr.Collect(`result`, value), None)
          if chain.steps.forall(_.keepsSize) && hasPositions(chain.source) && !holdsReferences(actual(element)) =>
        once(sizeOf(chain.source)) { size =>
          building(element, size) { set =>
            names -= variable
            withStates(chain.steps) { steps =>
              counting(size)(index => through(steps, elementAt(chain.source, index), identity)(result => Core.Let(nameFor(variable), result, set(index, expr(value)))))
            }
          }
        }
      case Expr.ForEach(variable, values, Expr.Collect(`result`, value), None)
          if size.isDefined && !isChain(values) && isArray(values.tpe) && !holdsReferences(actual(element)) =>
        once(expr(values)) { array =>
          once(Core.Length(array)) { size =>
            building(element, size) { set =>
              names -= variable
              counting(size)(index => Core.Let(nameFor(variable), Core.Element(array, index)(), set(index, expr(value))))
            }
          }
        }
      case Expr.ForEach(variable, Expr.MakeRange(start, end, false, None), Expr.Collect(`result`, value), None)
          if start.tpe.known == Type.Int && !holdsReferences(actual(element)) =>
        once(expr(start)) { start =>
          once(expr(end)) { end =>
            val isFilled = Core.Binary(BinaryOp.SignedLess, start, end)
            once(Core.If(isFilled, Core.Binary(BinaryOp.WrappingSub, end, start), Core.Int32Const(0))) { size =>
              once(roomFor(size)) { size =>
                building(element, size) { set =>
                  names -= variable
                  counting(size)(index => Core.Let(nameFor(variable), Core.Binary(BinaryOp.WrappingAdd, start, index), set(index, expr(value))))
                }
              }
            }
          }
        }
      case _ =>
        val capacity = size.fold(Core.Int32Const(0))(expr)
        val name = nameFor(result)
        Core.LetMutable(name, newArray(element, capacity, isFull = false), Core.Then(expr(body), Core.Local(name)))

  /** Stops the program if there are more elements than an array can have. */
  private def roomFor(size: Core): Core =
    val isTooMany = Core.Binary(BinaryOp.SignedLess, size, Core.Int32Const(0))
    Core.Then(Core.If(isTooMany, Core.Stop("a collection can't have more than 2147483647 elements"), Core.UnitConst), size)

  // Chains

  /** The chain that a variable stands for. */
  private object ChainOf:
    def unapply(variable: Variable): Option[Chain] = knownChain.collect { case (`variable`, chain) => chain }

  private def isChain(value: Expr): Boolean = value match
    case Expr.Read(ChainOf(_)) => true
    case _                     => false

  /** A call of a method on the result of a step such as `map` or `filter`. If nobody
    * can notice, the method goes through the collection in front of these steps,
    * and each element passes all of them before the next one starts. So no
    * collection holds the results in between.
    */
  private object OnChain:
    def unapply(call: Expr.Call): Option[Core] =
      if call.isExact || !call.function.isLibrary then None
      else
        call.receiver.flatMap {
          case Expr.Read(ChainOf(chain)) =>
            // Such a method was chosen because it needs no more than this.
            if call.function.name == "_expected" then
              val isKnown = chain.steps.forall(_.keepsSize) && hasPositions(chain.source)
              Some(if isKnown then sizeOf(chain.source) else Core.Int32Const(0))
            else
              val types = call.typeArgs.map(actual)
              val known = call.args.flatMap(arg => functionInChain(arg.value).map(arg.parameter -> _))
              val others = call.args.filter(arg => !known.exists(_._1.eq(arg.parameter)))
              val name = request(call.function, types, known.map((parameter, found) => parameter.variable -> found).toMap, Some(chain), chainPlace)
              Some(callOnChain(name, call.function, types, chain.params.map(p => Core.Local(p.name)), known, others, call.span))
          case receiver: Expr.Call =>
            for
              method <- DataType.Collection.methods.get(call.function.name) if !method.name.startsWith("_parallel") && !call.function.owner.exists(_ eq DataType.Lazy)
              passing = collectionMethods.passing(method) if passing != Chains.Passing.Never
              owner <- call.function.owner if owner.isCollection || (owner eq DataType.Collection)
              (source, steps) <- stepsOf(receiver)
              if call.args.forall(arg => functionInChain(arg.value).isDefined || !actual(arg.value.tpe).isInstanceOf[Type.Function])
            yield withStart(source)(source => joined(call.copy(receiver = Some(startingAt(receiver, source)))(call.span), method, passing, source, steps))
          case _ => None
        }

  /** The steps in front of a method, with the collection where they start. */
  private def stepsOf(receiver: Expr): Option[(Expr, List[Step])] = receiver match
    case call @ Expr.Call(function, _, Some(before), args, false)
        if function.isLibrary && function.owner.exists(owner => (owner eq DataType.Collection) || owner.isCollection) && isOrdered(call.tpe) && canStartChain(before.tpe) && !isChain(before) =>
      val step = args match
        case List(Argument(_, value)) if Chains.applying(function.name)                    => functionInChain(value).map(Step.Apply(function.name, _))
        case List(Argument(_, value)) if Chains.counting(function.name) && isSimple(value) => Some(Step.Count(function.name, expr(value)))
        case Nil if function.name == Chains.numbering                                      => Some(Step.Number(dataOf(elementTypes(actual(call.tpe)).head)))
        case _                                                                             => None
      step.flatMap { step =>
        def first = before match
          // Nothing can change these until the steps run.
          case Expr.Call(start, _, Some(values), Nil, false) if start.name == "lazy" && isLazy(before.tpe) && !dataOf(values.tpe).definition.isChangeable && !isChain(values) => Some((values, List(step)))
          // A collection with a method of its own, such as 'take' of a 'Vector', does that faster.
          case _ => Option.when(function.owner.exists(owner => (owner eq DataType.Collection) || (owner eq DataType.Lazy)))((before, List(step)))
        stepsOf(before).fold(first)((source, steps) => Some((source, steps :+ step)))
      }
    case _ => None

  /** Names what a chain starts with, so that both ways to evaluate the chain can use it. */
  private def withStart(start: Expr)(body: Expr => Core): Core =
    def named(value: Expr)(body: Expr => Core): Core = value match
      case Expr.Read(variable) if !variable.mutable => body(value)
      case _: Expr.WholeNumber                      => body(value)
      case _ =>
        val variable = Variable("start", value.tpe, mutable = false)
        val from = expr(value)
        Core.Let(nameFor(variable), from, body(Expr.Read(variable)))
    start match
      case range @ Expr.MakeRange(from, end, false, None) => named(from)(from => named(end)(end => body(Expr.MakeRange(from, end, false, None)(range.span))))
      case _                                              => named(start)(body)

  /** The same steps after another start. */
  private def startingAt(receiver: Expr.Call, start: Expr): Expr.Call =
    val before = receiver.receiver.get match
      case call: Expr.Call if stepsOf(call).isDefined => startingAt(call, start)
      case _                                          => start
    receiver.copy(receiver = Some(before))(receiver.span)

  /** Whether a type keeps its elements as they are given, which a `Set` doesn't. */
  private def isOrdered(tpe: Type): Boolean = actual(tpe) match
    case Type.Data(DataType.Vector | DataType.List | DataType.Array | DataType.MtVector | DataType.Lazy, _) => true
    case _                                                                                  => false

  private def isLazy(tpe: Type): Boolean = actual(tpe) match
    case Type.Data(DataType.Lazy, _) => true
    case _                           => false

  private def canStartChain(tpe: Type): Boolean = actual(tpe) match
    case Type.Data(DataType.Dataset | DataType.Option, _) => false
    case Type.Data(definition, _)                         => (definition eq DataType.Array) || definition.isCollection
    case _                                                => false

  /** The function of a lambda, which is the same one if the lambda is lowered again. */
  private def inChain(lambda: Expr.Lambda): KnownFunction =
    val values = captured(lambda).map(variable => Core.Local(nameFor(variable)))
    Option(chained.get(lambda)).collect { case (around, used, found) if around == current && used == values => found }.getOrElse {
      val made = functionOf(lambda)
      val _ = chained.put(lambda, (current, values, made))
      made
    }

  /** The function that an argument stands for. */
  private def functionInChain(value: Expr): Option[KnownFunction] = value match
    case lambda: Expr.Lambda => Some(inChain(lambda))
    case Expr.Read(variable) => knownFunctions.get(variable)
    case _                   => None

  /** Evaluates a call in one loop with the `steps` in front of it, if that turns out to be possible. */
  private def joined(call: Expr.Call, method: Signature, passing: Chains.Passing, start: Expr, steps: List[Step]): Core =
    val data = dataOf(call.receiver.get.tpe)
    val owner = Members.as(data, DataType.Collection).get
    val types = data :: owner.args ++ call.typeArgs.map(actual).takeRight(method.ownTypeParams.length)
    val args = call.args.map(arg => arg.copy(parameter = method.parameters(call.function.parameters.indexWhere(_ eq arg.parameter))))
    val known = args.flatMap(arg => functionInChain(arg.value).map(arg.parameter -> _))
    val others = args.filter(arg => !known.exists(_._1.eq(arg.parameter)))
    val startType = actual(start.tpe)
    val source = start match
      case Expr.MakeRange(from, _, false, None) if from.tpe.known == Type.Int => Source.Numbers(core.Param("start", core.Type.Int32), core.Param("end", core.Type.Int32))
      case _                                                                  => Source.Items(startType, core.Param("source", coreType(startType)), keyOf(startType))
    val name = request(method, types, known.map((parameter, found) => parameter.variable -> found).toMap, Some(Chain(source, steps)), if isInLibrary then chainPlace else placeAt(call.span))
    val areSimple = others.forall(arg => isSimple(arg.value))
    val functions = known.map(_._2) ++ steps.flatMap(_.function)
    val inputTypes = startType :: others.map(arg => actual(arg.value.tpe)) ++ functions.flatMap(_.tpe.params)
    val inputs = inputTypes.map(Use("", _, isInLibrary = false)) ++ functions.flatMap(_.uses)
    val isWhole = passing == Chains.Passing.Whole && !steps.exists(_.endsEarly)
    // Nobody can see the order of functions that only calculate, as long as all of them run and at most
    // one of them can stop the program or go on forever. With two, one loop could meet the other one first.
    def keepsFailure(answers: Answers) =
      val ofSteps = steps.flatMap(_.function).count(work => !answers.effects.alwaysEnds(work.name))
      ofSteps == 0 || isWhole && ofSteps == 1 && !answers.canFail(name, known.map(_._2), steps.flatMap(_.function))
    def isAllowed(answers: Answers) =
      areSimple && keepsFailure(answers) && answers.onlyCalculates(name, inputs) || canWait(startType, steps, answers)
    def isPossible = later(isAllowed)
    if !isLazy(data) && !isInLibrary then
      for place <- placeAt(call.span) do
        val all = (steps.map(_.method) :+ (if method.name == "_joinedBy" then "join" else method.name)).map(name => s"'$name'")
        val isReached = isUsed
        val isInner = isPart
        val named = s"${all.init.mkString(", ")} and ${all.last}"
        chainNotes += { answers =>
          val note =
            if without(Pass.Fusion) then s"$named run one after the other, because JEZ_WITHOUT says so"
            else if isAllowed(answers) then s"$named share one loop"
            else
              val reason =
                if !areSimple then s"an argument of ${all.last} has to be calculated between them"
                else if !keepsFailure(answers) then "more than one of them can stop the program or go on forever, and the first one has to do so first"
                else "their functions use data that can change, or do more than calculate"
              s"$named run one after the other and make a collection for each step, because $reason. 'lazy' in front of them asks for one loop"
          Option.when(isReached(answers) && (!isInner || isAllowed(answers)))(place -> note)
        }

    val from = start match
      case Expr.MakeRange(from, end, _, _) if source.isInstanceOf[Source.Numbers] => List(expr(from), expr(end))
      case _                                                                      => List(expr(start))
    /** The steps use the values from now, even if the other arguments change a variable. */
    def withFields(rest: List[Core], values: List[Core])(body: List[Core] => Core): Core = rest match
      case field :: more => once(field)(value => withFields(more, values :+ value)(body))
      case Nil           => body(values)
    val together = withFields(steps.flatMap(_.values.map(_._1)), Nil)(fields => callOnChain(name, method, types, from ++ fields, known, others, call.span))
    // Lazy steps are meant to run like that.
    if isLazy(data) then together
    else if without(Pass.Fusion) then directCall(call)
    else
      val (around, wasPart) = (isUsed, isPart)
      isPart = true
      isUsed = answers => around(answers) && !isAllowed(answers)
      val apart =
        try directCall(call)
        finally
          isUsed = around
          isPart = wasPart
      Core.If(isPossible, together, apart)

  private def alwaysEnd(steps: List[Step], answers: Answers): Boolean =
    steps.flatMap(_.function).forall(work => answers.effects.alwaysEnds(work.name))

  /** Whether nothing that happens in the meantime can change what the steps give, or tell when they run. */
  private def canWait(start: Type, steps: List[Step], answers: Answers): Boolean =
    alwaysEnd(steps, answers) && answers.canShare(start)
      && steps.flatMap(_.function).forall(work => answers.isSafe(work) && work.tpe.params.forall(answers.canShare))

  /** Goes through the results of some steps, in one loop with them if that turns out to be possible. */
  private def forEachOf(values: Expr.Call, start: Expr, steps: List[Step], body: Core => Core, and: Core => Core): Core =
    val startType = actual(start.tpe)
    // The steps use the values from now, even if the body changes a variable.
    def fixed(rest: List[Step], done: List[Step])(use: List[Step] => Core): Core = rest match
      case Step.Count(kind, count) :: more => withCopies(List(count))(copies => fixed(more, done :+ Step.Count(kind, copies.head))(use))
      case Step.Apply(kind, work) :: more =>
        withCopies(work.fields.map(field => Core.Local(field.name))) { copies =>
          val fields = work.fields.zip(copies).map { case (field, copy) => core.Param(copy.name, field.tpe) }
          fixed(more, done :+ Step.Apply(kind, work.copy(fields = fields)))(use)
        }
      case step :: more => fixed(more, done :+ step)(use)
      case Nil          => use(done)
    val together = fixed(steps, Nil) { steps =>
      start match
        case Expr.MakeRange(from, end, false, None) if from.tpe.known == Type.Int => withCopies(List(expr(from), expr(end))) { copies =>
          val List(first, last) = copies.map(copy => core.Param(copy.name, core.Type.Int32)): @unchecked
          overChain(Chain(Source.Numbers(first, last), steps), body, and)
        }
        case _ => withCopies(List(expr(start)))(copies => overChain(Chain(Source.Items(startType, core.Param(copies.head.name, coreType(startType)), ""), steps), body, and))
    }
    if isLazy(values.tpe) then together
    else if without(Pass.Fusion) then overElements(actual(values.tpe), directCall(values), body, and)
    else Core.If(later(canWait(startType, steps, _)), together, overElements(actual(values.tpe), directCall(values), body, and))

  /** Gives each value a name of its own. */
  private def withCopies(values: List[Core])(body: List[Core.Local] => Core): Core =
    val copies = values.map(value => nameTemporary() -> value)
    copies.foldRight(body(copies.map((name, _) => Core.Local(name)))) { case ((name, value), rest) => Core.Let(name, value, rest) }

  /** Calls the function `name`, which `request` has made from `method` for a chain. `values` are those that the chain needs. */
  private def callOnChain(
      name: String,
      method: Signature,
      typeArgs: List[Type],
      values: List[Core],
      known: List[(Parameter, KnownFunction)],
      others: List[Argument],
      span: Span
  ): Core =
    def functionFor(parameter: Parameter) = known.collectFirst { case (`parameter`, function) => function }
    withArguments(method.parameters.filter(functionFor(_).isEmpty), others)(default(_, nameOf(method, typeArgs), method.typeParams.zip(typeArgs).toMap)) { found =>
      val rest = found.iterator
      val args = method.parameters.flatMap(parameter => functionFor(parameter).fold(List(rest.next()))(_.fields.map(field => Core.Local(field.name))))
      Core.Call(name, values ++ args ++ Option.when(stops.canStop(method))(callPlace(span)))
    }

  /** Whether evaluating something does nothing else, so that it doesn't matter when it happens. */
  private def isSimple(value: Expr): Boolean = value match
    case _: (Expr.WholeNumber | Expr.DecimalNumber | Expr.Bool | Expr.Character | Expr.Text | Expr.Read | Expr.ReadValue) | Expr.UnitValue => true
    // The smallest whole number has no opposite.
    case Expr.Negate(operand) => (mode == BuildMode.Release || operand.isInstanceOf[Expr.WholeNumber] || actual(operand.tpe).holdsDecimal) && isSimple(operand)
    case Expr.MakeArray(_, elements)                                                                                                      => elements.forall(isSimple)
    case _                                                                                                                                => false

  private def overChain(chain: Chain, body: Core => Core, around: Core => Core): Core = withStates(chain.steps) { steps =>
    def round(value: Core): Core = through(steps, value, around)(body)
    def and(test: Core): Core = goingOn(steps, around)(test)
    chain.source match
      case Source.Items(tpe, place, _) => overElements(tpe, Core.Local(place.name), round, and)
      case Source.Numbers(start, end) =>
        val name = nameTemporary()
        val current = Core.Local(name)
        val next = Core.Assign(name, Core.Binary(BinaryOp.WrappingAdd, current, Core.Int32Const(1)))
        val isInside = Core.Binary(BinaryOp.SignedLess, current, Core.Local(end.name))
        Core.LetMutable(name, Core.Local(start.name), loop(and(isInside), Core.Then(once(current)(round), next)))
  }

  /** Adds to the condition of a loop that it ends as soon as nothing gets through the `steps` behind it any more. */
  private def goingOn(steps: List[(Step, String)], and: Core => Core)(test: Core): Core =
    val conditions = steps.collect {
      case (Step.Count("take", _), left)        => Core.Binary(BinaryOp.SignedGreater, Core.Local(left), Core.Int32Const(0))
      case (Step.Apply("takeWhile", _), goesOn) => Core.Local(goesOn)
    }
    conditions.foldRight(and(test))(both)

  /** Gives each step a variable that lives as long as the loop, if it needs one. */
  private def withStates(steps: List[Step])(body: List[(Step, String)] => Core): Core =
    val states = steps.map(_ -> nameTemporary())
    states.foldRight(body(states)) { case ((step, name), rest) =>
      step match
        case Step.Count(_, count)                         => Core.LetMutable(name, count, rest)
        case Step.Number(_)                               => Core.LetMutable(name, Core.Int32Const(0), rest)
        case Step.Apply("takeWhile" | "dropWhile", _)     => Core.LetMutable(name, Core.BoolConst(true), rest)
        case Step.Apply(_, _)                             => rest
    }

  /** Lets one element pass the steps, and gives what comes out to `body`. */
  private def through(steps: List[(Step, String)], value: Core, and: Core => Core)(body: Core => Core): Core = steps match
    case Nil => body(value)
    case (step, state) :: others =>
      val current = Core.Local(state)
      def rest(value: Core): Core = through(others, value, and)(body)
      def countingDown = Core.Assign(state, Core.Binary(BinaryOp.WrappingSub, current, Core.Int32Const(1)))
      step match
        case Step.Count("take", _) => once(value)(value => Core.Then(countingDown, rest(value)))
        case Step.Count(_, _) =>
          once(value)(value => Core.If(Core.Binary(BinaryOp.SignedGreater, current, Core.Int32Const(0)), countingDown, rest(value)))
        case Step.Number(pair) =>
          once(value) { value =>
            withCopies(List(current)) { copies =>
              val index = copies.head
              Core.Then(Core.Assign(state, Core.Binary(BinaryOp.WrappingAdd, index, Core.Int32Const(1))), rest(Core.Make(layoutOf(pair), 0, List(value, index))))
            }
          }
        case Step.Apply(kind, function) =>
          def result(input: Core) = Core.Call(function.name, function.fields.map(field => Core.Local(field.name)) :+ input)
          kind match
            case "map"       => rest(result(value))
            case "filter"    => once(value)(value => Core.If(result(value), rest(value), Core.UnitConst))
            case "takeWhile" => once(value)(value => Core.If(result(value), rest(value), Core.Assign(state, Core.BoolConst(false))))
            case "dropWhile" =>
              once(value) { value =>
                val stillDrops = Core.If(current, Core.Then(Core.Assign(state, result(value)), current), Core.BoolConst(false))
                Core.If(stillDrops, Core.UnitConst, rest(value))
              }
            case _ => overElements(function.tpe.result, result(value), rest, goingOn(others, and))

  /** Whether each element has a known position, if all steps are `map`. */
  private def hasPositions(source: Source): Boolean = source match
    case Source.Items(tpe, _, _) => isArray(tpe)
    case _: Source.Numbers       => true

  private def sizeOf(source: Source): Core = source match
    case Source.Items(_, place, _) => Core.Length(Core.Local(place.name))
    case Source.Numbers(start, end) =>
      val (first, last) = (Core.Local(start.name), Core.Local(end.name))
      once(Core.If(Core.Binary(BinaryOp.SignedLess, first, last), Core.Binary(BinaryOp.WrappingSub, last, first), Core.Int32Const(0)))(roomFor)

  private def elementAt(source: Source, index: Core): Core = source match
    case Source.Items(tpe, place, _) =>
      val isSteady = actual(tpe) match
        case Type.Data(DataType.Vector, _) => true
        case _                             => false
      Core.Element(Core.Local(place.name), index)(isSteady)
    case Source.Numbers(start, _)  => Core.Binary(BinaryOp.WrappingAdd, Core.Local(start.name), index)

  private def isArray(tpe: Type): Boolean = actual(tpe) match
    case Type.Data(DataType.Array | DataType.Vector | DataType.Items, _) => true
    case _                                                               => false

  /** Makes a collection from an array that nothing else uses. */
  private def fromArray(array: Expr, tpe: Type): Core = tpe match
    case Type.String => callLibrary("_textOf", Nil, expr(array))
    case Type.Data(DataType.List, args) =>
      array match
        case Expr.MakeArray(_, elements) =>
          val layout = layoutOf(dataOf(tpe))
          def evaluate(rest: List[Expr], values: List[Core]): Core = rest match
            case value :: others => once(expr(value))(read => evaluate(others, read :: values))
            case Nil             => values.foldLeft(Core.Make(layout, 1, Nil))((list, value) => Core.Make(layout, 0, List(value, list)))
          evaluate(elements, Nil)
        case _ => callLibrary("_listOf", args, expr(array))
    case Type.Data(DataType.MtVector, _) => Core.Call(constructor(dataOf(tpe)), List(expr(array)))
    case Type.Data(DataType.MtList, args) => callLibrary("_mtListOf", args, expr(array))
    case Type.Data(DataType.Dataset, args) => callLibrary("_datasetOf", args, expr(array))
    case Type.Data(DataType.Map, args)    => callLibrary("_mapOf", args, expr(array))
    case Type.Data(DataType.MtMap, args)  => callLibrary("_mtMapOf", args, expr(array))
    case Type.Data(DataType.Set, args)    => callLibrary("_setOf", args, expr(array))
    case Type.Data(DataType.MtSet, args)  => callLibrary("_mtSetOf", args, expr(array))
    case Type.Data(DataType.Lazy, args)      => callLibrary("_lazyOf", args, expr(array))
    case Type.Data(DataType.SortedMap, args) => callLibrary("_sortedMapOf", args, expr(array))
    case Type.Data(DataType.SortedSet, args) => callLibrary("_sortedSetOf", args, expr(array))
    case _                                => expr(array) // an array, or a vector, which is stored as one

  private def builtin(builtin: Expr.Builtin): Core =
    def arg(index: Int): Expr = builtin.args(index)
    def onElement(use: (Core, Core) => Core): Core =
      val index = expr(arg(1))
      if changesNothing(index) then at(expr(arg(0)))(use(_, index)) else once(expr(arg(0)))(use(_, index))
    def changing(use: (Core, Core, Core) => Core): Core =
      once(expr(arg(0)))(array => once(expr(arg(1)))(index => once(expr(arg(2)))(use(array, index, _))))
    builtin.operation match
      case Operation.Get    => onElement(Core.Element(_, _)())
      case Operation.Take   => onElement(Core.Take(_, _))
      case Operation.Set    => changing(Core.SetElement(_, _, _))
      case Operation.Put    => changing(Core.Put(_, _, _))
      case Operation.Resize => onElement(Core.Resize(_, _))
      case Operation.Room =>
        val core.Type.Array(element) = coreType(builtin.tpe): @unchecked
        once(expr(arg(0)))(size => Core.NewArray(element, size, isFull = false))
      case Operation.Push =>
        val Expr.ReadObject(target, field, _) = arg(0): @unchecked
        val index = storedFields(dataOf(target.tpe).definition).indexOf(field)
        once(expr(target))(place => Core.AppendTo(place, 0, index, expr(arg(1))))
      case Operation.IsOnly =>
        expr(arg(0)) match
          case place: (Core.Local | Core.Field) => Core.IsOnly(place)
          case value =>
            // No longer than necessary, because the name could count as another reference.
            val name = s"only${nameTemporary()}"
            Core.Let(name, value, Core.IsOnly(Core.Local(name)))
      case Operation.Share => at(expr(arg(0)))(Core.Share(_))
      case Operation.Less => once(expr(arg(0)))(left => once(expr(arg(1)))(right => isBefore(actual(arg(0).tpe), left, right)))
      case Operation.IsSafe =>
        val work = knownFunction(arg(0)).getOrElse(functionOf(asLambda(arg(0)).asInstanceOf[Expr.Lambda]))
        later(_.isSafe(work))
      case Operation.CanShare(tpe) =>
        // What windows know about the rows is in arrays, one for each of them.
        val parts = actual(tpe) match
          case Type.Data(definition, List(found)) if definition.isLibrary && definition.name == "_Windows" =>
            (found match
              case Type.Data(all, args) if all.isTuple => args
              case one                                 => List(one)
            ).flatMap(elementTypes)
          case other => List(other)
        later(answers => parts.forall(answers.canShare))
      case Operation.SameValue => sameValue(actual(arg(0).tpe), expr(arg(0)), expr(arg(1)))
      case Operation.Hash => hash(actual(arg(0).tpe), expr(arg(0)))
      case Operation.LongHash => longHash(actual(arg(0).tpe), expr(arg(0)))
      case Operation.HasRank(tpe) => Core.BoolConst(hasRank(actual(tpe)))
      case Operation.IsText(tpe) => Core.BoolConst(actual(tpe) == Type.String)
      case Operation.AsText      => expr(arg(0))
      // The order of a sum can also matter for a `Decimal`, if it has too many digits.
      case Operation.IsDecimal(tpe) => Core.BoolConst(actual(tpe).isDecimal || actual(tpe).isExact)
      case Operation.IsFloat(tpe)   => Core.BoolConst(actual(tpe) == Type.Float)
      case Operation.Wraps          => Core.BoolConst(mode == BuildMode.Release)
      case Operation.TooBig(tpe) =>
        if mode == BuildMode.Release then Core.UnitConst
        else Core.Call(Runtime.stop, List(Core.Local(placeParam), Core.TextConst(tooBig(actual(tpe)))))
      case Operation.Rank         => rank(actual(arg(0).tpe), expr(arg(0)))
      case Operation.WrappingAdd => Core.Binary(if actual(builtin.tpe).isWhole then BinaryOp.WrappingAdd else BinaryOp.DecimalAdd, expr(arg(0)), expr(arg(1)))
      case Operation.Add  => adding(actual(builtin.tpe), expr(arg(0)), expr(arg(1)))
      case Operation.Zero =>
        actual(builtin.tpe) match
          case Type.Half   => Core.Convert(Core.Float32Const(0), core.Type.Float16)
          case Type.Float  => Core.Float32Const(0)
          case Type.Double => Core.Float64Const(0)
          case tpe if tpe.isExact => callLibrary("_exactOf", Nil, Core.IntConst(0))
          case tpe         => whole(0, tpe)
      case Operation.Stop   => Core.Call(Runtime.stop, List(Core.Local(placeParam), expr(arg(0))))
      case Operation.StopAt => Core.Call(Runtime.stopAtIndex, List(Core.Local(placeParam), expr(arg(0)), expr(arg(1))))
      case Operation.Fail =>
        val tpe = actual(builtin.tpe)
        // This is never reached. The call gives the result a type.
        val name = s"no ${keyOf(tpe)}"
        requestOnce(name)(core.Function(name, Nil, coreType(tpe), Core.Then(Core.Stop("this can't be reached"), Core.Call(name, Nil))))
        Core.Then(Core.Call(Runtime.stop, List(Core.Local(placeParam), expr(arg(0)))), Core.Call(name, Nil))
      case Operation.ToChar => expr(arg(0))
      case Operation.SqlFields(tpe)   => expr(sql.fields(actual(tpe)))
      case Operation.ReadRow(tpe)     => expr(sql.read(actual(tpe), arg(0)))
      case Operation.SqlTable(tpe)    => expr(sql.table(actual(tpe)))
      case Operation.SqlValues(tpe)   => expr(sql.values(actual(tpe), arg(0)))
      case Operation.WriteRow(tpe)    => expr(sql.write(actual(tpe), arg(0)))
      case Operation.SqlValue(tpe)    => expr(sql.value(actual(tpe), arg(0)))
      case Operation.WriteJson(tpe)   => expr(json.write(actual(tpe), arg(0), arg(1)))
      case Operation.ReadJson(tpe)    => expr(json.read(actual(tpe), arg(0)))
      case Operation.CheckJson(tpe)   => expr(json.check(actual(tpe), arg(0), arg(1)))
      case Operation.ReadJsonKey(tpe) => expr(json.readKey(actual(tpe), arg(0)))
      case Operation.MakeJson(tpe)    => expr(json.make(actual(tpe), arg(0)))
      case Operation.AddRoutes(tpe) =>
        Routes.adding(dataOf(tpe), arg(0), arg(1), arg(2)).fold(error => throw Mistake(error), expr)
      case Operation.TakeJson(tpe)    => expr(json.take(actual(tpe), arg(0)))
      case Operation.AbsentJson(tpe)  => expr(json.absent(actual(tpe)))
      case Operation.SchemaPart(tpe)  => expr(Expr.Text(components.part(actual(tpe))))
      case Operation.SchemaJson(tpe)  => expr(Expr.Text(JsonSchemas.of(actual(tpe))))
      case Operation.SchemaAvro(tpe, columns) => expr(Expr.Text(AvroSchemas.of(actual(tpe), columns.map((name, tpe) => name -> actual(tpe)))))
      case Operation.Matches =>
        once(expr(arg(0)))(array => once(expr(arg(1)))(index => once(expr(arg(2)))(Core.MatchingBytes(array, index, _))))
      case Operation.Zeros => Core.TrailingZeros(expr(arg(0)))
      case Operation.MakeColumns =>
        val found = columnTypes(columnsFor(dataOf(builtin.tpe).args.head)).map(tpe => coreType(tpe))
        once(expr(arg(0)))(size => Core.Make(layoutOf(dataOf(builtin.tpe)), 0, found.map(Core.NewArray(_, size, isFull = false))))
      case Operation.Row =>
        onElement((columns, index) => once(index)(index => readColumns(columnsFor(dataOf(arg(0).tpe).args.head), RowPlace(columns, index))))
      case Operation.PutRow =>
        changing { (columns, index, row) =>
          def put(part: Columns, value: Core): List[Core] = part match
            case Columns.One(column, _)      => List(Core.Put(Core.Field(columns, 0, column), index, value))
            case Columns.Several(_, parts) => parts.zipWithIndex.flatMap((part, field) => put(part, Core.Field(value, 0, field)))
          inOrder(put(columnsFor(dataOf(arg(0).tpe).args.head), row))
        }
      case Operation.ResizeColumns =>
        val count = columnTypes(columnsFor(dataOf(arg(0).tpe).args.head)).length
        onElement((columns, size) => once(size)(size => inOrder(List.tabulate(count)(i => Core.Resize(Core.Field(columns, 0, i), size)))))
      case Operation.CopyTexts =>
        val types = columnTypes(columnsFor(dataOf(arg(0).tpe).args.head))
        if !types.exists(actual(_) == Type.String) then expr(arg(0))
        else
          onElement { (columns, size) =>
            once(size) { size =>
              Core.Make(layoutOf(dataOf(builtin.tpe)), 0, types.zipWithIndex.map { (tpe, column) =>
                val from = Core.Field(columns, 0, column)
                if actual(tpe) != Type.String then from
                else
                  once(Core.NewArray(core.Type.Text, size, isFull = false)) { array =>
                    val copy = counting(size)(i => Core.Put(array, i, once(Core.Element(from, i)())(text => Core.Call(Runtime.copy, List(text)))))
                    Core.Then(copy, Core.Then(Core.Resize(array, size), array))
                  }
              })
            }
          }
      case Operation.SecondColumns =>
        val Columns.Several(_, parts) = columnsFor(dataOf(arg(0).tpe).args.head): @unchecked
        val before = columnTypes(parts.head).length
        val count = columnTypes(parts.last).length
        once(expr(arg(0)))(columns => Core.Make(layoutOf(dataOf(builtin.tpe)), 0, List.tabulate(count)(i => Core.Field(columns, 0, before + i))))
      case Operation.PairColumns =>
        def fill(rest: List[(Type, Core, Core)], size: Core, made: List[Core]): Core = rest match
          case Nil => Core.Make(layoutOf(dataOf(builtin.tpe)), 0, made.reverse)
          case (tpe, from, rows) :: others =>
            once(Core.NewArray(coreType(tpe), size, isFull = false)) { array =>
              val copy = counting(size)(i => Core.Put(array, i, Core.Element(from, Core.Element(rows, i)())()))
              Core.Then(copy, Core.Then(Core.Resize(array, size), fill(others, size, array :: made)))
            }
        def side(index: Int, from: Core, rows: Core) =
          columnTypes(columnsFor(dataOf(arg(index).tpe).args.head)).zipWithIndex.map((tpe, column) => (tpe, Core.Field(from, 0, column), rows))
        once(expr(arg(0))) { left =>
          once(expr(arg(1))) { leftRows =>
            once(expr(arg(2))) { right =>
              once(expr(arg(3)))(rightRows => once(Core.Length(leftRows))(fill(side(0, left, leftRows) ++ side(2, right, rightRows), _, Nil)))
            }
          }
        }
      case Operation.CopyRows | Operation.MoveRows =>
        val count = columnTypes(columnsFor(dataOf(arg(0).tpe).args.head)).length
        def all(args: List[Expr], values: List[Core]): Core = args match
          case first :: others => once(expr(first))(value => all(others, values :+ value))
          case Nil =>
            val (from, rows, List(start, size, to, target)) = values match
              case from :: rows :: rest if rest.length == 4 => (from, Some(rows), rest)
              case from :: rest                            => (from, None, rest)
              case Nil                                     => throw IllegalArgumentException("nothing to copy")
            def plus(left: Core, right: Core) = Core.Binary(BinaryOp.WrappingAdd, left, right)
            inOrder(List.tabulate(count) { column =>
              counting(size) { i =>
                val row = rows.fold(plus(start, i))(Core.Element(_, plus(start, i))())
                val source = Core.Field(from, 0, column)
                Core.Put(Core.Field(to, 0, column), plus(target, i), if builtin.operation == Operation.MoveRows then Core.Take(source, row) else Core.Element(source, row)())
              }
            })
        all(builtin.args, Nil)

  /** Adds numbers for a function of the library, and stops the program where that was called. */
  private def adding(tpe: Type, left: Core, right: Core): Core =
    if tpe.isExact then callFunction(DataType.Exact.methods("+"), Nil, List(left, right))
    else if !tpe.isWhole then Core.Binary(BinaryOp.DecimalAdd, left, right)
    else if mode == BuildMode.Release then Core.Binary(BinaryOp.WrappingAdd, left, right)
    else
      once(left) { left =>
        once(right) { right =>
          once(Core.Binary(BinaryOp.WrappingAdd, left, right)) { sum =>
            val stop = Core.Call(Runtime.stop, List(Core.Local(placeParam), Core.TextConst(tooBig(tpe))))
            // The sum is wrong if its sign differs from both signs before.
            val signs = Core.Binary(BinaryOp.And, Core.Binary(BinaryOp.Xor, left, sum), Core.Binary(BinaryOp.Xor, right, sum))
            val fails = if tpe.isUnsigned then Core.Binary(BinaryOp.UnsignedLess, sum, left) else Core.Binary(BinaryOp.SignedLess, signs, whole(0, tpe))
            Core.Then(Core.If(fails, stop, Core.UnitConst), sum)
          }
        }
      }

  /** Goes through a range that can end at the largest number, so it looks for the end before it adds the step. */
  private def overRange(range: RangeParts, body: Core => Core, and: Core => Core): Core =
    val RangeParts(start, last, step, isFilled, tpe) = range
    val name = nameTemporary()
    val current = Core.Local(name)
    val zero = whole(0, tpe)
    def isNear(from: Core, to: Core, distance: Core): Core =
      Core.Binary(BinaryOp.UnsignedLess, Core.Binary(BinaryOp.WrappingSub, to, from), distance)
    val negated = Core.Binary(BinaryOp.WrappingSub, zero, step)
    val isLast = compareWhole(BinaryOp.SignedGreater, step, zero) match
      case _ if step == whole(1, tpe) => Core.Binary(BinaryOp.Equal, current, last)
      case Core.BoolConst(true)       => isNear(current, last, step)
      case Core.BoolConst(false)      => isNear(last, current, negated)
      case goesUp                     => Core.If(goesUp, isNear(current, last, step), isNear(last, current, negated))
    val next = Core.Then(Core.Assign(name, Core.Binary(BinaryOp.WrappingAdd, current, step)), Core.BoolConst(true))
    val round = and(Core.BoolConst(true)) match
      case Core.BoolConst(true) => Core.Then(body(current), Core.If(isLast, Core.BoolConst(false), next))
      case goesOn => Core.If(goesOn, Core.Then(body(current), Core.If(isLast, Core.BoolConst(false), next)), Core.BoolConst(false))
    Core.If(isFilled, Core.LetMutable(name, start, loop(round, Core.UnitConst)), Core.UnitConst)

  private def overText(text: Core, body: Core => Core, and: Core => Core): Core =
    val name = nameTemporary()
    val position = Core.Local(name)
    def forward(bytes: Core): Core = Core.Assign(name, Core.Binary(BinaryOp.WrappingAdd, position, bytes))
    def below(value: Core, limit: Int): Core = Core.Binary(BinaryOp.SignedLess, value, Core.Int32Const(limit))
    once(Core.ByteLength(text)) { size =>
      val round = once(Core.ByteAt(text, position)) { byte =>
        // The first byte of a character tells how many it has.
        val length =
          Core.If(below(byte, 0x80), Core.Int32Const(1), Core.If(below(byte, 0xe0), Core.Int32Const(2), Core.If(below(byte, 0xf0), Core.Int32Const(3), Core.Int32Const(4))))
        once(Core.If(below(byte, 0x80), byte, Core.Call(Runtime.characterFrom, List(text, position)))) { character =>
          Core.Then(body(character), forward(length))
        }
      }
      Core.LetMutable(name, Core.Int32Const(0), loop(and(Core.Binary(BinaryOp.SignedLess, position, size)), round))
    }

  // Classes

  /** The function that creates an object, or a record with values in its body. */
  private def constructor(data: Type.Data): String =
    requestOnce(s"${keyOf(data)} (new)") {
      val definition = data.definition
      val constructor = definition.constructor.get
      isInLibrary = definition.isLibrary
      typeParams = definition.typeParams.zip(data.args).toMap
      val params = definition.cases.head.parameters.map(_.variable)
      val before = constructor.before.map(statement)
      val values = storedFields(definition).map { field =>
        val variable = constructor.values(field)
        stored(expr(Expr.Read(variable)), field, variable.tpe)
      }
      val self = nameFor(constructor.self.get)
      val after = constructor.after.map(statement)
      val fields =
        if definition.isRecord then params.map(p => Core.Local(nameFor(p))) ++ values
        else if values.isEmpty then List(Core.UnitConst)
        else values
      val made = Core.Let(self, Core.Make(layoutOf(data), 0, fields), after.foldRight(Core.Local(self): Core)(_(_)))
      core.Function(
        s"${keyOf(data)} (new)",
        params.map(p => core.Param(nameFor(p), coreType(p.tpe))) ++ Option.when(stops.canStop(definition))(placeOfCall),
        coreType(data),
        before.foldRight(made: Core)(_(_))
      )
    }

  // Data for several threads

  /** Stops with an error if a `Future` or the data of a `Shared` could refer to
    * data that something else changes at the same time.
    */
  private def checkIsolation(answers: Answers): Unit =
    import answers.{needs, sharing}
    val waits = externals.filter(_.effects(Effect.Waits)).map(_.name).toSet
    for (tpe, span) <- spread; element <- elementTypes(tpe); reason <- sharing.problem(Use("", element, isInLibrary = false)) do
      throw Mistake(SourceError(s"'parallel' can't work with ${element.show}, because $reason", span))
    for (name, tpe, span) <- sent.sortBy(_._1 == "Channel"); reason <- sharing.problem(Use("", tpe, isInLibrary = false)) do
      throw Mistake(SourceError(s"a $name can't take ${tpe.show}, because $reason", span))
    for Isolated(kind, work, result, span) <- isolated.sortBy(found => !Set(Isolation.InRoute, Isolation.InServe, Isolation.InStream)(found.kind)) do
      def fail(what: String, reason: String): Nothing = throw Mistake(SourceError(s"${kind.subject} can't $what, because $reason", span))
      for use <- work.uses; reason <- sharing.problem(use) do fail(s"use '${use.name}'", reason)
      for tpe <- result; reason <- sharing.problem(Use("", tpe, isInLibrary = false)) do fail(s"give back ${tpe.show}", reason)
      val (read, called) = needs.usedBy(work.name)
      for (value, global) <- fileValues if read(global.name) && !global.isOwn; tpe <- value.tpe; reason <- sharing.problem(Use(value.name, tpe, value.isLibrary)) do
        fail(s"use '${value.name}'", reason)
      if kind == Isolation.InUse && called.exists(waits) then fail("wait", "the others need the data in the meantime")

  /** What is known about the program once all of its functions are there. */
  private final class Answers(functions: List[core.Function]):
    lazy val needs = Needs(functions, Map.empty, Map.empty)
    val sharing = Sharing(behind, layout => usesBehind.getOrElse(layout, Vector.empty), layoutOf, data => dataTypes.isObserved(keyOf(data)))
    val effects = Effects(functions, externals)
    private lazy val written = functions.map(_.name).toSet ++ answers.map(_._1)
    private lazy val pure = externals.filter(one => one.stops || one.effects(Effect.Local)).map(_.name).toSet
    private val known = mutable.Map.empty[String, Boolean]

    def canShare(tpe: Type): Boolean = sharing.problem(Use("", tpe, isInLibrary = false)).isEmpty

    /** Whether nobody can notice when and on which thread the work runs. */
    def isSafe(work: KnownFunction): Boolean = work.uses.forall(sharing.problem(_).isEmpty) && known.getOrElseUpdate(work.name, {
      val (read, called) = needs.usedBy(work.name)
      called.forall(name => written(name) || pure(name)) && readsOnlyFixed(read)
    })

    /** Whether none of these globals can change. */
    private def readsOnlyFixed(names: Set[String]): Boolean = fileValues.forall { (value, global) =>
      !names(global.name) || !global.isOwn && value.tpe.forall(tpe => sharing.problem(Use(value.name, tpe, value.isLibrary)).isEmpty)
    }

    /** Whether the method at the end of a chain can stop the program, or go on forever, apart from the `steps` in front of it.
      * The loops of the library end, but nobody knows that of those in the program.
      */
    def canFail(method: String, work: List[KnownFunction], steps: List[KnownFunction]): Boolean =
      work.exists(one => !effects.alwaysEnds(one.name)) || effects.canStop(method, written = ofProgram, except = (work ++ steps).map(_.name).toSet)

    /** Whether a function gives a result and does nothing else that anybody can notice. `inputs` are what it gets. */
    def onlyCalculates(name: String, inputs: List[Use]): Boolean =
      val (read, called) = needs.usedBy(name)
      called.forall(name => written(name) || pure(name))
      // Without changeable data from outside, everything that changes is its own.
      && (!called.exists(effects.changesData) || inputs.forall(sharing.problem(_).isEmpty) && readsOnlyFixed(read))

  /** Asks something that only shows once all types and functions are known. */
  private def later(answer: Answers => Boolean): Core =
    val name = s"$answerName${answers.length}"
    answers += name -> answer
    Core.Call(name, Nil)

  private def elementTypes(collection: Type): List[Type] = collection match
    case Type.Data(_, args) => args
    case _                  => Nil

  // Function values and traits

  private def makeLambda(lambda: Expr.Lambda): Core = functionValue(functionOf(lambda))

  /** The function that a lambda stands for. */
  private def functionOf(lambda: Expr.Lambda): KnownFunction =
    val tpe = actual(lambda.tpe).asInstanceOf[Type.Function]
    lambdas += 1
    // A known function is known inside the lambda too, which then needs the values that the function uses.
    val outerFunctions = knownFunctions.view.filterKeys(captured(lambda).toSet).toMap
    // Two variables can have one name here, if they are the same value.
    val fields = captured(lambda).flatMap { variable =>
      outerFunctions.get(variable).fold(List(core.Param(nameFor(variable), coreType(variable.tpe))))(_.fields)
    }.distinctBy(_.name) ++ Option.when(isInLibrary && stops.canStop(lambda.body))(placeOfCall)
    val outerTypes = typeParams
    val outerNames = captured(lambda).map(variable => variable -> nameFor(variable))
    val outerIsLibrary = isInLibrary
    val name = requestOnce(s"$current (lambda $lambdas)") {
      typeParams = outerTypes
      isInLibrary = outerIsLibrary
      knownFunctions = outerFunctions
      names ++= outerNames
      val params = lambda.params.map(p => core.Param(nameFor(p), coreType(p.tpe)))
      core.Function(current, fields ++ params, coreType(lambda.body.tpe), expr(lambda.body))
    }
    val uses = captured(lambda).flatMap { variable =>
      outerFunctions.get(variable).fold(List(Use(variable.name, actual(variable.tpe), isInLibrary)))(_.uses)
    }
    if !isInLibrary then ofProgram += name
    KnownFunction(name, tpe, fields, uses)

  /** The function that an expression surely stands for, if the compiler can tell. */
  private def knownFunction(value: Expr): Option[KnownFunction] = value match
    case lambda: Expr.Lambda => Some(functionOf(lambda))
    case Expr.Read(variable) => knownFunctions.get(variable)
    case _                   => None

  private def asLambda(value: Expr): Expr = value.tpe match
    case Type.Function(params, result) if knownFunction(value).isEmpty =>
      val variables = params.zipWithIndex.map((tpe, i) => Variable(s"_$i", tpe, mutable = false))
      Expr.Lambda(variables, Expr.CallValue(value, variables.map(Expr.Read(_)), result))
    case _ => value

  private def functionValue(function: KnownFunction): Core =
    val layout = layoutOf(function.tpe)
    val behind = lambdasBehind.getOrElse(layout, Vector.empty)
    val index = behind.indexOf(function.name) match
      case -1 =>
        lambdasBehind(layout) = behind :+ function.name
        usesBehind(layout) = usesBehind.getOrElse(layout, Vector.empty) :+ function.uses
        dataTypes.addCase(layout, function.fields.map(_.tpe))
      case found => found
    Core.Make(layout, index, function.fields.map(field => Core.Local(field.name)))

  /** The function that calls a function value of this type. */
  private def caller(tpe: Type.Function): String =
    val layout = layoutOf(tpe)
    val function = Core.Local("function")
    val params = core.Param("function", core.Type.Data(layout)) :: numbered(tpe.params)
    requestOver(s"$layout (call)") {
      val calls = lambdasBehind.getOrElse(layout, Vector.empty).zipWithIndex.map { (lambda, index) =>
        val fields = dataTypes.fieldsOf(layout, index).indices.map(Core.Field(function, index, _)).toList
        Core.Call(lambda, fields ++ locals(params.tail))
      }
      core.Function(s"$layout (call)", params, coreType(tpe.result), choosing(function, calls, s"$layout (call)", params))
    }

  private def numbered(types: List[Type]): List[core.Param] =
    types.zipWithIndex.map((tpe, index) => core.Param(s"input$index", coreType(tpe)))

  private def locals(params: List[core.Param]): List[Core] = params.map(p => Core.Local(p.name))

  /** Evaluates the choice for the case that the data at `place` has. `name` and `params` are those of the function around it. */
  private def choosing(place: Core, choices: Seq[Core], name: String, params: List[core.Param]): Core =
    for case core.Type.Data(layout) <- params.headOption.map(_.tpe) do this.choices(name) = (layout, choices)
    if choices.isEmpty then
      // Nothing creates such a value, so this is never reached. The call gives the result a type.
      Core.Then(Core.Stop("this value can't exist"), Core.Call(name, locals(params)))
    else
      choices.zipWithIndex.init.foldRight(choices.last) { case ((choice, index), others) =>
        Core.If(Core.Binary(BinaryOp.Equal, Core.CaseOf(place), Core.Int32Const(index)), choice, others)
      }

  private def behind(data: Type.Data): Vector[Type] = typesBehind.getOrElse(layoutOf(data), Vector.empty)

  /** Turns a value into a trait that its type extends. */
  private def asTrait(from: Type, to: Type.Data, value: Core): Core = from match
    case same if same == to => value
    case data: Type.Data if data.definition.isTrait =>
      val name = requestOver(s"${keyOf(data)} as ${keyOf(to)}") {
        val name = s"${keyOf(data)} as ${keyOf(to)}"
        val value = Core.Local("value")
        val params = List(core.Param("value", coreType(data)))
        val choices = behind(data).zipWithIndex.map((tpe, index) => asTrait(tpe, to, Core.Field(value, index, 0)))
        core.Function(name, params, coreType(to), choosing(value, choices, name, params))
      }
      Core.Call(name, List(value))
    case _ =>
      val layout = layoutOf(to)
      val types = behind(to)
      val index = types.indexOf(from) match
        case -1 =>
          typesBehind(layout) = types :+ from
          dataTypes.addCase(layout, List(coreType(from)))
        case found => found
      Core.Make(layout, index, List(value))

  /** Turns a value into a more general type. */
  private def asGeneral(from: Type, to: Type, value: Core): Core = (from, to) match
    case _ if from == to                                  => value
    case (_, data: Type.Data) if data.definition.isTrait => asTrait(from, data, value)
    case (_: Type.Function, Type.Function(params, result)) =>
      val function = Variable("function", from, mutable = false)
      val Type.Function(ownParams, ownResult) = from: @unchecked
      val inputs = params.map(Variable("input", _, mutable = false))
      val args = inputs.zip(ownParams).map((input, tpe) => Expr.AsGeneral(Expr.Read(input), tpe))
      Core.Let(nameFor(function), value, expr(Expr.Lambda(inputs, Expr.AsGeneral(Expr.CallValue(Expr.Read(function), args, ownResult), result))))
    case (data: Type.Data, general: Type.Data) => Core.Call(copier(data, general), List(value))
    case _ => throw Unsupported(s"${from.show} can't be used as ${to.show}")

  /** The function that copies data for a more general type, such as a `Box[Circle]` for a `Box[Shape]`. */
  private def copier(from: Type.Data, to: Type.Data): String =
    val definition = from.definition
    requestOnce(s"${keyOf(from)} as ${keyOf(to)}") {
      val value = Core.Local("value")
      val isArray = definition eq DataType.Array
      val body =
        if definition.isClass then throw Unsupported(s"${from.show} can't be used as ${to.show}, because an object can't be copied")
        else if isArray || definition.isCollection && !(definition eq DataType.Lazy) then
          def elementOf(data: Type.Data): Type = if isArray then data.args.head else Members.as(data, DataType.Collection).get.args.head
          val items = Variable("items", Type.array(elementOf(from)), mutable = false)
          val item = Variable("item", elementOf(from), mutable = false)
          val general = library.function("_general")
          val change = Expr.Lambda(List(item), Expr.AsGeneral(Expr.Read(item), elementOf(to)))
          val args = general.parameters.zip(List(Expr.Read(items), change)).map(Argument(_, _))
          val made = Expr.Call(general, List(elementOf(from), elementOf(to)), None, args, isExact = false)(Span(0, 0))
          Core.Let(nameFor(items), if isArray then value else callMethod(from, "_toArray", value), fromArray(made, to))
        else
          perCase(from, value) { one =>
            val fields = one.fieldTypes(from.args).zip(one.fieldTypes(to.args)).zipWithIndex.map { case ((own, general), index) =>
              asGeneral(own, general, Core.Field(value, one.index, index))
            }
            val inBody = bodyTypes(from).zip(bodyTypes(to))
            // A value in the body is worked out again only if it can't be copied.
            if inBody.exists((own, general) => !Members.isSpecial(own, general) || Members.fixed(own, general).isDefined) then makeRecord(to, fields, Span(0, 0))
            else
              val values = inBody.zipWithIndex.map { case ((own, general), index) => asGeneral(own, general, Core.Field(value, 0, fields.length + index)) }
              Core.Make(layoutOf(to), one.index, fields ++ values)
          }
      core.Function(s"${keyOf(from)} as ${keyOf(to)}", List(core.Param("value", coreType(from))), coreType(to), body)
    }

  /** Calls a function. For a trait's method, this finds the one that the type of the receiver has. */
  private def callFunction(function: Signature, typeArgs: List[Type], args: List[Core]): Core =
    callFunction(function, typeArgs, args, Map.empty, isExact = false, Span(0, 0))

  /** `known` holds the functions for the parameters with these indexes, which `args` leaves out. */
  private def callFunction(
      function: Signature,
      typeArgs: List[Type],
      args: List[Core],
      known: Map[Int, KnownFunction],
      isExact: Boolean,
      span: Span
  ): Core =
    def direct(function: Signature, typeArgs: List[Type]): Core =
      val functions = known.map((index, found) => function.parameters(index).variable -> found)
      val name = request(function, typeArgs, functions)
      val ownCount = function.self.size
      // The values that a known function uses take the place of its parameter.
      val others = args.drop(ownCount).iterator
      val complete = args.take(ownCount) ++ function.parameters.indices.flatMap { index =>
        known.get(index).fold(List(others.next()))(_.fields.map(field => Core.Local(field.name)))
      }
      Core.Call(name, complete ++ outside(function).map(p => expr(Expr.Read(p))) ++ Option.when(stops.canStop(function))(callPlace(span)))
    function.place match
      case Place.Method(DataType.Ordered) if !typeArgs.head.isInstanceOf[Type.Data] =>
        once(args.head)(left => once(args.last)(order(typeArgs.head, left, _)))
      case Place.Method(owner) if owner.isTrait && !function.isPrivate && !isExact =>
        val own = typeArgs.takeRight(function.ownTypeParams.length)
        def ofType =
          val (found, ofOwner) = Members.implementation(typeArgs.head, owner, function.name)
            .getOrElse(throw Unsupported(s"${typeArgs.head.show} has no '${function.name}' of ${owner.name}"))
          direct(found, ofOwner ++ own)
        /** The type can extend the trait with other arguments, as a `Source[Circle]` for a `Source[Shape]`. */
        def adapted(result: => Core): Core =
          val needed = typeArgs.slice(1, 1 + owner.typeParams.length)
          val found = Members.as(typeArgs.head, owner).fold(needed)(_.args)
          if needed == found then result
          else
            val inside = typeArgs.head :: found ++ own
            val (outer, inner) = (function.typeParams.zip(typeArgs).toMap, function.typeParams.zip(inside).toMap)
            val params = function.parameters.indices.filterNot(known.contains).map(function.parameters(_).variable.tpe)
            val inputs = params.zip(args.tail).map((tpe, arg) => asGeneral(tpe.replace(outer), tpe.replace(inner), arg))
            asGeneral(function.result.replace(inner), function.result.replace(outer), callFunction(function, inside, args.head :: inputs.toList, known, isExact, span))
        typeArgs.head match
         case receiver: Type.Data if receiver.definition.isTrait =>
          val name = s"${nameOf(function, typeArgs)} (any)"
          val passesPlace = stops.canStopBehind(function)
          requestOver(name) {
            isInLibrary = passesPlace // so that the calls below get the place that this function gets
            val types = function.typeParams.zip(typeArgs).toMap
            val self = Core.Local("self")
            val params = core.Param("self", coreType(receiver)) :: numbered(function.parameters.map(_.variable.tpe.replace(types))) ++ Option.when(passesPlace)(placeOfCall)
            val inputs = locals(params.slice(1, 1 + function.parameters.length))
            val choices = behind(receiver).zipWithIndex.map((tpe, index) => callFunction(function, tpe :: typeArgs.tail, Core.Field(self, index, 0) :: inputs))
            core.Function(name, params, coreType(function.result.replace(types)), choosing(self, choices, name, params))
          }
          Core.Call(name, args ++ Option.when(passesPlace)(callPlace(span)))
         // A field can't fill what only an extension of the program gives to a type of the library.
         case receiver: Type.Data if !receiver.definition.isLibrary || Members.ancestors(receiver).exists(_.definition eq owner) =>
          adapted(Members.fieldFor(receiver, function.name).fold(ofType)(field => at(args.head)(readField(receiver, field, _))))
         case _ => adapted(ofType)
      case _ => direct(function, typeArgs)

  private def readField(data: Type.Data, name: String, place: Core): Core =
    val definition = data.definition
    storedFields(definition).find(_.name == name) match
      case Some(field) => readObject(place, field, indexOf(definition, field), field.tpe.get.replace(definition.typeParams.zip(data.args).toMap))
      case None        => Core.Field(place, 0, definition.cases.head.parameters.indexWhere(_.name == name))

  /** The function that tells whether a type is behind a trait. */
  private def typeTest(data: Type.Data, tpe: Type): String =
    val name = s"${keyOf(data)} is ${keyOf(tpe)}"
    requestOver(name) {
      val params = List(core.Param("value", coreType(data)))
      val choices = behind(data).map(found => Core.BoolConst(isA(found, tpe)))
      core.Function(name, params, core.Type.Bool, choosing(Core.Local("value"), choices, name, params))
    }

  /** The function that takes a value out of a trait, once `typeTest` has found that it has the type. */
  private def typeCast(data: Type.Data, tpe: Type): String =
    val name = s"${keyOf(data)} to ${keyOf(tpe)}"
    requestOver(name) {
      val value = Core.Local("value")
      val params = List(core.Param("value", coreType(data)))
      val never = choosing(value, Nil, name, params)
      val choices = behind(data).zipWithIndex.map { (found, index) =>
        val inside = Core.Field(value, index, 0)
        tpe match
          case _ if !isA(found, tpe) => never
          case _                     => asGeneral(found, tpe, inside)
      }
      core.Function(name, params, coreType(tpe), choosing(value, choices, name, params))
    }

  private def isA(tpe: Type, general: Type): Boolean = general match
    case data: Type.Data => Members.isSpecial(tpe, data)
    case _               => tpe == general

  // Matching

  /** Tries the cases from first to last. The last one always fits, because the cases cover every value. */
  private def matching(value: Core, cases: List[Branch]): Core =
    val Branch(pattern, guard, body) = cases.head
    val result = binding(pattern, value, expr(body))
    if cases.tail.isEmpty then result
    else
      val passes = guard.fold(Core.BoolConst(true))(guard => binding(pattern, value, expr(guard)))
      both(fits(pattern, value), passes) match
        case Core.BoolConst(true) => result
        case test                 => Core.If(test, result, matching(value, cases.tail))

  /** Whether the data at `place` fits the pattern. */
  private def fits(pattern: Pattern, place: Core): Core = pattern match
    case Pattern.Anything       => Core.BoolConst(true)
    case Pattern.Bind(_, inner) => fits(inner, place)
    case Pattern.Is(value)      => equal(actual(value.tpe), place, expr(value))
    case Pattern.HasType(outer, tpe, inner) =>
      val (data, found) = (dataOf(outer), actual(tpe))
      val name = typeTest(data, found)
      if !hasTests(inner) then Core.Call(name, List(place))
      else both(Core.Call(name, List(place)), once(Core.Call(typeCast(data, found), List(place)))(fits(inner, _)))
    case Pattern.OneOf(options) =>
      options.map(fits(_, place)).reduceRight((option, others) => Core.If(option, Core.BoolConst(true), others))
    case Pattern.Fits(dataCase, fields) =>
      val hasCase =
        if dataCase.definition.cases.length == 1 then Core.BoolConst(true)
        else Core.Binary(BinaryOp.Equal, Core.CaseOf(place), Core.Int32Const(dataCase.index))
      fields.zipWithIndex.foldLeft(hasCase) { case (test, (field, index)) =>
        both(test, fits(field, Core.Field(place, dataCase.index, index)))
      }
    case Pattern.Items(elements, rest, tpe) =>
      withItems(tpe, place) { items =>
        val size = Core.Length(items)
        val count = Core.Int32Const(elements.length)
        val hasSize = if rest.isDefined then Core.Binary(BinaryOp.SignedLessOrEqual, count, size) else Core.Binary(BinaryOp.Equal, size, count)
        elements.zipWithIndex.foldLeft(hasSize) { case (test, (element, index)) =>
          if hasTests(element) then both(test, once(Core.Element(items, Core.Int32Const(index))())(fits(element, _))) else test
        }
      }

  /** The array with the elements of an array or a vector at `place`. */
  private def withItems(tpe: Type, place: Core)(body: Core => Core): Core = dataOf(tpe) match
    case Type.Data(DataType.MtVector, _) => once(Core.Load(place, 0, 0))(body)
    case _                               => body(place)

  /** Gives the pattern's names to the parts of the data at `place`, for use in
    * `body`. All fields of a value are bound next to each other, before the
    * parts inside them, because then `jez.core.Counting` can take the value apart.
    */
  private def binding(pattern: Pattern, place: Core, body: => Core): Core = pattern match
    case Pattern.Bind(variable, inner) =>
      if variable.mutable then
        // The parts must not change together with the variable.
        once(place)(value => bind(variable, value, binding(inner, value, body)))
      else bind(variable, place, binding(inner, Core.Local(nameFor(variable)), body))
    case Pattern.Fits(dataCase, fields) =>
      val parts = fields.zipWithIndex.filter((field, _) => hasNames(field)).map { (field, index) =>
        val (name, rest) = field match
          case Pattern.Bind(variable, inner) if !variable.mutable => (nameFor(variable), inner)
          case _                                                  => (nameTemporary(), field)
        (name, Core.Field(place, dataCase.index, index), rest)
      }
      val inside = parts.foldRight(() => body) { case ((name, _, rest), next) => () => binding(rest, Core.Local(name), next()) }
      parts.foldRight(inside()) { case ((name, value, _), next) => Core.Let(name, value, next) }
    case Pattern.Items(elements, rest, tpe) =>
      withItems(tpe, place) { items =>
        val named = elements.zipWithIndex.collect { case (element, index) if hasNames(element) => element -> Core.Element(items, Core.Int32Const(index))() }
        val others = rest.filter(hasNames).map { pattern =>
          pattern -> callLibrary("_part", dataOf(tpe).args, items, Core.Int32Const(elements.length), Core.Length(items))
        }
        (named ++ others).foldRight(() => body) { case ((pattern, value), next) => () => once(value)(binding(pattern, _, next())) }()
      }
    case Pattern.HasType(outer, tpe, inner) =>
      if hasNames(inner) then once(Core.Call(typeCast(dataOf(outer), actual(tpe)), List(place)))(binding(inner, _, body)) else body
    case Pattern.Anything | Pattern.Is(_) | Pattern.OneOf(_) => body

  private def hasNames(pattern: Pattern): Boolean = pattern match
    case Pattern.Bind(_, _)                                  => true
    case Pattern.Fits(_, fields)                             => fields.exists(hasNames)
    case Pattern.Items(elements, rest, _)                    => (elements ++ rest).exists(hasNames)
    case Pattern.HasType(_, _, inner)                        => hasNames(inner)
    case Pattern.Anything | Pattern.Is(_) | Pattern.OneOf(_) => false

  /** Whether some values don't fit the pattern. */
  private def hasTests(pattern: Pattern): Boolean = pattern match
    case Pattern.Anything       => false
    case Pattern.Bind(_, inner) => hasTests(inner)
    case _                      => true

  // Comparing and printing data

  /** Compares records and enums by content, and classes by whether they are
    * the same object, unless their type defines its own `==`. For traits, the
    * types behind them decide.
    */
  private def equal(tpe: Type, left: Core, right: Core): Core = tpe match
    case data: Type.Data if Members.equality(data).isDefined =>
      val found = Members.equality(data).get
      val args = if found.owner.definition.isTrait then data :: found.owner.args else found.owner.args
      val target = Members.parameters(found).head match
        case tpe: Type.Data if tpe.definition.isTrait => asTrait(data, tpe, right)
        case _                                        => right
      callFunction(found.signature, args, List(left, target))
    case Type.Data(DataType.Array, List(element)) => Core.Call(arrayEquality(element), List(left, right))
    case Type.Data(DataType.List, args)      => callLibrary("_sameLists", args, left, right)
    case Type.Data(DataType.Map | DataType.MtMap, args)   => callLibrary("_sameTables", args, left, right)
    case Type.Data(DataType.Set | DataType.MtSet, args)   => callLibrary("_sameTables", args :+ Type.Unit, left, right)
    case Type.Data(DataType.SortedMap, args)              => callLibrary("_sameMaps", args, left, right)
    case Type.Data(DataType.SortedSet, args)              => callLibrary("_sameSets", args, left, right)
    case Type.Data(DataType.MtPriorityQueue, _) =>
      throw Unsupported(s"'$current' compares priority queues, which have no order that could be compared")
    case data @ Type.Data(definition, _) if definition.isCollection =>
      val List(element) = Members.as(data, DataType.Collection).get.args: @unchecked
      def items(value: Core): Core = callMethod(data, "_toArray", value)
      Core.Call(arrayEquality(element), List(items(left), items(right)))
    case Type.Data(definition, _) if definition.isClass => once(left)(first => once(right)(Core.Same(first, _)))
    case data: Type.Data if data.definition.isTrait     => Core.Call(equalityBehind(data), List(left, right))
    case data: Type.Data             => Core.Call(equality(data), List(left, right))
    case Type.String                 => Core.Call(Runtime.equal, List(left, right))
    case _: Type.Function            => throw Unsupported(s"'$current' compares functions, which is not possible")
    case Type.Half | Type.Float | Type.Double => Core.Binary(BinaryOp.DecimalEqual, left, right)
    case Type.Unit                   => Core.Then(left, Core.Then(right, Core.BoolConst(true)))
    case _                           => Core.Binary(BinaryOp.Equal, left, right)

  /** Calls a method of a collection that can't stop the program. */
  private def callMethod(data: Type.Data, name: String, args: Core*): Core =
    val found = Members.method(data, name).get
    val ofOwner = if found.owner.definition.isTrait then data :: found.owner.args else found.owner.args
    Core.Call(request(found.signature, ofOwner), args.toList)

  /** Turns a number into another type. The sign that its own type has decides about its new bits. */
  private def converted(value: Core, from: Type, to: core.Type): Core = Core.Convert(value, to, from.isUnsigned)

  /** The value in the type that calculations use, unless it has a sign, so that its bits already say everything. */
  private def withSign(tpe: Type, value: Core): Core = if tpe.isUnsigned && tpe.onlyStores then converted(value, tpe, coreType(tpe.calculated)) else value

  /** Turns the bits of a `ULong` into a number with a sign, so that the order stays the same. */
  private def withOrder(value: Core): Core = Core.Binary(BinaryOp.Xor, value, Core.IntConst(Long.MinValue))

  /** Compares two values whose type has an order. */
  private def compare(op: CompareOp, tpe: Type, left: Core, right: Core): Core = tpe match
    case Type.Char      => Core.Binary(wholeOp(op), left, right)
    case Type.ULong     => Core.Binary(wholeOp(op), withOrder(left), withOrder(right))
    case _: Type.Whole => Core.Binary(wholeOp(op), withSign(tpe, left), withSign(tpe, right))
    case basic if basic.holdsDecimal                 => Core.Binary(decimalOp(op), left, right)
    case _                                           => Core.Binary(wholeOp(op), order(tpe, left, right), Core.Int32Const(0))

  /** Like `<`, but every number comes before one that is "not a number", so that all of them have an order. */
  private def isBefore(tpe: Type, left: Core, right: Core): Core =
    val isLess = compare(CompareOp.Less, tpe, left, right)
    if tpe.holdsDecimal then
      def isNumber(value: Core): Core = Core.Binary(BinaryOp.DecimalEqual, value, value)
      Core.If(isLess, Core.BoolConst(true), both(isNumber(left), Core.If(isNumber(right), Core.BoolConst(false), Core.BoolConst(true))))
    else isLess

  private def hasRank(tpe: Type): Boolean = tpe.isNumeric || tpe == Type.Char

  /** A whole number for each value of a type that has a rank. Of two values, one
    * has a lower number exactly if `isBefore` puts it before the other.
    */
  private def rank(tpe: Type, value: Core): Core = tpe match
    case Type.Long  => value
    case Type.ULong => withOrder(value)
    case Type.Half | Type.Float => rank(Type.Double, Core.Convert(value, core.Type.Float64))
    case Type.Double =>
      // Adding 0.0 turns -0.0 into 0.0, which is equal to it.
      once(Core.Binary(BinaryOp.DecimalAdd, value, Core.Float64Const(0))) { value =>
        val ofNumber = once(Core.Bits(value)) { bits =>
          // The bits of negative numbers have the opposite order, apart from the sign.
          val others = Core.Binary(BinaryOp.UnsignedShiftRight, Core.Binary(BinaryOp.SignedShiftRight, bits, Core.IntConst(63)), Core.IntConst(1))
          Core.Binary(BinaryOp.Xor, bits, others)
        }
        Core.If(Core.Binary(BinaryOp.DecimalEqual, value, value), ofNumber, Core.IntConst(Long.MaxValue))
      }
    case _ => converted(value, tpe, core.Type.Int64)

  /** A number below 0, 0 or a number above 0. The operands can be read several times. */
  private def order(tpe: Type, left: Core, right: Core): Core = tpe match
    case Type.String => Core.Call(Runtime.compare, List(left, right))
    case data @ Type.Data(definition, args) if definition.isTuple =>
      val name = s"${keyOf(data)} (order)"
      requestOnce(name) {
        val (a, b) = (Core.Local("left"), Core.Local("right"))
        val orders = args.zipWithIndex.map((tpe, index) => order(tpe, Core.Field(a, 0, index), Core.Field(b, 0, index)))
        val body = orders.reduceRight { (first, others) =>
          once(first)(found => Core.If(Core.Binary(BinaryOp.Equal, found, Core.Int32Const(0)), others, found))
        }
        core.Function(name, List(core.Param("left", coreType(data)), core.Param("right", coreType(data))), core.Type.Int32, body)
      }
      Core.Call(name, List(left, right))
    case data: Type.Data => callFunction(DataType.Ordered.methods("compare"), List(data, data), List(left, right))
    case basic =>
      Core.If(isBefore(basic, left, right), Core.Int32Const(-1), Core.If(isBefore(basic, right, left), Core.Int32Const(1), Core.Int32Const(0)))

  // Hashes

  /** Keep IEEE comparisons for scalar expressions. Keys and the fields of
    * compound values need a reflexive comparison, including for NaNs.
    */
  private def sameValue(tpe: Type, left: Core, right: Core): Core =
    if !tpe.holdsDecimal then equal(tpe, left, right)
    else once(left) { a =>
      once(right) { b =>
        val bothNaN = both(Core.Binary(BinaryOp.DecimalNotEqual, a, a), Core.Binary(BinaryOp.DecimalNotEqual, b, b))
        Core.If(Core.Binary(BinaryOp.DecimalEqual, a, b), Core.BoolConst(true), bothNaN)
      }
    }

  /** Equal values have the same hash. */
  private def hash(tpe: Type, value: Core): Core =
    def constant(value: Int): Core = Core.Int32Const(value)
    /** The upper half of a product, whose bits depend on all of those in the number. */
    def mixed(number: Core): Core =
      val product = Core.Binary(BinaryOp.WrappingMul, number, Core.IntConst(0x9e3779b97f4a7c15L))
      Core.Convert(Core.Binary(BinaryOp.UnsignedShiftRight, product, Core.IntConst(32)), core.Type.Int32)
    tpe match
      case Type.Long | Type.ULong =>
        // The product alone would leave out what only differs in the first bits.
        once(value)(value => mixed(Core.Binary(BinaryOp.Xor, value, Core.Binary(BinaryOp.UnsignedShiftRight, value, Core.IntConst(32)))))
      case _: Type.Whole | Type.Char => mixed(converted(value, tpe, core.Type.Int64))
      case Type.Bool         => Core.If(value, constant(1), constant(0))
      case Type.Unit            => Core.Then(value, constant(0))
      case Type.String          => Core.Call(Runtime.hashText, List(value))
      // The numeric rank already normalizes signed zeros and all NaN payloads.
      case Type.Double | Type.Half | Type.Float => hash(Type.Long, rank(tpe, value))
      case data @ Type.Data(definition, _) =>
        if definition.isChangeable then throw Unsupported(s"${tpe.show} can't be the key of a map or an element of a set, because its content can change")
        else if definition.isCollection || (definition eq DataType.Exact) then callMethod(data, "_hash", value)
        else if Members.equality(data).isDefined then
          throw Unsupported(s"${tpe.show} can't be the key of a map or an element of a set, because it has its own '=='")
        else if definition.isClass then at(value)(place => mixed(Core.AddressOf(place)))
        else if definition.isTrait then
          val name = s"${keyOf(data)} (hash)"
          val params = List(core.Param("value", coreType(data)))
          val place = Core.Local("value")
          requestOver(name) {
            val choices = behind(data).zipWithIndex.map((tpe, index) => hash(tpe, Core.Field(place, index, 0)))
            core.Function(name, params, core.Type.Int32, choosing(place, choices, name, params))
          }
          Core.Call(name, List(value))
        else
          val name = s"${keyOf(data)} (hash)"
          requestOnce(name) {
            val place = Core.Local("value")
            def combined(first: Core, second: Core): Core =
              Core.Binary(BinaryOp.WrappingAdd, Core.Binary(BinaryOp.WrappingMul, first, constant(31)), second)
            val body = perCase(data, place) { dataCase =>
              dataCase.fieldTypes(data.args).zipWithIndex.map((tpe, index) => hash(tpe, Core.Field(place, dataCase.index, index)))
                .foldLeft(constant(dataCase.index + 1))(combined)
            }
            core.Function(name, List(core.Param("value", coreType(data))), core.Type.Int32, body)
          }
          Core.Call(name, List(value))
      case _: Type.Function => throw Unsupported(s"'$current' compares functions, which is not possible")
      case other            => throw IllegalArgumentException(s"$other has no hash")

  /** Equal values have the same one, in each run of a program and on every system.
    * It can stand for the value itself, because two different values almost never share it.
    */
  private def longHash(tpe: Type, value: Core): Core =
    def mixed(number: Core): Core = callLibrary("_mixed", Nil, number)
    def unsupported(reason: String) = throw Unsupported(s"a sketch can't tell apart values of the type ${tpe.show}, because $reason")
    tpe match
      case basic if hasRank(basic) => mixed(rank(basic, value))
      case Type.Bool             => mixed(Core.If(value, Core.IntConst(1), Core.IntConst(0)))
      case Type.Unit             => Core.Then(value, Core.IntConst(0))
      case Type.String           => Core.Call(Runtime.longHashText, List(value))
      case data @ Type.Data(definition, _) =>
        if definition.isChangeable then unsupported("their content can change")
        else if definition.isUnordered then callMethod(data, "_longHashInAnyOrder", value)
        else if definition.isCollection || (definition eq DataType.Exact) then callMethod(data, "_longHash", value)
        else if Members.equality(data).isDefined then unsupported("it has its own '=='")
        else if definition.isClass then unsupported("they are objects")
        else
          val name = s"${keyOf(data)} (long hash)"
          val params = List(core.Param("value", coreType(data)))
          val place = Core.Local("value")
          if definition.isTrait then
            requestOver(name) {
              val choices = behind(data).zipWithIndex.map((tpe, index) => longHash(tpe, Core.Field(place, index, 0)))
              core.Function(name, params, core.Type.Int64, choosing(place, choices, name, params))
            }
          else
            requestOnce(name) {
              val body = perCase(data, place) { dataCase =>
                dataCase.fieldTypes(data.args).zipWithIndex.map((tpe, index) => longHash(tpe, Core.Field(place, dataCase.index, index)))
                  .foldLeft(Core.IntConst(dataCase.index + 1): Core) { (before, next) =>
                    mixed(Core.Binary(BinaryOp.WrappingAdd, Core.Binary(BinaryOp.WrappingMul, before, Core.IntConst(31)), next))
                  }
              }
              core.Function(name, params, core.Type.Int64, body)
            }
          Core.Call(name, List(value))
      case _: Type.Function => unsupported("they are functions")
      case other            => throw IllegalArgumentException(s"$other has no hash")

  private def arrayEquality(element: Type): String =
    val tpe = Type.array(element)
    val name = s"${keyOf(tpe)} (==)"
    requestOnce(name) {
      val (left, right) = (Core.Local("left"), Core.Local("right"))
      val index = Core.Local("index")
      def here(array: Core)(use: Core => Core): Core = once(Core.Element(array, index)())(use)
      val isInside = Core.Binary(BinaryOp.SignedLess, index, Core.Length(left))
      val sameHere = here(left)(first => here(right)(second => sameValue(element, first, second)))
      val next = Core.Assign("index", Core.Binary(BinaryOp.WrappingAdd, index, Core.Int32Const(1)))
      // The loop ends at the first difference.
      val search = Core.Then(loop(both(isInside, sameHere), next), not(isInside))
      val body = both(
        Core.Binary(BinaryOp.Equal, Core.Length(left), Core.Length(right)),
        Core.LetMutable("index", Core.Int32Const(0), search)
      )
      core.Function(name, List(core.Param("left", coreType(tpe)), core.Param("right", coreType(tpe))), core.Type.Bool, body)
    }

  private def arrayWriter(element: Type): String =
    val tpe = Type.array(element)
    val name = s"${keyOf(tpe)} (write)"
    requestOnce(name) {
      val array = Core.Local("value")
      val elements = counting(Core.Length(array)) { index =>
        val separator = Core.If(Core.Binary(BinaryOp.Equal, index, Core.Int32Const(0)), Core.UnitConst, Core.WriteText(", "))
        Core.Then(separator, once(Core.Element(array, index)())(write(element, _)))
      }
      val body = inOrder(List(Core.WriteText("Array("), elements, Core.WriteText(")")))
      core.Function(name, List(core.Param("value", coreType(tpe))), core.Type.Unit, body)
    }

  private def equality(data: Type.Data): String =
    val name = s"${keyOf(data)} (==)"
    requestOnce(name) {
      val tpe = coreType(data)
      val (left, right) = (Core.Local("left"), Core.Local("right"))
      val fieldTests = data.definition.cases.map { dataCase =>
        dataCase.fieldTypes(data.args).zipWithIndex.map { (tpe, index) =>
          sameValue(tpe, Core.Field(left, dataCase.index, index), Core.Field(right, dataCase.index, index))
        }.reduceRightOption(both).getOrElse(Core.BoolConst(true))
      }
      val sameFields = perCase(data, left)(dataCase => fieldTests(dataCase.index))
      val body =
        if data.definition.cases.length == 1 then sameFields
        else both(Core.Binary(BinaryOp.Equal, Core.CaseOf(left), Core.CaseOf(right)), sameFields)
      core.Function(name, List(core.Param("left", tpe), core.Param("right", tpe)), core.Type.Bool, body)
    }

  private def equalityBehind(data: Type.Data): String =
    val name = s"${keyOf(data)} (==)"
    requestOver(name) {
      val (left, right) = (Core.Local("left"), Core.Local("right"))
      val params = List(core.Param("left", coreType(data)), core.Param("right", coreType(data)))
      val choices = behind(data).zipWithIndex.map((tpe, index) => sameValue(tpe, Core.Field(left, index, 0), Core.Field(right, index, 0)))
      val sameType = Core.Binary(BinaryOp.Equal, Core.CaseOf(left), Core.CaseOf(right))
      core.Function(name, params, core.Type.Bool, both(sameType, choosing(left, choices, name, params)))
    }

  private def perCase(data: Type.Data, place: Core)(body: DataCase => Core): Core =
    data.definition.cases.map(one => one -> body(one)).reduceRight { case ((one, result), (last, others)) =>
      val test = Core.Binary(BinaryOp.Equal, Core.CaseOf(place), Core.Int32Const(one.index))
      last -> Core.If(test, result, others)
    }._2

  private def write(tpe: Type, value: Core): Core = tpe match
    case Type.String => Core.Call(Runtime.writeString, List(value))
    case Type.Char   => Core.Call(Runtime.writeCharacter, List(value))
    case Type.Data(DataType.Array, List(element)) => Core.Call(arrayWriter(element), List(value))
    case data @ Type.Data(definition, _) if definition.isCollection || definition.isLibrary && definition.methods.contains("_write") =>
      callMethod(data, "_write", value, Core.TextConst(definition.name))
    case Type.Data(definition, _) if definition.isClass =>
      Core.Then(Core.WriteText(s"${definition.name}@"), at(value)(Core.WriteIdentity(_)))
    case data: Type.Data if data.definition.isTrait     => Core.Call(writerBehind(data), List(value))
    case data: Type.Data => Core.Call(writer(data), List(value))
    case _: Type.Function => throw Unsupported(s"'$current' prints a function, which is not possible")
    case Type.Unit       => Core.Then(value, Core.WriteText("()"))
    case _               => Core.Write(withSign(tpe, value), isUnsigned = tpe == Type.ULong)

  private def writer(data: Type.Data): String =
    val name = s"${keyOf(data)} (write)"
    requestOnce(name) {
      val value = Core.Local("value")
      // `Json` prints as the text that it stands for.
      val body = if JsonCode.isJson(data) || JsonCode.isOwn(data, "JsonPlaces") then callFunction(data.definition.methods("_writeTo"), Nil, List(value)) else perCase(data, value) { dataCase =>
        val fields = dataCase.fieldTypes(data.args).zipWithIndex.map((tpe, index) => write(tpe, Core.Field(value, dataCase.index, index)))
        val separated = fields.flatMap(field => List(Core.WriteText(", "), field)).drop(1)
        val parts = if dataCase.params.isEmpty then Nil else (Core.WriteText("(") :: separated) :+ Core.WriteText(")")
        inOrder(Core.WriteText(dataCase.name) :: parts)
      }
      core.Function(name, List(core.Param("value", coreType(data))), core.Type.Unit, body)
    }

  private def writerBehind(data: Type.Data): String =
    val name = s"${keyOf(data)} (write)"
    requestOver(name) {
      val value = Core.Local("value")
      val params = List(core.Param("value", coreType(data)))
      val choices = behind(data).zipWithIndex.map((tpe, index) => write(tpe, Core.Field(value, index, 0)))
      core.Function(name, params, core.Type.Unit, choosing(value, choices, name, params))
    }

  private def inOrder(parts: List[Core]): Core = parts.foldRight(Core.UnitConst: Core)(Core.Then(_, _))

  private def print(pieces: List[PrintPiece], endsLine: Boolean): Core =
    withPieces(pieces) { writes =>
      // The library only does this as a part of something else that is written.
      if isInLibrary && !endsLine then inOrder(writes)
      else inOrder((Core.Call(Runtime.beginLine, Nil) :: writes) ++ Option.when(endsLine)(Core.WriteText("\n")) :+ Core.Call(Runtime.endLine, Nil))
    }

  /** Evaluates all the values before `use` can write anything. */
  private def withPieces(pieces: List[PrintPiece])(use: List[Core] => Core): Core =
    withValues(pieces) { read =>
      use(read.map {
        case (PrintPiece.Characters(text), _)  => Core.WriteText(text)
        case (PrintPiece.Value(value), found) => write(actual(value.tpe), found)
      })
    }

  /** Evaluates all the values, and gives `use` each piece with a way to read its value. */
  private def withValues(pieces: List[PrintPiece])(use: List[(PrintPiece, Core)] => Core): Core =
    def evaluate(rest: List[PrintPiece], read: Vector[(PrintPiece, Core)]): Core = rest match
      case (piece @ PrintPiece.Characters(_)) :: more => evaluate(more, read :+ (piece, Core.UnitConst))
      case (piece @ PrintPiece.Value(value)) :: more  => once(expr(value))(found => evaluate(more, read :+ (piece, found)))
      case Nil                                       => use(read.toList)
    evaluate(pieces, Vector.empty)

  // Numbers

  private def message(what: String, span: Span): String = s"${sources.place(span)}: $what"

  private def stopIf(condition: Core, what: String, span: Span)(result: Core): Core =
    Core.Then(Core.If(condition, Core.Stop(message(what, span)), Core.UnitConst), result)

  private def tooBig(tpe: Type): String = s"the result doesn't fit in ${keyOf(tpe)}"

  /** Whether it is a number that the program writes down, and one like this. */
  private def isKnown(value: Core, test: Long => Boolean): Boolean = value match
    case Core.Int32Const(number) => test(number.toLong)
    case Core.IntConst(number)   => test(number)
    case _                       => false

  private def wholeArithmetic(op: ArithmeticOp, tpe: Type, left: Core, right: Core, span: Span): Core =
    def checked(checkedOp: CheckedOp): Core = mode match
      case _ if isInLibrary      => Core.Binary(plainOp(op, tpe), left, right)
      case BuildMode.Release     => Core.Binary(plainOp(op, tpe), left, right)
      case BuildMode.Development => Core.Checked(checkedOp, left, right, message(tooBig(tpe), span))
    def dividing(result: (Core, Core) => Core): Core =
      once(left) { l =>
        once(right) { r =>
          if isKnown(r, _ != 0) then result(l, r)
          else stopIf(Core.Binary(BinaryOp.Equal, r, whole(0, tpe)), "division by zero", span)(result(l, r))
        }
      }

    op match
      case ArithmeticOp.Add       => checked(if tpe.isUnsigned then CheckedOp.UnsignedAdd else CheckedOp.Add)
      case ArithmeticOp.Subtract  => checked(if tpe.isUnsigned then CheckedOp.UnsignedSub else CheckedOp.Sub)
      case ArithmeticOp.Multiply  => checked(if tpe.isUnsigned then CheckedOp.UnsignedMul else CheckedOp.Mul)
      case ArithmeticOp.Divide | ArithmeticOp.Remainder if tpe.isUnsigned => dividing(Core.Binary(plainOp(op, tpe), _, _))
      case ArithmeticOp.Remainder => dividing(Core.Binary(BinaryOp.Rem, _, _))
      case ArithmeticOp.Divide =>
        dividing { (l, r) =>
          val quotient = Core.Binary(BinaryOp.WrappingDiv, l, r)
          mode match
            case _ if isInLibrary  => quotient
            case BuildMode.Release => quotient
            case BuildMode.Development if isKnown(r, _ != -1) => quotient
            case BuildMode.Development =>
              // Only the smallest number divided by -1 is too big.
              val smallest = whole(if tpe == Type.Int then Int.MinValue else Long.MinValue, tpe)
              val overflows = Core.If(
                Core.Binary(BinaryOp.Equal, r, whole(-1, tpe)),
                Core.Binary(BinaryOp.Equal, l, smallest),
                Core.BoolConst(false)
              )
              stopIf(overflows, tooBig(tpe), span)(quotient)
        }
      case _ => Core.Binary(plainOp(op, tpe), left, right)

  /** Widening always works. In a development build, a number that doesn't fit
    * in the new whole type stops the program.
    */
  private def conversion(convert: Expr.Convert): Core =
    val written = actual(convert.value.tpe)
    val to = actual(convert.tpe)
    // A `Half` becomes a whole number like the `Float` with the same value.
    val (from, value) =
      if written == Type.Half && to.holdsWhole then (Type.Float, Core.Convert(expr(convert.value), core.Type.Float32))
      else (written, expr(convert.value))
    // As in Scala, a decimal number becomes an Int on the way to a smaller type, or a Long if that calculates as one.
    def converting(value: Core) =
      if from.isDecimal && to.onlyStores && to.holdsWhole then Core.Convert(Core.Convert(value, coreType(to.calculated)), coreType(to))
      else if from.isDecimal && to == Type.ULong then Core.Convert(value, core.Type.Int64, isUnsigned = true)
      else converted(value, from, coreType(to))
    def stopping(whole: Type.Whole)(fails: Core => Core): Core =
      if mode == BuildMode.Release || isInLibrary then converting(value)
      else once(value)(v => stopIf(fails(v), tooBig(whole), convert.span)(converting(v)))
    (from, to) match
      case (from: Type.Whole, to: Type.Whole) if from.lowest < to.lowest || from.highest > to.highest =>
        // A Long holds the numbers of all types, so that nothing gets lost in the comparison.
        stopping(to) { v =>
          val before = converted(v, from, core.Type.Int64)
          val differs = Core.Binary(BinaryOp.NotEqual, converted(converting(v), to, core.Type.Int64), before)
          // The highest bit of a ULong is the sign of a Long.
          if from != Type.ULong && to != Type.ULong || from.isUnsigned && to.isUnsigned then differs
          else Core.If(Core.Binary(BinaryOp.SignedLess, before, Core.IntConst(0)), Core.BoolConst(true), differs)
        }
      case (_, to: Type.Whole) if from.isDecimal =>
        stopping(to) { v =>
          // The fraction is dropped, so -2147483648.5 still fits in Int. For Long,
          // no Double lies between the smallest Long and the one below it.
          val wide = Core.Convert(v, core.Type.Float64)
          val lowest = to.lowest.toDouble
          val aboveLowest =
            if to != Type.Long then Core.Binary(BinaryOp.DecimalGreater, wide, Core.Float64Const(lowest - 1))
            else Core.Binary(BinaryOp.DecimalGreaterOrEqual, wide, Core.Float64Const(lowest))
          val fits = Core.If(aboveLowest, Core.Binary(BinaryOp.DecimalLess, wide, Core.Float64Const((to.highest + 1).toDouble)), Core.BoolConst(false))
          Core.If(fits, Core.BoolConst(false), Core.BoolConst(true)) // also stops for NaN
        }
      case _ => converting(value)

  private def plainOp(op: ArithmeticOp, tpe: Type): BinaryOp = op match
    case ArithmeticOp.Divide if tpe.isUnsigned     => BinaryOp.UnsignedDiv
    case ArithmeticOp.Remainder if tpe.isUnsigned  => BinaryOp.UnsignedRem
    case ArithmeticOp.ShiftRight if tpe.isUnsigned => BinaryOp.UnsignedShiftRight
    case ArithmeticOp.Add                => BinaryOp.WrappingAdd
    case ArithmeticOp.Subtract           => BinaryOp.WrappingSub
    case ArithmeticOp.Multiply           => BinaryOp.WrappingMul
    case ArithmeticOp.Divide             => BinaryOp.WrappingDiv
    case ArithmeticOp.Remainder          => BinaryOp.Rem
    case ArithmeticOp.And                => BinaryOp.And
    case ArithmeticOp.Or                 => BinaryOp.Or
    case ArithmeticOp.Xor                => BinaryOp.Xor
    case ArithmeticOp.ShiftLeft          => BinaryOp.ShiftLeft
    case ArithmeticOp.ShiftRight         => BinaryOp.SignedShiftRight
    case ArithmeticOp.ShiftRightUnsigned => BinaryOp.UnsignedShiftRight

  private def decimalOp(op: ArithmeticOp): BinaryOp = op match
    case ArithmeticOp.Add       => BinaryOp.DecimalAdd
    case ArithmeticOp.Subtract  => BinaryOp.DecimalSub
    case ArithmeticOp.Multiply  => BinaryOp.DecimalMul
    case ArithmeticOp.Divide    => BinaryOp.DecimalDiv
    case ArithmeticOp.Remainder => BinaryOp.DecimalRem
    case _                      => throw IllegalArgumentException(s"$op needs whole numbers")

  private def wholeOp(op: CompareOp): BinaryOp = op match
    case CompareOp.Equal          => BinaryOp.Equal
    case CompareOp.NotEqual       => BinaryOp.NotEqual
    case CompareOp.Less           => BinaryOp.SignedLess
    case CompareOp.LessOrEqual    => BinaryOp.SignedLessOrEqual
    case CompareOp.Greater        => BinaryOp.SignedGreater
    case CompareOp.GreaterOrEqual => BinaryOp.SignedGreaterOrEqual

  private def decimalOp(op: CompareOp): BinaryOp = op match
    case CompareOp.Equal          => BinaryOp.DecimalEqual
    case CompareOp.NotEqual       => BinaryOp.DecimalNotEqual
    case CompareOp.Less           => BinaryOp.DecimalLess
    case CompareOp.LessOrEqual    => BinaryOp.DecimalLessOrEqual
    case CompareOp.Greater        => BinaryOp.DecimalGreater
    case CompareOp.GreaterOrEqual => BinaryOp.DecimalGreaterOrEqual
