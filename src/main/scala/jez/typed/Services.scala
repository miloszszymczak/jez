package jez.typed

import scala.collection.mutable
import scala.collection.mutable.ListBuffer

import jez.syntax.Span

/** A class, an object or a function with `@service`. `place` is where it stands, such as `mail.jez:3:1`, and `source` the start of its file. */
final case class Service(definition: DataType | Signature, place: String, file: String, span: Span, source: Int):
  def name: String = definition match
    case data: DataType      => data.name
    case function: Signature => function.name

  def shown: String = s"$name ($place)"

  /** What it provides. */
  def tpe: Type = definition match
    case data: DataType      => data.self
    case function: Signature => function.result

  def parameters: List[Parameter] = definition match
    case data: DataType      => data.cases.head.parameters
    case function: Signature => function.parameters

  def isObject: Boolean = definition match
    case data: DataType => data.isObject
    case _: Signature   => false

  def create(args: List[Argument], span: Span): Expr = definition match
    case data: DataType      => Expr.Create(data.cases.head, Nil, args, span)
    case function: Signature => Expr.Call(function, Nil, None, args, isExact = false)(span)

/** What a call of `inject` creates, for `jez check --services`. */
final case class Injection(span: Span, lines: List[String])

/** Writes the code for `inject[App](settings)`, which creates an `App` and the services that it needs. `fits` tells
  * whether a value has a type or extends it, and `convert` makes it one of that type. `take` gets all services that matter, and `note` what each parameter gets.
  */
private final class Services(all: List[Service], errors: Errors, fits: (Expr, Type) => Boolean, convert: (Expr, Type, Span) => Option[Expr], take: Service => Unit, note: Notes.Injected => Unit):
  import Services.*

  /** `given_` are the values that were passed, each of them a variable or a fixed value. */
  def inject(needed: Type, given_ : List[(Expr, Span)], span: Span): Option[(List[Statement], Expr, Injection)] =
    val work = Work(given_, span)
    val label = s"'inject[${needed.show}]'"
    val result = work.answer(Need(label, needed, hasDefault = false)).collect { case Answer.Value(value) => value }
    for case ((value, span), index) <- given_.zipWithIndex if result.isDefined && !work.used(index) do errors.report(s"nothing needs the passed ${value.tpe.show}", span)
    result.map(value => (work.statements(value), value, Injection(span, s"inject[${needed.show}]" :: work.lines.toList)))

  /** One call of `inject`. */
  private final class Work(given_ : List[(Expr, Span)], span: Span):
    val used = mutable.Set.empty[Int]
    val lines = ListBuffer.empty[String]
    private val steps = ListBuffer.empty[Step]
    private val made = mutable.Map.empty[Service, Option[Expr]]

    /** Who first asked for a service, and for which `Shared` with it, if any. */
    private val asked = mutable.Map.empty[Service, (String, Option[Type])]
    private var count = 0

    /** The services that are being created, each with the type that asked for it. */
    private var path = List.empty[(Service, Type)]

    /** What a parameter gets, or nothing after an error. Adds a line about it to `notes`. */
    def answer(need: Need, notes: ListBuffer[String] = ListBuffer.empty): Option[Answer] =
      def wrong(problem: String) =
        errors.report(s"${need.label} needs $problem", span)
        None
      def twice(tpe: Type, passed: List[Int], services: List[Fitting]) =
        if passed.nonEmpty then wrong(s"one ${tpe.show}, but ${passed.length} passed values fit: ${listed(passed.map(typeOf))}. Pass only one of them")
        else
          for one <- services do take(one.service)
          got(services.map(_.service.definition))
          wrong(s"one ${tpe.show}, but ${services.length} services fit: ${listed(services.map(_.service.shown))}. Ask for one of these types, or pass one to 'inject'")

      def got(sources: List[DataType | Signature | Span]) = for parameter <- need.parameter; source <- sources do note(Notes.Injected(parameter, source))

      /** The one value that fits. The inner result is empty if there is none. */
      def one(tpe: Type): Option[Option[Expr]] =
        val (passed, services) = (passedFor(tpe), servicesFor(tpe))
        def alone = sharedIn(tpe).filter(passedFor(_).nonEmpty)
        (passed, services) match
          case (Nil, _) if alone.isDefined => wrong(s"a ${tpe.show}, but a ${alone.get.show} was passed without a Shared. Something could change it without the lock, so pass a ${tpe.show}")
          case (List(index), _) =>
            notes += s"the passed ${typeOf(index)}${without(services)}"
            got(List(given_(index)._2))
            use(index, tpe).map(Some(_))
          case (Nil, Nil) => Some(None)
          case (Nil, List(service)) =>
            notes += service.described + (if need.hasDefault then ", not the default value, because a service fits" else "")
            got(List(service.service.definition))
            create(service, tpe, need.label, isLast = path.isEmpty).map(Some(_))
          case _ => twice(tpe, passed, services)
      def missing: Option[Answer] =
        if need.hasDefault then
          notes += "the default value, because nothing else fits"
          Some(Answer.Default)
        else wrong(s"${JsonCode.article(need.tpe)}, but nothing fits. ${advice(need.tpe)}")

      need.tpe.known match
        case Type.Unknown => None
        case tpe if passedFor(tpe).nonEmpty => one(tpe).map(_.fold(Answer.Default)(Answer.Value(_)))
        case Type.Data(DataType.Option, List(inner)) =>
          one(inner).flatMap {
            case Some(found)             => Some(Answer.Value(JsonCode.some(found)))
            case None if need.hasDefault => missing
            case None =>
              notes += "None, because nothing fits"
              Some(Answer.Value(Expr.Create(DataType.Option.cases.find(_.name == "None").get, List(inner), Nil, span)))
          }
        case tpe @ Type.Data(definition @ (DataType.List | DataType.Vector), List(element)) if isPart(element) =>
          val (passed, services) = (passedFor(element), servicesFor(element))
          if passed.isEmpty && services.isEmpty && need.hasDefault then missing
          else
            val found =
              if passed.nonEmpty then
                notes += s"the passed ${listed(passed.map(typeOf))}${without(services)}"
                got(passed.map(given_(_)._2))
                passed.map(use(_, element))
              else
                notes += (if services.isEmpty then s"an empty ${definition.name}, because nothing fits" else services.map(_.described).mkString(", "))
                got(services.map(_.service.definition))
                services.map(create(_, element, need.label, isLast = false))
            Option.when(found.forall(_.isDefined))(Answer.Value(Expr.FromArray(Expr.MakeArray(element, found.flatten), tpe)))
        case tpe => one(tpe).flatMap(_.fold(missing)(found => Some(Answer.Value(found))))

    private def passedFor(tpe: Type): List[Int] = given_.indices.filter(index => fits(given_(index)._1, tpe)).toList
    private def servicesFor(tpe: Type): List[Fitting] =
      def fitting(tpe: Type) = all.filter(service => fits(Expr.Read(Variable("service", service.tpe, mutable = false)), tpe))
      fitting(tpe).map(Fitting(_, None)) ++ sharedIn(tpe).toList.flatMap(inner => fitting(inner).map(Fitting(_, Some(inner))))
    private def typeOf(index: Int): String = given_(index)._1.tpe.show

    private def use(index: Int, tpe: Type): Option[Expr] =
      used += index
      convert(given_(index)._1, tpe, span)

    /** Says why these services aren't taken. */
    private def without(services: List[Fitting]): String =
      if services.isEmpty then "" else s", not ${listed(services.map(_.service.shown))}, because passed values come first"

    /** The service as this type. Nothing else can use the last one, so it needs no variable. */
    private def create(fitting: Fitting, tpe: Type, label: String, isLast: Boolean): Option[Expr] =
      val Fitting(service, inner) = fitting
      take(service)
      path.indexWhere(_._1 == service) match
        case -1 =>
          val shared = inner.map(_ => tpe)
          val (before, sharedBefore) = asked.getOrElseUpdate(service, (label, shared))
          if sharedBefore.map(_.show) != shared.map(_.show) then
            val problem = (sharedBefore, shared) match
              case (Some(one), Some(other)) => s"$label needs a ${other.show}, but $before needs a ${one.show}. ${service.name} can have only one lock, so both have to ask for the same type"
              case (one, other)             =>
                val (alone, locked) = if one.isDefined then (label, before) else (before, label)
                s"$alone needs ${service.name} alone, but $locked needs it in a ${one.orElse(other).get.show}. Something could change it without the lock, so both have to ask for the Shared"
            errors.report(problem, span)
            None
          else
            val value = made.getOrElse(service, {
              path ::= service -> tpe
              val created = creation(service)
              path = path.tail
              val value = created.flatMap { created =>
                def named(tpe: Type, value: Expr, start: Option[Expr]) =
                  val variable = Variable(service.name.updated(0, service.name.head.toLower), tpe, mutable = false)
                  steps += Step(variable, value, start)
                  Expr.Read(variable)
                inner match
                  case Some(inner)                         => convert(created, inner, span).map(start => named(tpe, sharing(inner, start), Some(start)))
                  case None if isLast || service.isObject => Some(created)
                  case None                                => Some(named(service.tpe, created, None))
              }
              made(service) = value
              value
            })
            value.flatMap(convert(_, tpe, span))
        case index =>
          val hops = (path.take(index).reverse :+ (service -> tpe)).map { (next, asked) =>
            if asked.show == next.name then asked.show else s"${asked.show} (${next.name})"
          }
          errors.report(s"services can't need each other in a circle: ${service.name} needs ${hops.mkString(", which needs ")}", span)
          None

    /** `Shared(start)` */
    private def sharing(tpe: Type, start: Expr): Expr =
      val function = DataType.Shared.companion("_create")
      Expr.Call(function, List(tpe), None, List(Argument(function.parameters.head, Expr.Lambda(Nil, start))), isExact = false)(span)

    /** Defines a variable for each service. What only a service in a `Shared` uses is created inside of that, so it can change too. */
    def statements(result: Expr): List[Statement] =
      var left = steps.toList
      for shared <- steps.reverseIterator; start <- shared.start do
        val inside = steps.takeWhile(_ ne shared).foldRight(List.empty[Step]) { (one, inside) =>
          def isUsed(value: Expr) = reads(value, one.variable)
          val isInside = one.start.isEmpty && left.exists(_ eq one) && !isUsed(result) && !left.exists(other => (other ne shared) && !inside.exists(_ eq other) && isUsed(other.value))
          if isInside then one :: inside else inside
        }
        if inside.nonEmpty then
          val value = sharing(start.tpe, Expr.Block(inside.map(_.statement), start))
          left = left.filterNot(one => inside.exists(_ eq one)).map(one => if one eq shared then one.copy(value = value) else one)
      left.map(_.statement)

    private def creation(service: Service): Option[Expr] =
      val notes = service.parameters.map { parameter =>
        val note = ListBuffer.empty[String]
        (parameter, note, answer(Need(s"'${parameter.name}' of ${service.shown}", parameter.variable.tpe, parameter.hasDefault, Some(parameter.variable)), note))
      }
      count += 1
      val kind = service.definition match
        case _: Signature                => s", a function for ${JsonCode.article(service.tpe)}"
        case _ if service.isObject       => ", an object"
        case _                           => ""
      lines += s"  $count. ${service.shown}$kind"
      for (parameter, note, _) <- notes do lines += s"       ${parameter.name}: ${parameter.variable.tpe.show} = ${note.mkString}"
      Option.when(notes.forall(_._3.isDefined)) {
        service.create(notes.collect { case (parameter, _, Some(Answer.Value(value))) => Argument(parameter, value) }, span)
      }

private object Services:
  private final case class Need(label: String, tpe: Type, hasDefault: Boolean, parameter: Option[Variable] = None)

  /** A service that fits, and what it is inside of a `Shared` if that is needed. */
  private final case class Fitting(service: Service, inner: Option[Type]):
    def described: String = service.name + (if inner.isDefined then " in a Shared" else "")

  /** A variable for a service. For one in a `Shared`, `start` is what is inside of that. */
  private final case class Step(variable: Variable, value: Expr, start: Option[Expr]):
    def statement: Statement = Statement.Define(variable, value)

  /** Whether some code reads a variable. */
  private def reads(part: Any, variable: Variable): Boolean = part match
    case Expr.Read(found)                                       => found eq variable
    case _: (DataType | Signature | DataCase | Variable | Type) => false
    case parts: Iterable[?]                                     => parts.exists(reads(_, variable))
    case part: Product                                          => part.productIterator.exists(reads(_, variable))
    case _                                                      => false

  private def sharedIn(tpe: Type): Option[Type] = tpe.known match
    case Type.Data(DataType.Shared, List(inner)) => Some(inner)
    case _                                       => None

  private enum Answer:
    case Value(expr: Expr)
    case Default

  /** Whether a list of this type can be one of services, and isn't only data. */
  private def isPart(tpe: Type): Boolean = tpe.known match
    case Type.Data(definition, _) => definition.isTrait || definition.isClass || definition.isObject
    case _                        => false

  private def listed(names: List[String]): String = if names.length < 2 then names.mkString else s"${names.init.mkString(", ")} and ${names.last}"

  private def advice(tpe: Type): String = tpe.known match
    case Type.Data(DataType.Shared, List(inner)) if isPart(inner) => advice(inner)
    case tpe if tpe.isNumeric || tpe.isExact || Set(Type.String, Type.Bool, Type.Char)(tpe) =>
      "Put the value into a record of settings, and pass that to 'inject'"
    case Type.Data(definition, _) if definition.isTrait => "Put '@service' before a class that extends it, or pass one to 'inject'"
    case Type.Data(definition, _) if !definition.isLibrary && (definition.isClass || definition.isObject) => s"Put '@service' before '${definition.name}', or pass one to 'inject'"
    case _ => "Pass one to 'inject'"
