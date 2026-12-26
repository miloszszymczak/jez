package jez.typed

import scala.collection.mutable
import scala.collection.mutable.ListBuffer

import jez.syntax.Span

/** A class or an object with `@service`. `place` is where it stands, such as `mail.jez:3:1`, and `source` the start of its file. */
final case class Service(data: DataType, place: String, file: String, span: Span, source: Int):
  def shown: String = s"${data.name} ($place)"

/** What a call of `inject` creates, for `jez check --services`. */
final case class Injection(span: Span, lines: List[String])

/** Writes the code for `inject[App](settings)`, which creates an `App` and the services that it needs. `fits` tells
  * whether a value has a type or extends it, and `convert` makes it one of that type. `take` gets all services that matter.
  */
private final class Services(all: List[Service], errors: Errors, fits: (Expr, Type) => Boolean, convert: (Expr, Type, Span) => Option[Expr], take: Service => Unit):
  import Services.*

  /** `given_` are the values that were passed, each of them a variable or a fixed value. */
  def inject(needed: Type, given_ : List[(Expr, Span)], span: Span): Option[(List[Statement], Expr, Injection)] =
    val work = Work(given_, span)
    val label = s"'inject[${needed.show}]'"
    val result = work.answer(Need(label, needed, hasDefault = false)).collect { case Answer.Value(value) => value }
    for case ((value, span), index) <- given_.zipWithIndex if result.isDefined && !work.used(index) do errors.report(s"nothing needs the passed ${value.tpe.show}", span)
    result.map(value => (work.steps.toList, value, Injection(span, s"inject[${needed.show}]" :: work.lines.toList)))

  /** One call of `inject`. */
  private final class Work(given_ : List[(Expr, Span)], span: Span):
    val used = mutable.Set.empty[Int]
    val steps = ListBuffer.empty[Statement]
    val lines = ListBuffer.empty[String]
    private val made = mutable.Map.empty[Service, Option[Expr]]
    private var count = 0

    /** The services that are being created, each with the type that asked for it. */
    private var path = List.empty[(Service, Type)]

    /** What a parameter gets, or nothing after an error. Adds a line about it to `notes`. */
    def answer(need: Need, notes: ListBuffer[String] = ListBuffer.empty): Option[Answer] =
      def wrong(problem: String) =
        errors.report(s"${need.label} needs $problem", span)
        None
      def twice(tpe: Type, passed: List[Int], services: List[Service]) =
        if passed.nonEmpty then wrong(s"one ${tpe.show}, but ${passed.length} passed values fit: ${listed(passed.map(typeOf))}. Pass only one of them")
        else
          services.foreach(take)
          wrong(s"one ${tpe.show}, but ${services.length} services fit: ${listed(services.map(_.shown))}. Ask for one of these types, or pass one to 'inject'")

      /** The one value that fits. The inner result is empty if there is none. */
      def one(tpe: Type): Option[Option[Expr]] =
        val (passed, services) = (passedFor(tpe), servicesFor(tpe))
        (passed, services) match
          case (List(index), _) =>
            notes += s"the passed ${typeOf(index)}${without(services)}"
            use(index, tpe).map(Some(_))
          case (Nil, Nil) => Some(None)
          case (Nil, List(service)) =>
            notes += service.data.name + (if need.hasDefault then ", not the default value, because a service fits" else "")
            create(service, tpe, isLast = path.isEmpty).map(Some(_))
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
                passed.map(use(_, element))
              else
                notes += (if services.isEmpty then s"an empty ${definition.name}, because nothing fits" else services.map(_.data.name).mkString(", "))
                services.map(create(_, element, isLast = false))
            Option.when(found.forall(_.isDefined))(Answer.Value(Expr.FromArray(Expr.MakeArray(element, found.flatten), tpe)))
        case tpe => one(tpe).flatMap(_.fold(missing)(found => Some(Answer.Value(found))))

    private def passedFor(tpe: Type): List[Int] = given_.indices.filter(index => fits(given_(index)._1, tpe)).toList
    private def servicesFor(tpe: Type): List[Service] = all.filter(service => fits(Expr.Read(Variable("service", service.data.self, mutable = false)), tpe))
    private def typeOf(index: Int): String = given_(index)._1.tpe.show

    private def use(index: Int, tpe: Type): Option[Expr] =
      used += index
      convert(given_(index)._1, tpe, span)

    /** Says why these services aren't taken. */
    private def without(services: List[Service]): String =
      if services.isEmpty then "" else s", not ${listed(services.map(_.shown))}, because passed values come first"

    /** The service as this type. Nothing else can use the last one, so it needs no variable. */
    private def create(service: Service, tpe: Type, isLast: Boolean): Option[Expr] =
      take(service)
      path.indexWhere(_._1 == service) match
        case -1 =>
          val value = made.getOrElse(service, {
            path ::= service -> tpe
            val created = creation(service)
            path = path.tail
            val value = created.map { created =>
              if isLast || service.data.isObject then created
              else
                val variable = Variable(service.data.name.updated(0, service.data.name.head.toLower), service.data.self, mutable = false)
                steps += Statement.Define(variable, created)
                Expr.Read(variable)
            }
            made(service) = value
            value
          })
          value.flatMap(convert(_, tpe, span))
        case index =>
          val hops = (path.take(index).reverse :+ (service -> tpe)).map { (next, asked) =>
            if asked.show == next.data.name then asked.show else s"${asked.show} (${next.data.name})"
          }
          errors.report(s"services can't need each other in a circle: ${service.data.name} needs ${hops.mkString(", which needs ")}", span)
          None

    private def creation(service: Service): Option[Expr] =
      val dataCase = service.data.cases.head
      val notes = dataCase.parameters.map { parameter =>
        val note = ListBuffer.empty[String]
        (parameter, note, answer(Need(s"'${parameter.name}' of ${service.shown}", parameter.variable.tpe, parameter.hasDefault), note))
      }
      count += 1
      lines += s"  $count. ${service.shown}${if service.data.isObject then ", an object" else ""}"
      for (parameter, note, _) <- notes do lines += s"       ${parameter.name}: ${parameter.variable.tpe.show} = ${note.mkString}"
      Option.when(notes.forall(_._3.isDefined)) {
        Expr.Create(dataCase, Nil, notes.collect { case (parameter, _, Some(Answer.Value(value))) => Argument(parameter, value) }, span)
      }

private object Services:
  private final case class Need(label: String, tpe: Type, hasDefault: Boolean)

  private enum Answer:
    case Value(expr: Expr)
    case Default

  /** Whether a list of this type can be one of services, and isn't only data. */
  private def isPart(tpe: Type): Boolean = tpe.known match
    case Type.Data(definition, _) => definition.isTrait || definition.isClass || definition.isObject
    case _                        => false

  private def listed(names: List[String]): String = if names.length < 2 then names.mkString else s"${names.init.mkString(", ")} and ${names.last}"

  private def advice(tpe: Type): String = tpe.known match
    case tpe if tpe.isNumeric || tpe.isExact || Set(Type.String, Type.Bool, Type.Char)(tpe) =>
      "Put the value into a record of settings, and pass that to 'inject'"
    case Type.Data(definition, _) if definition.isTrait => "Put '@service' before a class that extends it, or pass one to 'inject'"
    case Type.Data(definition, _) if !definition.isLibrary && (definition.isClass || definition.isObject) => s"Put '@service' before '${definition.name}', or pass one to 'inject'"
    case _ => "Pass one to 'inject'"
