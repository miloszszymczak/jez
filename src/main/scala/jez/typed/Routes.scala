package jez.typed

import jez.syntax.{ParamKind, SourceError, Span}

/** Which requests a method of a controller answers. `path` comes after that of its class. */
final case class Route(method: String, path: String, span: Span)

/** A part of a request that a parameter gets its value from. */
enum RequestPart:
  case Header(name: String)
  case Cookie(name: String)

/** Makes the code that takes the arguments of a function out of a request, and turns its result into an answer. The rest
  * is in `routes.jez`.
  */
private final class Routes(errors: Errors):
  import JsonCode.{ifPresent, inOrder, isOption, some}
  import Routes.*

  /** The code for a route. `method` and `path` are empty if they aren't written there. */
  def answerer(handler: Handler, method: Option[String], path: Option[String], span: Span): Option[Work] =
    val names = path.map(namesIn)
    val problems = path.flatMap(problemIn).toList ++ problemsOf(handler, method, names)
    for problem <- problems do errors.report(problem, span)
    Option.when(problems.isEmpty)(work(handler, names.getOrElse(Nil), ""))

  private def work(handler: Handler, names: List[String], group: String): Work =
    val isStreamed = handler.params.zip(handler.inputs).exists((param, tpe) => Set(Source.Parts, Source.Values)(sourceOf(param, tpe, names)))
    Work(isStreamed, described(handler, names, group), made(handler, names))

  def added(server: Expr, method: Expr, under: Expr, path: Expr, work: Work, span: Span): Expr =
    val add = serverType.methods("_addRoute")
    Expr.Call(add, Nil, Some(server), add.parameters.zip(List(method, under, path, Expr.Bool(work.isStreamed), work.describe, work.answer)).map(Argument(_, _)), isExact = false)(span)

  /** Adds the routes of a controller to a server. For one with type parameters, `data` says what they stand for. */
  private def adding(data: Type.Data, controller: Expr, server: Expr, under: Expr): Expr =
    def variable(name: String, value: Expr) = Variable(name, value.tpe, mutable = false)
    val (onto, behind, object_) = (variable("server", server), variable("under", under), variable(data.definition.name, controller))
    val calls = routesOf(data.definition).map { (method, route) =>
      val path = pathOf(data.definition, route)
      val handler = handlerOf(data, method, Expr.Read(object_))
      for problem <- problemsOf(handler, Some(route.method), Some(namesIn(path))) do errors.report(s"$problem, in ${data.show}", route.span)
      added(Expr.Read(onto), Expr.Text(route.method), Expr.Read(behind), Expr.Text(path), work(handler, namesIn(path), data.definition.name), route.span)
    }
    Expr.Block(List(Statement.Define(onto, server), Statement.Define(object_, controller), Statement.Define(behind, under)), inOrder(calls))

  /** Gives a class that extends `Controller` the hidden method that adds its routes. */
  def addMethod(data: DataType, span: Span): Unit =
    if !data.isClass then errors.report(s"only a class can be a controller, and '${data.name}' is none", span)
    else
      if routesOf(data).isEmpty then errors.report(s"'${data.name}' has no routes. They need an annotation, such as '@get(\"/users\")'", span)
      val inherited = typeOf("Controller").methods(addingMethod)
      val params = inherited.parameters.map(one => Parameter(Variable(one.name, one.variable.tpe, mutable = false), writesDefault = false))
      val method = Signature(addingMethod, Place.Method(data), Nil, Some(params), Type.Unit, isPrivate = false, isInfix = false, isOverride = true, isFinished = true, origin = data.origin)
      method.body = Expr.Builtin(Operation.AddRoutes(data.self), (method.self.get :: params.map(_.variable)).map(Expr.Read(_)), Type.Unit)
      data.methods += addingMethod -> method

  /** Reports mistakes in the routes of a type, also if nothing uses it. */
  def checkController(data: DataType, span: Span): Unit =
    if !data.isClass || !isController(data.self) then
      val first = data.methods.values.flatMap(_.route).toList.sortBy(_.span.start).headOption
      errors.report(needsController, first.fold(span)(_.span))
    else
      val found = routesOf(data)
      for (method, route) <- found do
        val problems =
          if method.isPrivate then List(s"'${method.name}' can't be private, because the server calls it")
          else if method.ownTypeParams.nonEmpty then List(s"'${method.name}' can't have type parameters, because a request doesn't say what they are")
          else problemsOf(handlerOf(data.self, method, Expr.Invalid), Some(route.method), Some(namesIn(pathOf(data, route))))
        for problem <- problems do errors.report(problem, route.span)
      def shape(route: Route) = route.method -> pathOf(data, route).replaceAll("\\{[^/]*\\*\\}", "{*}").replaceAll("\\{[^/*]*\\}", "{}")
      for ((method, route), index) <- found.zipWithIndex; (other, _) <- found.take(index).find((_, before) => shape(before) == shape(route)) do
        errors.report(s"'${method.name}' has the same route as '${other.name}'", route.span)

  private def handlerOf(data: Type.Data, method: Signature, controller: Expr): Handler =
    Handler.of(method, Some(controller), isExact = false, method.route.fold(Span(0, 0))(_.span), Some(data.args))

  // Mistakes

  /** `names` are those in the path, if the compiler knows it. */
  private def problemsOf(handler: Handler, method: Option[String], names: Option[List[String]]): List[String] =
    val params = handler.params.zip(handler.inputs)
    val hasRequest = handler.inputs.exists(isRequest)
    val ofParams = params.flatMap { (param, tpe) =>
      sourceOf(param, tpe, names.getOrElse(Nil)) match
        case _ if param.kind != ParamKind.Single => Some(s"the parameter '${param.name}' of a route can't have '*' or '=>'")
        case _ if param.name == "_" && !isRequest(tpe) => Some(s"a route needs the names of its parameters. Write the function here, as in '(id: ${tpe.show}) => ...'")
        case Source.Query(name) if names.isEmpty => Some(s"the path has to be written here, so that it is clear where '$name' comes from")
        case Source.Body =>
          JsonCode.problem(tpe, reads = true).map(reason => s"'${param.name}' can't be read from the body, because $reason")
            .orElse(Option.when(hasNoBody(method))(s"'${param.name}' would be the body, because it is ${JsonCode.article(tpe)}, but a ${method.get} request has none"))
        case Source.Values =>
          JsonCode.problem(elementOf(tpe), reads = true).map(reason => s"'${param.name}' can't be read from the lines of the body, because $reason")
            .orElse(Option.when(hasNoBody(method))(s"'${param.name}' would be the body, but a ${method.get} request has none"))
        case Source.Bytes | Source.Parts if hasNoBody(method) => Some(s"'${param.name}' would be the body, but a ${method.get} request has none")
        case Source.Header(name) if !isText(tpe) => Some(s"'${param.name}' can't be ${JsonCode.article(tpe)}, because it comes from the header '$name'")
        case Source.Cookie(name) if !isText(tpe) => Some(s"'${param.name}' can't be ${JsonCode.article(tpe)}, because it comes from the cookie '$name'")
        case Source.Path(name) if !isText(tpe)   => Some(s"'${param.name}' can't be ${JsonCode.article(tpe)}, because it comes from the path")
        case _ => None
    }
    val bodies = params.filter((param, tpe) => Set(Source.Body, Source.Bytes, Source.Parts, Source.Values)(sourceOf(param, tpe, names.getOrElse(Nil))))
    val several = bodies.lift(1).map((param, _) => s"'${bodies.head._1.name}' and '${param.name}' would both be the body, and a request has only one")
    val unused = for name <- names.getOrElse(Nil) if !hasRequest && !params.exists((param, tpe) => sourceOf(param, tpe, names.get) == Source.Path(name)) yield
      s"the path has '{$name}', but the function has no parameter with this name"
    ofParams ++ several ++ unused ++ problemOf(handler.result)

  private def hasNoBody(method: Option[String]): Boolean = method.exists(Set("GET", "HEAD"))

  /** Says why the result of a function can't be an answer. */
  private def problemOf(tpe: Type): Option[String] = tpe.known match
    case Type.Unknown | Type.Unit | Type.String         => None
    case tpe if isOwn(tpe, "Response")                  => None
    case Type.Data(DataType.Option, List(inner))        => problemOf(inner)
    case Type.Data(DataType.Result, List(value, error)) => problemOf(value).orElse(problemOfError(error))
    case Type.Data(_, List(value)) if isOwn(tpe, "Created") => problemOf(JsonCode.problem(value, reads = false), value)
    case tpe if isStream(tpe) =>
      val value = elementOf(tpe)
      if value == Type.bytes || isOwn(value, "Event") then None else problemOf(JsonCode.problem(value, reads = false), tpe)
    case other                                          => problemOf(JsonCode.problem(other, reads = false), other)

  private def problemOf(reason: Option[String], tpe: Type): Option[String] =
    reason.map(reason => s"${tpe.show} can't be the answer of a route, because $reason")

  private def problemOfError(tpe: Type): Option[String] =
    val error = Expr.Read(Variable("error", tpe, mutable = false))
    Option.when(!isOwn(tpe, "Response") && !member(error, "status").exists(_.tpe.known == Type.Int)) {
      s"the error ${tpe.show} needs 'fn status: Int', which is the status of the answer"
    }

  // Arguments

  private enum Source:
    case Request, Body, Bytes
    /** A stream of bytes, and one of values as JSON on each line. */
    case Parts, Values
    case Path(name: String)
    case Query(name: String)
    case Header(name: String)
    case Cookie(name: String)

  private def sourceOf(param: Parameter, tpe: Type, names: List[String]): Source =
    param.origin match
      case Some(RequestPart.Header(name))   => Source.Header(name)
      case Some(RequestPart.Cookie(name))   => Source.Cookie(name)
      case _ if isRequest(tpe)              => Source.Request
      case _ if names.contains(param.naming.name) => Source.Path(param.naming.name)
      case _ if isText(tpe)                 => Source.Query(param.naming.name)
      case _ if inner(tpe) == Type.bytes    => Source.Bytes
      case _ if isStream(inner(tpe))        => if elementOf(inner(tpe)) == Type.bytes then Source.Parts else Source.Values
      case _                                => Source.Body

  /** Reads all arguments before it reports what is wrong with them. */
  private def made(handler: Handler, names: List[String]): Expr =
    val asked = Variable("request", request, mutable = false)
    val input = Variable("input", Type.Data(typeOf("_Input"), Nil), mutable = false)
    val inputs = handler.params.zip(handler.inputs).map { (param, tpe) =>
      val source = sourceOf(param, tpe, names)
      val isNeeded = !param.hasDefault && !isOption(tpe)
      def text(kind: String, name: String) =
        val value = inner(tpe)
        callOf("_argument", List(value), Expr.Read(input), Expr.Text(kind), Expr.Text(name), Expr.Text(expected(value)), Expr.Bool(isNeeded))
      val read = source match
        case Source.Request      => None
        case Source.Path(name)   => Some(text("path", name))
        case Source.Query(name)  => Some(text("query", name))
        case Source.Header(name) => Some(text("header", name))
        case Source.Cookie(name) => Some(text("cookie", name))
        case Source.Body         => Some(callOf("_bodyArgument", List(inner(tpe)), Expr.Read(input), Expr.Bool(isNeeded)))
        case Source.Bytes        => Some(call("_bytesArgument", Expr.Read(input), Expr.Bool(isNeeded)))
        case Source.Parts        => Some(call("_streamArgument", Expr.Read(input)))
        case Source.Values       => Some(callOf("_linesArgument", List(elementOf(inner(tpe))), Expr.Read(input)))
      (param, tpe, read.map(_ -> Variable(param.name, Type.option(inner(tpe)), mutable = false)))
    }
    val wrong = call("_wrongInput", Expr.Read(input))
    def complete(rest: List[(Parameter, Type, Option[(Expr, Variable)])], args: List[Expr]): Expr = rest match
      case Nil => answer(handler.call(args.reverse))
      case (_, _, None) :: others => complete(others, Expr.Read(asked) :: args)
      case (param, tpe, Some((_, read))) :: others =>
        handler.default(param) match
          case Some(default) =>
            val chosen = Variable(param.name, tpe, mutable = false)
            val value = ifPresent(Expr.Read(read), inner(tpe))(found => if isOption(tpe) then some(found) else found)(default)
            Expr.Block(List(Statement.Define(chosen, value)), complete(others, Expr.Read(chosen) :: args))
          case None if isOption(tpe) => complete(others, Expr.Read(read) :: args)
          case None                  => ifPresent(Expr.Read(read), tpe)(found => complete(others, found :: args))(wrong)
    val reads = inputs.collect { case (_, _, Some((value, variable))) => Statement.Define(variable, value) }
    val body =
      if reads.isEmpty then complete(inputs, Nil)
      else
        val start = Statement.Define(input, call("_inputOf", Expr.Read(asked)))
        Expr.Block(start :: reads, Expr.If(call("_isWrong", Expr.Read(input)), wrong, complete(inputs, Nil)))
    Expr.Lambda(List(asked), body)

  // The description

  /** A function that makes an `_Operation` with what is known about a route. */
  private def described(handler: Handler, names: List[String], group: String): Expr =
    val operation = Variable("operation", Type.Data(typeOf("_Operation"), Nil), mutable = false)
    def describe(name: String, args: Expr*) = call(name, Expr.Read(operation) +: args*)
    def schema(tpe: Type) = callOf("_typeSchema", List(tpe))
    val none = Expr.Text("")
    val inputs = handler.params.zip(handler.inputs).flatMap { (param, tpe) =>
      val isNeeded = Expr.Bool(!param.hasDefault && !isOption(tpe))
      def input(kind: String, name: String) = Some(describe("_describeInput", Expr.Text(kind), Expr.Text(name), isNeeded, schema(inner(tpe))))
      sourceOf(param, tpe, names) match
        case Source.Request      => None
        case Source.Path(name)   => input("path", name)
        case Source.Query(name)  => input("query", name)
        case Source.Header(name) => input("header", name)
        case Source.Cookie(name) => input("cookie", name)
        case Source.Body         => Some(describe("_describeBody", Expr.Text("application/json"), isNeeded, schema(inner(tpe))))
        case Source.Bytes | Source.Parts => Some(describe("_describeBody", Expr.Text("application/octet-stream"), isNeeded, none))
        case Source.Values => Some(describe("_describeBody", Expr.Text("application/jsonl"), isNeeded, schema(elementOf(inner(tpe)))))
    }
    def answers(tpe: Type): List[Expr] =
      def one(status: Int, kind: String, schema: Expr) = List(describe("_describeAnswer", Expr.WholeNumber(status, Type.Int), Expr.Text(kind), schema))
      tpe.known match
        case Type.Unit                                          => one(204, "", none)
        case Type.String                                        => one(200, "text/plain", none)
        case tpe if tpe == Type.bytes                           => one(200, "application/octet-stream", none)
        case Type.Unknown                                       => List(describe("_describeOpen"))
        case tpe if isOwn(tpe, "Response")                      => List(describe("_describeOpen"))
        case tpe if isOwn(tpe, "HttpError")                     => Nil
        case Type.Data(DataType.Option, List(inner))            => answers(inner) :+ describe("_describeMissing")
        case Type.Data(DataType.Result, List(value, error))     => answers(value) ++ Option.when(isOwn(error, "Response"))(describe("_describeOpen"))
        case Type.Data(_, List(value)) if isOwn(tpe, "Created") => one(201, "application/json", schema(value))
        case tpe if isStream(tpe) =>
          val value = elementOf(tpe)
          if value == Type.bytes then one(200, "application/octet-stream", none)
          else if isOwn(value, "Event") then one(200, "text/event-stream", none)
          else one(200, "application/jsonl", schema(value))
        case other                                              => one(200, "application/json", schema(other))
    val start = Statement.Define(operation, call("_operation", Expr.Text(handler.name), Expr.Text(group)))
    Expr.Lambda(Nil, Expr.Block(List(start, Statement.Run(inOrder(inputs ++ answers(handler.result)))), Expr.Read(operation)))

  // Answers

  private def answer(value: Expr): Expr = value.tpe.known match
    case Type.Unit                               => Expr.Block(List(Statement.Run(value)), call("_noContent"))
    case Type.String                             => call("_textAnswer", value)
    case tpe if tpe == Type.bytes                => call("_bytesAnswer", value)
    case tpe if isOwn(tpe, "Response")           => value
    case tpe if isOwn(tpe, "HttpError")          => errorAnswer(value)
    case Type.Data(DataType.Option, List(inner)) => ifPresent(value, inner)(answer)(call("_nothingFound"))
    case Type.Data(DataType.Result, List(tpe, error)) =>
      val List(ok, err) = DataType.Result.cases: @unchecked
      val (found, wrong) = (Variable("found", tpe, mutable = false), Variable("error", error, mutable = false))
      Expr.Match(value, List(
        Branch(Pattern.Fits(ok, List(Pattern.Bind(found, Pattern.Anything))), None, answer(Expr.Read(found))),
        Branch(Pattern.Fits(err, List(Pattern.Bind(wrong, Pattern.Anything))), None, errorAnswer(Expr.Read(wrong)))
      ))
    case Type.Data(_, List(inner)) if isOwn(value.tpe, "Created") => callOf("_createdAnswer", List(inner), value)
    case tpe if isStream(tpe) =>
      val element = elementOf(tpe)
      if element == Type.bytes then call("_streamAnswer", value)
      else if isOwn(element, "Event") then call("_eventsAnswer", value)
      else callOf("_linesAnswer", List(element), value)
    case other                                                    => callOf("_jsonAnswer", List(other), value)

  /** `error` is a variable. */
  private def errorAnswer(error: Expr): Expr =
    if isOwn(error.tpe, "Response") then error
    else
      member(error, "toResponse").filter(_ => isOwn(error.tpe, "HttpError")).getOrElse {
        val message = member(error, "message").filter(_.tpe.known == Type.String)
        call("_errorAnswer", member(error, "status").get, message.getOrElse(Expr.Text("")))
      }

private[jez] object Routes:
  private[typed] val needsController = "a route needs a class that extends Controller, from 'jez.http'"
  private val path = List("jez", "http")
  private val nowhere = Span(0, 0)

  /** What a server needs for a route: whether the body comes in parts, a function that describes it, and the one from a `Request` to a `Response`. */
  private[typed] final case class Work(isStreamed: Boolean, describe: Expr, answer: Expr)

  /** A function that answers requests. `inputs` are the types of its parameters. */
  private[typed] final case class Handler(params: List[Parameter], inputs: List[Type], result: Type, default: Parameter => Option[Expr], call: List[Expr] => Expr, name: String = "")

  private[typed] object Handler:
    /** For a method, `receiver` is a variable. */
    def of(function: Signature, receiver: Option[Expr], isExact: Boolean, span: Span, owner: Option[List[Type]] = None): Handler =
      val outer = function.place match
        case Place.Local(outer) => outer.map(Type.Param(_))
        case _                  => Nil
      val typeArgs = outer ++ owner.orElse(receiver.map(value => Members.ownerArguments(value.tpe, function))).getOrElse(Nil)
      val types = function.typeParams.zip(typeArgs).toMap
      Handler(
        function.parameters,
        function.parameters.map(_.variable.tpe.replace(types)),
        function.result.replace(types),
        parameter => Option.when(parameter.hasDefault)(Expr.DefaultArgument(parameter, function, typeArgs)),
        args => Expr.Call(function, typeArgs, receiver, function.parameters.zip(args).map(Argument(_, _)), isExact)(span),
        function.name
      )

  private def typeOf(name: String): DataType = Library.standard.requirement(path, name)
  private def serverType: DataType = typeOf("Server")
  private[typed] def controller: Type = typeOf("Controller").self
  private[typed] def request: Type = typeOf("Request").self

  /** Whether it is a method of `Server` that takes routes. */
  private[typed] def isServer(function: Signature): Boolean =
    function.owner.exists(owner => isOwn(owner.self, "Server")) && Set("get", "post", "put", "patch", "delete", "route", "add")(function.name)

  private def isOwn(tpe: Type, name: String): Boolean = tpe.known match
    case data: Type.Data => data.definition.isLibrary && data.definition.name == name && data.definition.origin == path.mkString(".")
    case _               => false

  private def isStream(tpe: Type): Boolean = tpe.known match
    case data: Type.Data => data.definition.isLibrary && data.definition.name == "Stream" && data.definition.origin == "jez.stream"
    case _               => false
  private def elementOf(stream: Type): Type = stream.known match
    case Type.Data(_, List(element)) => element.known
    case other                       => other

  private def isRequest(tpe: Type): Boolean = isOwn(tpe, "Request")
  /** The code of a controller's hidden method, once its type parameters are known. */
  private[jez] def adding(data: Type.Data, controller: Expr, server: Expr, under: Expr): Either[SourceError, Expr] =
    val errors = Errors()
    val code = Routes(errors).adding(data, controller, server, under)
    errors.all.headOption.toLeft(code)

  private val addingMethod = "_addTo"

  private[typed] def isController(data: Type.Data): Boolean = (data :: Members.ancestors(data)).exists(isOwn(_, "Controller"))

  private def callOf(name: String, typeArgs: List[Type], args: Expr*): Expr =
    val function = Library.standard.function(path, name)
    Expr.Call(function, typeArgs, None, function.parameters.zip(args).map(Argument(_, _)), isExact = false)(nowhere)
  private def call(name: String, args: Expr*): Expr = callOf(name, Nil, args*)

  /** What an optional can hold, or the type itself. */
  private def inner(tpe: Type): Type = tpe.known match
    case Type.Data(DataType.Option, List(inner)) => inner.known
    case other                                   => other

  /** Whether a value has a text that can stand in an address. */
  private def isText(tpe: Type): Boolean = inner(tpe) match
    case Type.Unknown                                  => true
    case Type.String | Type.Char | Type.Bool           => true
    case data: Type.Data                               => data.isExact || JsonCode.hasOwnText(data) || JsonCode.hasOnlyNames(data.definition)
    case other                                         => other.isNumeric

  /** What a text has to be for a type that JSON writes without quotes. */
  private def expected(tpe: Type): String =
    if tpe == Type.Bool then "true or false"
    else if tpe.holdsWhole then "a whole number"
    else if tpe.isNumeric || tpe.isExact then "a number"
    else ""

  /** A field, or a method without parameters. */
  private def member(value: Expr, name: String): Option[Expr] = Members.dataOf(value.tpe).flatMap { data =>
    val record = Option.when(data.definition.isRecord)(data.definition.cases.head)
    val field = record.flatMap(one => one.parameters.indexWhere(_.name == name) match
      case -1    => None
      case index => Some(Expr.Field(value, one, index, one.fieldTypes(data.args)(index))))
    field.orElse(Members.method(data, name).map(_.signature).filter(one => one.parameters.isEmpty && one.ownTypeParams.isEmpty && !one.isPrivate).map { one =>
      Expr.Call(one, Members.ownerArguments(value.tpe, one), Some(value), Nil, isExact = false)(nowhere)
    })
  }

  private def routesOf(data: DataType): List[(Signature, Route)] =
    data.methods.values.flatMap(method => method.route.map(method -> _)).toList.sortBy(_._2.span.start)

  private def pathOf(data: DataType, route: Route): String = join(data.path.getOrElse(""), route.path)
  private def join(first: String, second: String): String = first.stripSuffix("/") + second

  /** The names in the braces of a path. */
  private def namesIn(path: String): List[String] =
    path.split('/').toList.filter(part => part.startsWith("{") && part.endsWith("}")).map(_.drop(1).dropRight(1).stripSuffix("*"))

  /** What is wrong with the path of a route. `_partsOf` in `server.jez` says the same about paths that only the running program knows. */
  private[typed] def problemIn(path: String): Option[String] =
    if !path.startsWith("/") then Some(s"the path '$path' has to start with '/'")
    else
      val parts = path.drop(1).split("/", -1).toList
      val names = namesIn(path)
      val ofParts = parts.zipWithIndex.flatMap { (part, index) =>
        if part.startsWith("{") && part.endsWith("}") then
          val name = part.drop(1).dropRight(1).stripSuffix("*")
          if name.isEmpty || name.exists("{}*".contains(_)) then Some(s"'$part' in the path '$path' needs a name")
          else if part.endsWith("*}") && index < parts.length - 1 then Some(s"'$part' can only be the last part of the path '$path'")
          else None
        else if part.exists("{}".contains(_)) then Some(s"'$part' in the path '$path' can only be a name in '{}' or a text, not both")
        else if part.exists("?#%".contains(_)) then Some(s"the path '$path' can't have '?', '#' or '%'")
        else None
      }
      ofParts.headOption.orElse(names.diff(names.distinct).headOption.map(name => s"the path '$path' has '$name' twice"))
