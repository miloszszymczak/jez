package jez.core

import scala.collection.mutable

/** Replaces the call of a function that only reads a part of its arguments with that part.
  *
  * Such functions come from lambdas like `_.name`. A call has to give its caller
  * a reference of its own. Without the call, the reference that is already there
  * is often enough, so nothing has to be counted. That matters most if several
  * threads read the same data, because they can only change its count in turns.
  *
  * The same goes for a function that only puts its arguments into new data, such
  * as `node(left, key, right)`. `Reuse` can then see where the data is made.
  */
object Inlining:

  def inline(program: Program): Program =
    val paths = program.functions.filter(function => isPath(function.body)).map(function => function.name -> function).toMap
    val makers = program.functions.filter(isMaker).map(function => function.name -> function).toMap
    val finished = mutable.Map.empty[String, Option[Function]]
    var names = 0

    def change(expr: Expr): Expr = expr.mapParts(change) match
      case call @ Expr.Call(name, args) if makers.contains(name) => makerFor(name).fold(call)(filledIn(_, args))
      case call @ Expr.Call(name, args) =>
        paths.get(name).filter(_.params.zip(args).forall((param, arg) => isSimple(arg) || !program.isCounted(param.tpe))).fold(call) { function =>
          // A later argument can reassign an earlier local. Take its value before
          // those effects, keeping the direct path for calls with simple arguments.
          val lastEffect = args.lastIndexWhere(arg => !isSimple(arg))
          val (values, before) = args.zipWithIndex.map {
            case (arg, index) if isSimple(arg) && (index > lastEffect || !arg.isInstanceOf[Expr.Local]) => (arg, None)
            case (arg, _) =>
              names += 1
              val local = s".part.$names"
              (Expr.Local(local), Some(local -> arg))
          }.unzip
          val known = function.params.map(_.name).zip(values).toMap
          def filled(part: Expr): Expr = part match
            case Expr.Local(param) => known(param)
            case other             => other.mapParts(filled)
          before.flatten.foldRight(filled(function.body)) { case ((local, value), body) => Expr.Let(local, value, body) }
        }
      case other => other

    /** The function without calls of others like it, unless it leads to itself or got too long. */
    def makerFor(name: String): Option[Function] = finished.getOrElse(name, {
      finished(name) = None
      val found = makers.get(name).map(function => function.copy(body = change(function.body))).filter(function => count(function.body) <= mostParts)
      finished(name) = found
      found
    })

    def newName(): String =
      names += 1
      s".part.$names"

    /** Each copy has names of its own. */
    def filledIn(function: Function, args: List[Expr]): Expr =
      def filled(part: Expr, known: Map[String, String]): Expr = part match
        case Expr.Local(name) => Expr.Local(known(name))
        case Expr.Let(name, value, body) =>
          val local = newName()
          Expr.Let(local, filled(value, known), filled(body, known.updated(name, local)))
        case other => other.mapParts(filled(_, known))
      val locals = function.params.map(_ => newName())
      val body = filled(function.body, function.params.map(_.name).zip(locals).toMap)
      locals.zip(args).foldRight(body) { case ((local, value), body) => Expr.Let(local, value, body) }

    if paths.isEmpty && makers.isEmpty then program else program.copy(functions = program.functions.map(function => function.copy(body = change(function.body))))

  /** Data like this takes about as much code as a call. */
  private val mostParts = 40

  private def count(expr: Expr): Int = 1 + expr.parts.map(count).sum

  private def isMaker(function: Function): Boolean =
    def makes(expr: Expr): Boolean = expr match
      case Expr.Make(_, _, fields) => fields.forall(makes)
      case Expr.Call(_, args)      => args.forall(makes)
      case other                   => isSimple(other)
    function.body.isInstanceOf[Expr.Make] && makes(function.body) && count(function.body) <= mostParts

  private def isPath(body: Expr): Boolean = body match
    case Expr.Element(place, index)  => isPlace(place) && isSimple(index)
    case Expr.Field(place, _, _)     => isPlace(place)
    case _                           => false

  private def isPlace(expr: Expr): Boolean = expr match
    case Expr.Local(_)           => true
    case Expr.Field(place, _, _) => isPlace(place)
    case _                       => false

  private def isSimple(expr: Expr): Boolean = expr match
    case Expr.Local(_) | Expr.Int32Const(_) | Expr.IntConst(_) | Expr.BoolConst(_) => true
    case _                                                                         => false
