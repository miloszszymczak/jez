package jez.lower

import scala.collection.mutable

import jez.typed.{DataType, Type}

/** Finds out whether several threads can use a value at the same time. That
  * goes for everything whose content never changes. For a trait and a function
  * type, this looks at all that can be behind them: `behind` gives the types that
  * extend a trait, and `usesBehind` what the function values with a layout use.
  */
private final class Sharing(
    behind: Type.Data => Seq[Type],
    usesBehind: String => Seq[List[Use]],
    layoutOf: Type.Function => String,
    isObserved: Type.Data => Boolean
):

  /** Says why that isn't possible, or returns nothing if it is. */
  def problem(use: Use): Option[String] =
    val seen = mutable.Set.empty[(Type, Boolean)]

    /** The library itself never changes an array that one of its functions holds on to. */
    def find(tpe: Type, isInLibrary: Boolean): Option[String] =
      if !seen.add(tpe -> isInLibrary) then None
      else
        def first(types: Iterable[Type]): Option[String] = types.iterator.flatMap(find(_, isInLibrary)).nextOption()
        tpe match
          case function: Type.Function => usesBehind(layoutOf(function)).iterator.flatten.flatMap(use => find(use.tpe, use.isInLibrary)).nextOption()
          case Type.Data(definition, args) if isInLibrary && definition.isLibrary && !definition.isImported && definition.name.startsWith("_") => first(args)
          case Type.Data(DataType.Array, args) if isInLibrary => first(args)
          // The data of a `Shared` can only be reached with the lock, and the values of a `Channel` are checked where it is created.
          case Type.Data(definition, _) if definition.isShared || definition.isChannel => None
          case Type.Data(definition, _) if definition.isChangeable => Some(s"the content of ${tpe.show} can change")
          case data @ Type.Data(definition, _) if definition.isTrait => first(behind(data))
          case Type.Data(definition, args) if definition.isFuture => first(args)
          case data @ Type.Data(definition, args) if definition.isClass =>
            def fieldTypes = definition.fields.filter(_.isStored).flatMap(_.tpe).map(_.replace(definition.typeParams.zip(args).toMap))
            definition.fields.filter(_.isStored).collectFirst {
              case field if field.isWeak                            => s"'${field.name}' of ${tpe.show} is a weak reference"
              case field if field.mutable && !definition.isLibrary => s"'${field.name}' of ${tpe.show} can change"
              case field if field.mutable                           => s"${tpe.show} can change"
            }.orElse(Option.when(isObserved(data))(s"there are weak references to ${tpe.show}"))
              .orElse(if definition.isLibrary then fieldTypes.iterator.flatMap(find(_, true)).nextOption() else first(fieldTypes))
          // A Lazy holds a factory closure. Its captures need not have the
          // element type, even when every element is an immutable number.
          case Type.Data(DataType.Lazy, args) =>
            first(args).orElse(first(DataType.Lazy.cases.flatMap(_.fieldTypes(args))))
          // The compiler knows what the collections of the library hold.
          case Type.Data(definition, args) if definition.isLibrary && !definition.isImported => first(args)
          // Records of the library's packages can hold functions of the program.
          case Type.Data(definition, args) if definition.isLibrary =>
            first(args).orElse(definition.cases.iterator.flatMap(_.fieldTypes(args)).flatMap(find(_, true)).nextOption())
          case Type.Data(definition, args) =>
            val inBody = definition.fields.flatMap(_.tpe).map(_.replace(definition.typeParams.zip(args).toMap))
            first(definition.cases.flatMap(_.fieldTypes(args)) ++ inBody)
          case _ => None
    find(use.tpe, use.isInLibrary)
