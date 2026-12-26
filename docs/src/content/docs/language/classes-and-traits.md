---
title: Classes and traits
description: Objects that can change, and what types can have in common.
---

## Classes

Use a class for something that changes, or that has an identity. An object of a class is shared, not copied.

```jez
class Counter(vl start: Int, step: Int = 1) {
  mt count = start

  fn next(): Int = {
    count += step
    count
  }
}

fn main(): Unit = {
  vl counter = Counter(10, step = 5)
  vl same = counter
  counter.next()
  same.next()
  print("${counter.start} ${counter.count}")
}
```

```text title="Output"
10 20
```

Everything is public unless it is marked `private`. Class parameters are the exception: they can be read from outside only with `vl` or `mt` in front. Here, `counter.step` would be an error.

Code directly in the class body runs when an object is created. `this` is the object itself.

### Comparing and printing objects

`==` is true only for the same object, unless the class defines its own `==`. `print` shows the name of the class and a hash of the object's memory address, so that you can tell objects apart.

```jez
class Room(vl name: String)

fn main(): Unit = {
  vl room = Room("Kitchen")
  print(room == room)
  print(room == Room("Kitchen"))
  print(room)
}
```

```text title="Output"
true
false
Room@13ac7ab8
```

### Indexing

`[]` and `[]=` define reading and changing by index.

```jez
class Grid(width: Int, height: Int) {
  private vl cells = Array.fill(width * height, 0)

  fn [](i: Int): Int = cells[i]
  fn []=(i: Int, value: Int): Unit = cells[i] = value
}

fn main(): Unit = {
  vl grid = Grid(2, 2)
  grid[3] = 7
  print(grid[3])
}
```

```text title="Output"
7
```

## Traits

A trait says what a type can do. Classes, records and enums can extend several traits, separated by commas. A class can't extend another class.

```jez
trait Named {
  fn name: String
}

trait Greeter extends Named {
  fn greet(): Unit = print("Hi, I'm $name")
}

record Person(name: String) extends Greeter

class Robot(vl id: Int) extends Greeter {
  fn name: String = "robot $id"
  override fn greet(): Unit = {
    super.greet()
    print("Beep")
  }
}

fn main(): Unit = {
  vl all: Array[Greeter] = Array(Person("Ann"), Robot(7))
  for (one : all) one.greet()
}
```

```text title="Output"
Hi, I'm Ann
Hi, I'm robot 7
Beep
```

- A trait can have finished methods, but no stored fields.
- Replacing a finished method needs `override`.
- The defaults of a method's parameters stand in the trait. They also count when the method is called on a type that replaces it.
- A field can fill in a method without parentheses, as `name` does in `Person`.
- `super.greet()` calls the method that was replaced. `super` always means the traits that the type itself extends.

If two traits bring the same finished method, the type has to write its own. `super[Name]` chooses one of them:

```jez
trait Polite { fn greet(): Unit = print("Good day") }
trait Loud { fn greet(): Unit = print("HEY") }

class Host extends Polite, Loud {
  override fn greet(): Unit = {
    super[Loud].greet()
    super[Polite].greet()
  }
}

fn main(): Unit = Host().greet()
```

```text title="Output"
HEY
Good day
```

### Comparing values of a trait

Two values with the type of a trait are equal if the same type is behind both and says so. A trait can define its own `==`, which then counts for everything that extends it:

```jez
trait Shape {
  fn area: Double
  fn ==(other: Shape): Bool = area == other.area
}
record Square(side: Double) extends Shape { fn area: Double = side * side }
record Rect(width: Double, height: Double) extends Shape { fn area: Double = width * height }

fn main(): Unit = {
  vl square: Shape = Square(2)
  print(square == Rect(1, 4))
  print(Square(3) == Square(-3))
}
```

```text title="Output"
true
true
```

A type can replace it with `override fn ==(other: Shape)`.

### Finding the type behind a trait

`case c: Circle` fits if the value is a `Circle`. It needs a `case _`, because other types can extend the trait.

```jez
trait Shape { fn area: Double }
record Circle(r: Double) extends Shape { fn area: Double = 3.14 * r * r }
record Square(side: Double) extends Shape { fn area: Double = side * side }

fn describe(shape: Shape): String = shape match {
  case c: Circle => "a circle with the radius ${c.r}"
  case _         => "something with the area ${shape.area}"
}

fn main(): Unit = {
  print(describe(Circle(1)))
  print(describe(Square(2)))
}
```

```text title="Output"
a circle with the radius 1.0
something with the area 4.0
```

## Single objects

An `object` with a name exists once. It holds values, functions and types that belong together, and it can extend traits.

```jez
object Config {
  vl port = 8000 + offset
  private vl offset = 80

  record Limits(size: Int, seconds: Int)

  vl limits = Limits(1024, 30)
  fn url(path: String): String = "http://localhost:$port/$path"
}

fn main(): Unit = {
  print(Config.port)
  print(Config.url("tea"))
  print(Config.limits == Config.Limits(1024, 30))
}
```

```text title="Output"
8080
http://localhost:8080/tea
true
```

An object can't change, so it has no `mt`. What changes goes into a [`Shared`](/jez/library/concurrency/), which also several threads can use. Its values follow the [rules for values outside functions](/jez/language/files-and-packages/#values-outside-functions).

The `object` without a name inside a type can have values and types too, as in `Point.origin`.

## Extensions

An extension adds methods to a type that already exists, also to one of the library. Inside it, the value has the name that stands in front of its type, and there is no `this`.

```jez
extension (s: String) {
  fn shout(times: Int = 1): String = s + "!" * times
  fn *(n: Int): String = (for (i : 0 until n) yield s).join("")
}

extension [T](xs: List[T]) {
  fn second: T+ = if (xs.size > 1) Some(xs[1]) else None
}

fn main(): Unit = {
  print("hey".shout(3))
  print(List(4, 5, 6).second)
}
```

```text title="Output"
hey!!!
Some(5)
```

- The type can be any type, such as `Int`, `Int => Int`, `(Int, Int)` or a trait. An extension of `List[Int]` is only for lists of `Int`, and one of `[T: Ordered](x: T)` is for every type with an order.
- An extension sees a type from outside, so it can't use what is private.
- It can't replace what a type already has. If two extensions fit, the one for the more exact type counts.
- Other files import the methods by their names, as in [`import text.shout`](/jez/language/files-and-packages/#imports).

### Adding a trait

An extension can also add a trait to a record, an enum or a class:

```jez
record Version(major: Int, minor: Int)

extension (v: Version) extends Ordered[Version] {
  fn compare(other: Version): Int =
    if (v.major != other.major) v.major - other.major else v.minor - other.minor
}

fn main(): Unit = print(List(Version(2, 0), Version(1, 5)).sorted)
```

```text title="Output"
List(Version(1, 5), Version(2, 0))
```

It has to be in the file that defines the type or the trait. So the type has the trait in the whole program, and nobody has to import that.

The same works for types of the library, in the file that defines the trait. A requirement such as `[T: Show]` gives the trait only to types that fit it:

```jez
trait Show {
  fn show: String
  fn loud: String = show + "!"
}

extension (n: Int) extends Show { fn show: String = "number $n" }
extension (s: String) extends Show { fn show: String = "text $s" }
extension [T: Show](xs: List[T]) extends Show {
  fn show: String = xs.map(_.show).join(", ")
}

fn main(): Unit = {
  print(5.loud)
  vl all: List[Show] = List(1, "a", List(2, 3))
  for (one : all) print(one.show)
}
```

```text title="Output"
number 5!
number 1
text a
number 2, number 3
```

- With `[T: Ordered](b: Box[T]) extends Ordered[Box[T]]`, boxes have an order if their values have one.
- Only one extension can give a trait to a type. Two for `List[T]` and `List[Int]` are an error.
- A file that uses such a method of a library's type has to know the trait, for example with `import text.Show`.
- A type of the library can't get a trait of the library.
