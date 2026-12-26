---
title: Records and enums
description: Data that can't be changed, and taking it apart with match.
---

## Records

A record holds data. Its fields can't be changed and can be read from everywhere. Records are compared by their content.

```jez
record Point(x: Double, y: Double)

fn main(): Unit = {
  vl p = Point(1, 2)
  vl q = p.copy(x = 3)
  print(q)
  print(q.x)
  print(p == Point(1, 2))
}
```

```text title="Output"
Point(3.0, 2.0)
3.0
true
```

`copy` also reaches into records inside the record. Write the path to the field:

```jez
record Address(city: String, street: String)
record User(name: String, address: Address)

fn main(): Unit = {
  vl ann = User("Ann", Address("Gdynia", "Morska 1"))
  print(ann.copy(address.city = "Warsaw", name = "Anna"))
}
```

```text title="Output"
User(Anna, Address(Warsaw, Morska 1))
```

Every step of a path has to be a record, so it can't go through an optional field or a collection.

There is no `new`. A record that holds an array is still a record, but the content of that array can change.

The compiler can store small records in place, without giving them their own memory. See [Memory](/jez/language/memory/).

### Methods and operators

A record can have methods. It can also define arithmetic, comparison and indexing operators, but no new symbols. `-` without parameters is the minus sign in front of a value.

```jez
record Vec(x: Int, y: Int) {
  fn +(other: Vec): Vec = Vec(x + other.x, y + other.y)
  fn -(): Vec = Vec(-x, -y)
  fn [](i: Int): Int = if (i == 0) x else y
  fn isZero: Bool = x == 0 && y == 0
}

fn main(): Unit = {
  vl v = Vec(1, 2) + Vec(3, 4)
  print(v)
  print(-v)
  print(v[1])
  print(v.isZero)
}
```

```text title="Output"
Vec(4, 6)
Vec(-4, -6)
6
false
```

A method without parentheses, such as `isZero`, is also called without them. `!=` follows from `==`.

### Values in the body

A `vl` in the body is worked out once, when the record is created. It can use the fields and the values above it.

```jez
record Rect(width: Double, height: Double) {
  vl area = width * height
}

fn main(): Unit = {
  vl rect = Rect(3, 4)
  print(rect.area)
  print(rect.copy(width = 10).area)
  print(rect)
}
```

```text title="Output"
12.0
40.0
Rect(3.0, 4.0)
```

Such a value follows from the fields, so `==`, `print`, `copy` and files leave it out. It takes memory in every record. If it is cheap to work out or seldom needed, use a method instead: `fn area: Double = width * height`.

### Companions

An unnamed `object` inside a type holds functions that belong to the type and not to one value of it. A type can have one of them. It works in records, classes, traits and enums.

```jez
record Point(x: Double, y: Double) {
  object {
    fn origin(): Point = Point(0, 0)
  }
}

fn main(): Unit = print(Point.origin())
```

```text title="Output"
Point(0.0, 0.0)
```

## Enums

An enum is a type with a fixed set of cases. `match` tells them apart.

```jez
enum Shape {
  case Circle(r: Double)
  case Rect(w: Double, h: Double)
  case Empty
}

fn area(shape: Shape): Double = shape match {
  case Circle(r)  => 3.14 * r * r
  case Rect(w, h) => w * h
  case Empty      => 0
}

fn main(): Unit = {
  vl shape: Shape = Rect(3, 4)
  print(area(shape))
  print(area(Circle(1)))
  print(Shape.Empty)
}
```

```text title="Output"
12.0
3.14
Empty
```

Where the type is known, a case doesn't need the name of its enum. That is so in patterns, for arguments, and after a written type. Everywhere else, write `Shape.Rect(3, 4)`.

If no case has fields, `values` gives all of them in a `Vector`:

```jez
enum Color { case Red, Green, Blue }

fn main(): Unit = print(Color.values)
```

```text title="Output"
Vector(Red, Green, Blue)
```

Fields after the name of the enum are there for every case. Each case gives their values after `extends`:

```jez
enum Planet(mass: Double, moons: Int = 0) {
  case Venus extends Planet(4.87)
  case Earth extends Planet(5.97, 1)
  case Other(size: Double, moonCount: Int) extends Planet(size * 5.5, moons = moonCount)

  fn describe: String = "$mass with $moons moons"
}

fn main(): Unit = {
  print(Planet.Earth.mass)
  print(Planet.Venus.describe)
  print(Planet.Other(2, 12).describe)
}
```

```text title="Output"
5.97
4.87 with 0 moons
11.0 with 12 moons
```

jez works out a shared field each time you read it. `==`, `print`, patterns and files only know the fields of the case itself.

An enum can have methods and can contain itself:

```jez
enum Tree {
  case Leaf
  case Node(left: Tree, value: Int, right: Tree)

  fn sum: Int = this match {
    case Leaf              => 0
    case Node(l, value, r) => l.sum + value + r.sum
  }
}

fn main(): Unit = {
  vl small = Tree.Node(Leaf, 5, Leaf)
  print(Tree.Node(small, 8, Leaf).sum)
}
```

```text title="Output"
13
```

## Names in files

A field often has another name in a file than in the program. Annotations say so. Only jez defines them, and they stand before a record, an enum, a field or a case. ([Controllers](/jez/library/http/#controllers) have others, for classes and functions.) The program itself uses the names that you wrote.

```jez
@names(snakeCase)
record User(
  id: Int,
  fullName: String,
  @name("e-mail") @alias("mail") email: String+,
  @skip password: String = ""
)

fn main(): Unit = print(User(1, "Ann Lee", None))
```

```text title="Output"
User(1, Ann Lee, None, )
```

For this record, the columns of a CSV file are `id`, `full_name` and `e-mail` or `mail`.

| Annotation | Before | Meaning |
| --- | --- | --- |
| `@name("e-mail")` | A field or a case | Its name in files. Before a parameter of a [route](/jez/library/http/#parameters), its name in the request |
| `@names(snakeCase)` | A record or an enum | A rule for all names in it that have no `@name`, also for the fields of cases. `fullName` becomes `full_name` with `snakeCase`, `full-name` with `kebabCase`, `fullName` with `camelCase` and `FULL_NAME` with `upperCase`. |
| `@alias("mail")` | A field or a case | One more name to accept when reading. There can be several. |
| `@skip` | A field with a default value | Leaves the field out. After reading, it has its default value. |
| `@tag("kind")` | An enum | The key that tells the cases apart, instead of `type` |
| `@table("users")` | A record | Its table in a [database](/jez/library/sql/) |
| `@decimal(10, 2)` | A field with a `Decimal` | How many digits it has in [Avro](/jez/library/avro/#types), in all and behind the point |

Other annotations are for [routes](/jez/library/http/#controllers), [services](/jez/language/services/) and [tests](/jez/start/tests/).

[Avro](/jez/library/avro/) uses all of the ones above, [JSON](/jez/library/json/) all but the last one, and [`Dataset.readCsv`](/jez/library/datasets/#csv-files) those of fields and records.

Two fields can't have the same name:

```jez
record User(@name("mail") email: String, mail: String)

fn main(): Unit = ()
```

```text title="Compiler error"
test.jez:1:42: the fields 'email' and 'mail' both have the name 'mail'
record User(@name("mail") email: String, mail: String)
                                         ^
```

## Match

A pattern can be a number, a string, a character, a `Bool`, or a record or enum case taken apart. `|` joins patterns, `if` adds a condition and `_` fits everything.

```jez
fn describe(n: Int): String = n match {
  case 0          => "zero"
  case 1 | 2 | 3  => "a few"
  case x if x < 0 => "less than nothing"
  case _          => "many"
}

fn main(): Unit = for (n : Array(0, 2, -5, 100)) print(describe(n))
```

```text title="Output"
zero
a few
less than nothing
many
```

A missing case is an error:

```jez
enum Light { case Red, Yellow, Green }

fn canGo(light: Light): Bool = light match {
  case Red   => false
  case Green => true
}

fn main(): Unit = print(canGo(Green))
```

```text title="Compiler error"
test.jez:3:32: this 'match' has no case for Light.Yellow
fn canGo(light: Light): Bool = light match {
                               ^
```

A case that can never be reached is an error too.

A pattern can also take apart a `List`, a `Vector`, an `MtVector` or an `Array`. `rest*` stands for the remaining elements, and `_*` leaves them out:

```jez
fn describe(words: Vector[String]): String = words match {
  case Vector()               => "nothing"
  case Vector("help")         => "help"
  case Vector("add", name)    => "add $name"
  case Vector(first, others*) => "$first and ${others.size} more"
}

fn main(): Unit =
  for (line : List("", "add tea", "buy tea and milk")) print(describe(line.split(" ").filter(_.nonEmpty)))
```

```text title="Output"
nothing
add tea
buy and 3 more
```


A pattern also works after `vl`:

```jez
record Point(x: Int, y: Int)

fn main(): Unit = {
  vl Point(x, y) = Point(1, 2)
  print(x + y)
}
```

```text title="Output"
3
```
