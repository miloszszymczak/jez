---
title: JSON
description: Turning values into JSON and back, and working with any JSON.
---

`jez.json` turns records, enums, collections and other values into JSON, and reads them back.

```jez
import jez.json.*
import jez.time.*

enum Role { case Admin, Guest }

record User(id: Int, name: String, email: String+, joined: Date, roles: Vector[Role] = Vector())

fn main(): Unit = {
  vl ann = User(1, "Ann", None, Date(2026, 3, 5), Vector(Role.Admin))
  vl text = ann.toJson
  print(text)
  print(Json.read[User](text))
  print(Json.read[User]("{\"id\": 2, \"name\": \"Bob\", \"joined\": \"2026-01-01\"}"))
  print(Json.read[User]("{\"id\": 3, \"name\": 7}").mapErr(_.message))
}
```

```text title="Output"
{"id":1,"name":"Ann","joined":"2026-03-05","roles":["Admin"]}
Ok(User(1, Ann, None, 2026-03-05, Vector(Admin)))
Ok(User(2, Bob, None, 2026-01-01, Vector()))
Err(name: expected a text, found 7 (line 1, column 19))
```

The compiler makes the code for each type, so a record needs nothing special. Reading goes straight from the text into the record.

## Writing

`toJson` works on every type in the table below. `toJson(pretty = true)` uses several lines, with two spaces for each level. A field that is `None` is left out, and `toJson(nulls = true)` writes it as `null`.

```jez
import jez.json.*

record Item(name: String, price: Double, note: String+)

fn main(): Unit = {
  vl items = Vector(Item("Tea", 4.5, None))
  print(items.toJson(pretty = true))
  print(items.toJson(nulls = true))
  print(Map("a" -> 1, "b" -> 2).toJson)
}
```

```text title="Output"
[
  {
    "name": "Tea",
    "price": 4.5
  }
]
[{"name":"Tea","price":4.5,"note":null}]
{"a":1,"b":2}
```

| Type | In JSON |
| --- | --- |
| Numbers, `Bool` | A number, `true` or `false` |
| `String`, `Char` | A text |
| `Bytes` | A text in Base64 |
| [`Decimal`](/jez/library/decimal/) | A number with all of its digits: `0.10` |
| Types of `jez.time`, such as `Date` and `Duration` | A text, as `print` writes it: `"2026-03-05"`, `"PT1H30M"` |
| `Int+` | The value, or `null` |
| A record | An object |
| An enum whose cases have no fields | The name of the case, `"Red"` |
| Any other enum | An object with the name of the case in `type`: `{"type":"Circle","r":1.0}` |
| A tuple | A list |
| `Array`, `Vector`, `List`, `Set` and other collections | A list |
| `Map`, `MtMap`, `SortedMap`, `OrderedMap` | An object. The keys can be a `String`, a `Char`, a whole number, an enum whose cases have no fields, or a type of `jez.time`. |
| `Json` | What it stands for |

A `Range`, a `Dataset`, a `Counter`, a `BiMap` and an `MtPriorityQueue` can be written, but not read. Read a `Vector` or a `Map` first. JSON has no `NaN` and no infinite numbers, so writing one stops the program.

Other types are an error of the compiler, which says where the problem is:

```jez
import jez.json.*

class Engine(power: Int)
record Car(name: String, engine: Engine)

fn main(): Unit = print(Car("Polonez", Engine(80)).toJson)
```

```text title="Compiler error"
test.jez:6:25: Car can't be turned into JSON, because the field 'engine' of Car is an Engine, which is a class. Use a record for data
fn main(): Unit = print(Car("Polonez", Engine(80)).toJson)
                        ^
```

[Annotations](/jez/language/records-and-enums/#names-in-files) give fields and cases other names, leave fields out, and choose another key than `type`:

```jez
import jez.json.*

@tag("event")
enum Event {
  @name("user-added")
  case Added(@name("user-id") id: Int, @skip secret: String = "")
  case Removed(id: Int)
}

fn main(): Unit = {
  vl events = Vector(Event.Added(1, "x"), Event.Removed(2))
  print(events.toJson)
  print(Json.read[Vector[Event]](events.toJson))
}
```

```text title="Output"
[{"event":"user-added","user-id":1},{"event":"Removed","id":2}]
Ok(Vector(Added(1, ), Removed(2)))
```

## Reading

`Json.read[User](text)` gives a `Result` with the value or a `JsonError`. `Json.load[User](path)` does the same with a file.

- A missing field gets its default value, or `None` if it is optional. Any other missing field is an error.
- `null` is `None`. In a field with the type `String++`, `null` is `Some(None)` and a missing field is `None`.
- Unknown fields are ignored. `strict = true` makes them an error.
- The same key twice in an object is an error. With `lastWins = true`, the last value counts.
- Numbers are never rounded to a whole number or cut off. `300` is an error for a `Byte`, and `1.5` for an `Int`.

A `JsonError` has the first problem in `reason`, and where it is in `path`, `line` and `column`. `message` has all of them. Lines and columns count from 1, elements of a list from 0.

```jez
import jez.json.*

record Item(name: String, price: Double)
record Order(id: Int, items: Vector[Item])

fn main(): Unit = {
  vl text = "{\"id\": 1,\n\"items\": [{\"name\": \"Tea\", \"price\": \"4.5\"}]}"
  Json.read[Order](text) match {
    case Ok(order)  => print(order)
    case Err(error) => {
      print(error.message)
      print("${error.path}, line ${error.line}")
    }
  }
  print(Json.read[Order]("{\"id\": 1}").mapErr(_.message))
  print(Json.read[Item]("{\"name\":\"a\",\"price\":1,\"size\":2}", strict = true).mapErr(_.message))
}
```

```text title="Output"
items[0].price: expected a number, found "4.5" (line 2, column 36)
items[0].price, line 2
Err(the key 'items' is missing (line 1, column 9))
Err(size: the key 'size' isn't expected here (line 1, column 23))
```

### All mistakes at once

`Json.validate` reads like `Json.read`, but goes on after a mistake. It gives all of them, up to 100, for example to answer a wrong request. If the text is not JSON at all, it gives that one mistake.

```jez
import jez.json.*

record User(name: String, age: Int, email: String)

fn main(): Unit =
  Json.validate[User]("{\"name\": 5, \"age\": \"old\"}") match {
    case Ok(user)    => print(user)
    case Err(errors) => for (error : errors) print(error.message)
  }
```

```text title="Output"
name: expected a text, found 5 (line 1, column 10)
age: expected a whole number, found "old" (line 1, column 20)
the key 'email' is missing (line 1, column 25)
```

### Bytes

`Json.readBytes` and `Json.parseBytes` take `Bytes`, such as the body of a request, and check that they are text in UTF-8. `toJsonBytes` is the other direction. Both save the text in between.

```jez
import jez.json.*

fn main(): Unit = {
  vl bytes = Map("a" -> 1).toJsonBytes
  print(bytes)
  print(Json.readBytes[Map[String, Int]](bytes))
}
```

```text title="Output"
Vector(123, 34, 97, 34, 58, 49, 125)
Ok(Map(a -> 1))
```

A file with a value on each line becomes a `Dataset` with [`Dataset.readJsonl`](/jez/library/datasets/#json-files).

### Text from strangers

Reading never goes deeper than 128 levels of lists and objects. `JsonLimits` changes that, and can also limit the size of the text:

```jez
import jez.json.*

fn main(): Unit = {
  vl limits = JsonLimits(depth = 2, bytes = 20)
  print(Json.read[Vector[Int]]("[1,2,3,4,5,6,7,8,9,10]", limits = limits).mapErr(_.message))
  print(Json.parse("[[[]]]", limits = limits).mapErr(_.message))
}
```

```text title="Output"
Err(the text has 22 bytes, and 20 are allowed (line 1, column 1))
Err([0][0]: nested more than 2 deep (line 1, column 3))
```

## Any JSON

`Json.parse(text)` reads JSON without a type for it. The result is a `Json`, an enum:

| Case | What it holds |
| --- | --- |
| `Null` | `null` |
| `Bool(value)` | A `Bool` |
| `Whole(value)` | A whole number that fits in a `Long` |
| `Decimal(value)` | A `Double` |
| `Number(digits)` | A number that neither of them can hold exactly. `"$digits"` is its text, and `Json.number(text)` makes one or gives an error. |
| `Text(value)` | A `String` |
| `List(items)` | A `Vector[Json]` |
| `Object(fields)` | A `Vector[(String, Json)]`, in the order of the text |
| `Missing(path)` | Nothing. A key that isn't there gives this, as shown below. |

```jez
import jez.json.*

fn main(): Unit = Json.parse("[\"red\", 3, true]") match {
  case Ok(Json.List(items)) => for (item : items) item match {
    case Json.Text(text) => print("Text $text")
    case Json.Whole(n)   => print("Whole $n")
    case other           => print("Something else: $other")
  }
  case Ok(other)  => print("Not a list: $other")
  case Err(error) => print(error.message)
}
```

```text title="Output"
Text red
Whole 3
Something else: true
```

`print` writes a `Json` as JSON. `5.0` and `5e0` are decimals, and so is `-0`.

`==` compares two values as they are written in this enum: `Whole(1)` and `Decimal(1.0)` differ, and so do objects with their keys in another order. [Patches](#comparing-and-patching), `diff` and schemas compare what the values mean, so there both pairs are the same.

### Reaching in

Dots and brackets go to the values of keys and to elements:

```jez
import jez.json.*

fn main(): Result[Unit, JsonError] = {
  vl json = Json.parse("{\"user\": {\"name\": \"Ann\", \"unit-price\": 2}, \"tags\": [\"a\", \"b\"]}")?
  print(json.user.name)
  print(json.tags[1])
  print(json.user["unit-price"])
  print(json.user.name.as[String])
  print(json.user.address.city.as[String].mapErr(_.message))
  print(json.user.address.as[String+])
  Ok(())
}
```

```text title="Output"
"Ann"
"b"
2
Ok(Ann)
Err(user.address: this is missing)
Ok(None)
```

A place that isn't there gives `Json.Missing`, and so does every step after it. The program never stops because of that, and the error in the end names the first place that was missing. With an optional type, `as` gives `None` for it.

A key that is also the name of a method needs brackets: `json["set"]`. The methods are `as`, `each`, `where`, `find`, `set`, `update`, `remove`, `insert`, `append`, `merge`, `at`, `query`, `diff`, `patch`, `canonical`, `toJson`, `toJsonValue` and `toString`.

`each` stands for all elements of a list or all values of an object, `where` for those that a function wants, and `[1:3]` for a part of a list. `find` looks for a key at any depth.

```jez
import jez.json.*

record Item(name: String, price: Double)

fn main(): Unit = {
  vl order = Json("items" -> Vector(Item("Tea", 4.5), Item("Pot", 30)), "total" -> Json("price" -> 34.5))
  print(order.items.each.name.as[String])
  print(order.items.where((item: Item) => item.price > 10).name)
  print(order.items.where(_.name == Json.Text("Tea")).price)
  print(order.items[:1].name.toVector.size)
  print(order.items.each.price.as[Int].mapErr(_.message))
  print(order.find("price"))
}
```

```text title="Output"
Ok(Vector(Tea, Pot))
["Pot"]
[4.5]
1
Err(items[0].price: expected a whole number, found 4.5)
Vector(4.5, 30.0, 34.5)
```

Several places have the type `JsonPlaces`. `as` gives all of them in a `Vector`, or the first error. `toVector` gives those that are there.

### Making and changing

`Json("id" -> 1)` makes an object. The values can have different types.

A `Json` never changes. Its methods give a new one, and take the path to a place as `_.user.name`:

```jez
import jez.json.*

fn main(): Unit = {
  vl json = Json("user" -> Json("name" -> "Ann", "age" -> 30), "tags" -> List("a", "b"))
  print(json.set(_.user.address.city, "Gdynia").user)
  print(json.update(_.user.age, (age: Int) => age + 1).user)
  print(json.remove(_.user.age).user)
  print(json.insert(_.tags[0], "first").tags)
  print(json.append(_.tags, "last").tags)
  print(json.set(_.tags.each, "x").tags)
  print(json.merge(Json("user" -> Json("age" -> Json.Null), "new" -> true)))
}
```

```text title="Output"
{"name":"Ann","age":30,"address":{"city":"Gdynia"}}
{"name":"Ann","age":31}
{"name":"Ann"}
["first","a","b"]
["a","b","last"]
["x","x"]
{"user":{"name":"Ann"},"tags":["a","b"],"new":true}
```

| Method | What it does |
| --- | --- |
| `set(path, value)` | Puts a value there. Objects on the way that are missing are made. |
| `update(path, f)` | Changes what is there. `f` takes the type that its parameter says, or a `Json`. Nothing happens if the place is missing. |
| `remove(path)` | Takes out a key or an element. Nothing happens if it is missing. |
| `insert(path, value)` | Puts a value into a list, before the element with that index |
| `append(path, value)` | Adds a value to the end of a list, which is made if it is missing |
| `merge(other)` | Puts the keys of another object into this one, also in objects inside it. `null` takes a key out. This is JSON Merge Patch, for `PATCH` requests. |

With an `mt`, an assignment is a shorter way to write `set`:

```jez
import jez.json.*

fn main(): Unit = {
  mt json = Json("user" -> Json("name" -> "Ann"), "tags" -> List("a", "b"))
  json.user.age = 31
  json.tags[0] = "first"
  print(json)
}
```

```text title="Output"
{"user":{"name":"Ann","age":31},"tags":["first","b"]}
```

If nothing else uses the old value, all these change it in place, so a change in a large `Json` takes no longer than in a small one.

A change that makes no sense stops the program, like an index that is too large:

```jez
import jez.json.*

fn main(): Unit = print(Json("id" -> 1).set(_.id.name, "x"))
```

```text title="The program stops"
test.jez:3:25: 'id' is a number, so it has no key 'name'
```

### From a Json to a record

`json.as[User]` turns a `Json` into another type, and `user.toJsonValue` goes the other way. A `Json` can also be a field of a record, for a part that has no fixed form:

```jez
import jez.json.*

record Message(kind: String, body: Json)
record Move(x: Int, y: Int)

fn main(): Unit = {
  Json.read[Message]("{\"kind\": \"move\", \"body\": {\"x\": 1, \"y\": 2}}") match {
    case Ok(message) => {
      print(message.body)
      print(message.body.as[Move])
      print(message.body.as[Vector[Int]].mapErr(_.message))
    }
    case Err(error) => print(error.message)
  }
  print(Move(3, 4).toJsonValue == Json.Object(Vector("x" -> Json.Whole(3), "y" -> Json.Whole(4))))
}
```

```text title="Output"
{"x":1,"y":2}
Ok(Move(1, 2))
Err(expected a list, found an object)
true
```

## Schemas

A schema says what a JSON has to look like. `JsonSchema` checks a `Json` against one that is written in [JSON Schema](https://json-schema.org), draft 2020-12, and `validate` gives everything that doesn't fit:

```jez
import jez.json.*

fn main(): Result[Unit, JsonError] = {
  vl schema = JsonSchema.parse("""{
    "type": "object",
    "properties": {
      "name": {"type": "string", "minLength": 2},
      "tags": {"type": "array", "items": {"enum": ["new", "sale"]}}
    },
    "required": ["name", "price"]
  }""")?
  vl json = Json("name" -> "T", "tags" -> List("new", "old"))
  for (error : schema.validate(json)) print(error.message)
  print(schema.isValid(Json("name" -> "Tea", "price" -> 4.5)))
  Ok(())
}
```

```text title="Output"
price: this is missing
name: 1 character is too few, at least 2 are needed
tags[1]: expected "new" or "sale", found "old"
true
```

`isValid` only answers yes or no, and is faster. Make a schema once and use it as often as you like, also in several Futures.

`Json.schemaOf` makes the schema of a type, for example for the description of a service:

```jez
import jez.json.*

enum Size { case Small, Large }
record Item(name: String, size: Size, note: String+, count: Byte = 1)

fn main(): Unit = print(Json.schemaOf[Item])
```

```text title="Output"
{"$schema":"https://json-schema.org/draft/2020-12/schema","type":"object","properties":{"name":{"type":"string"},"size":{"$ref":"#/$defs/Size"},"note":{"type":["string","null"]},"count":{"type":"integer","minimum":0,"maximum":255}},"required":["name","size"],"$defs":{"Size":{"enum":["Small","Large"]}}}
```

- `format` is only checked with `JsonSchema.parse(text, formats = true)`. That covers `date`, `time`, `date-time`, `duration`, `email`, `hostname`, `ipv4`, `ipv6`, `uri`, `iri`, both `-reference` forms, `uri-template`, `uuid`, `json-pointer`, `relative-json-pointer` and `regex`. `idn-hostname` is never checked, nor is what is encoded in a name with `xn--`.
- Nothing is loaded from the network. Other schemas that `$ref` names are given by their address: `JsonSchema.parse(text, schemas = Map("https://example.com/item" -> item))`.
- Patterns take time in proportion to the text, whatever they look like. In return, they can't look ahead or back, and have no references to groups.
- Other drafts give an error.

## Places as text

`at` takes a [JSON Pointer](https://www.rfc-editor.org/rfc/rfc6901), and `query` a [JSONPath](https://www.rfc-editor.org/rfc/rfc9535). They are for places that only come while the program runs, for example from a setting. In a program, [dots and brackets](#reaching-in) are simpler.

```jez
import jez.json.*

fn main(): Result[Unit, JsonError] = {
  vl json = Json.parse("""{"items": [{"name": "Tea", "price": 4.5}, {"name": "Pot", "price": 30}]}""")?
  print(json.at("/items/1/name"))
  print(json.at("/items/7/name").as[String+])
  print(json.query("\$.items[?@.price > 10].name"))
  print(json.query("\$..price"))
  print(json.query("\$.items[").mapErr(_.message))
  vl names = JsonQuery.parse("\$.items[*].name")?
  for ((place, name) : names.placesIn(json)) print("$place: $name")
  Ok(())
}
```

```text title="Output"
"Pot"
Ok(None)
Ok(Vector("Pot"))
Ok(Vector(4.5, 30))
Err(expected a name in quotes, an index, ':', '*' or '?', found the end (line 1, column 9))
$['items'][0]['name']: "Tea"
$['items'][1]['name']: "Pot"
```

`JsonQuery.parse` reads a query once for many values. `valuesIn` gives the values, `placesIn` also where each one is.

## Comparing and patching

`a.diff(b)` gives the changes from one value to another as a [JSON Patch](https://www.rfc-editor.org/rfc/rfc6902), and `patch` applies one. If one of the changes doesn't work, none of them happens:

```jez
import jez.json.*

fn main(): Result[Unit, JsonError] = {
  vl old = Json("name" -> "Tea", "price" -> 4.5, "tags" -> List("new", "hot"))
  vl changes = old.diff(Json("name" -> "Tea", "price" -> 5, "tags" -> List("hot")))
  print(changes)
  print(old.patch(changes)?)
  print(old.patch(Json.parse("""[{"op": "remove", "path": "/size"}]""")?).mapErr(_.message))
  Ok(())
}
```

```text title="Output"
[{"op":"replace","path":"/price","value":5},{"op":"remove","path":"/tags/0"}]
{"name":"Tea","price":5,"tags":["hot"]}
Err([0]: '/size' is missing)
```

`merge` is the simpler [JSON Merge Patch](https://www.rfc-editor.org/rfc/rfc7386). New keys come last, so the result of a patch can have its keys in another order.

`canonical` writes a value in the only form that [RFC 8785](https://www.rfc-editor.org/rfc/rfc8785) allows, with sorted keys and without spaces. Two values that mean the same give the same text, which can be signed or hashed. Its numbers are those of JavaScript, so a whole number above 2<sup>53</sup> loses digits.

## Piece by piece

`JsonReader` goes through a text or a file without keeping all of it. `each` gives the values at a path to a function, one after another:

```jez
import jez.json.*

record Order(id: Int, price: Double)

fn main(): Result[Unit, Error] = {
  vl writer = JsonWriter.file("orders.json")?
  writer.beginObject()
  writer.field("shop", "Tea & Co")
  writer.key("orders")
  writer.beginList()
  for (i : 1 to 3) writer.value(Order(i, i.toDouble * 1.5))
  writer.end()
  writer.end()
  writer.close()?

  JsonReader.file("orders.json")?.each[Order](_.orders.each, order => print(order))?
  Ok(())
}
```

```text title="Output"
Order(1, 1.5)
Order(2, 3.0)
Order(3, 4.5)
```

`JsonWriter` is the other direction. The file only gets its name with `close`, which also returns the first error, so nobody sees half a file. `JsonWriter.inMemory()` keeps the text for `writer.text`, and `JsonWriter.to` gives it to a function in pieces. `JsonReader.from` takes a function that returns the next `Bytes`, and empty ones at the end.

For full control, `next` gives one part after another. `read` takes a whole value instead, and `skip` leaves one out:

```jez
import jez.json.*

fn main(): Result[Unit, JsonError] = {
  vl reader = JsonReader.of("""{"skipped": [1, 2], "point": [3, 4], "last": true}""")
  reader.next()?
  while (reader.hasNext) reader.next()? match {
    case Some(JsonPart.Key("point")) => print(reader.read[Vector[Int]]()?)
    case Some(JsonPart.Key(name)) => {
      print("without $name")
      reader.skip()?
    }
    case _ => ()
  }
  Ok(())
}
```

```text title="Output"
without skipped
Vector(3, 4)
without last
```

`skip` only looks at brackets and quotes, so a mistake in what it leaves out stays unnoticed.

## All functions

The API has everything about [`jez.json`](/jez/api/jez.json/).
