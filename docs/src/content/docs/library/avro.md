---
title: Avro
description: Schemas from records, files that Java and other programs read, changed schemas, and single messages.
---

The package `avro` reads and writes Apache Avro, a compact format that always goes with a schema. The compiler makes the schema from a type, so there is nothing to generate and nothing to keep in step. All types that work with [JSON](/jez/library/json/) work here too, with the same annotations, apart from the few cases [below](#types).

It is a [package of its own](/jez/start/packages/#native-packages), which doesn't come with the compiler. It isn't in the index yet. Until then, take it from the folder `packages/avro` of [jez's repository](https://github.com/jez-lang/jez):

```hocon
dependencies {
  avro { folder = "../jez/packages/avro" }
}
```

```jez
import avro.*
import jez.time.Date

record Sale(product: String, @decimal(10, 2) price: Decimal, day: Date, note: String+ = None)

fn run(): Result[Unit, Error] = {
  vl sales = Vector(
    Sale("Tea", Decimal("4.50"), Date(2026, 12, 24)),
    Sale("Coffee", Decimal("7.25"), Date(2026, 12, 25), Some("gift"))
  ).toDataset
  sales.writeAvro("sales.avro")?
  print(Dataset.readAvro[Sale]("sales.avro")?.filter(price > Decimal("5")))
  print(Avro.schemaIn("sales.avro")?)
  Ok(())
}

fn main(): Unit = run() match {
  case Ok(_) => ()
  case Err(error) => print(error.message)
}
```

```text title="Output"
Dataset(Sale(Coffee, 7.25, 2026-12-25, Some(gift)))
{"type":"record","name":"Sale","fields":[{"name":"product","type":"string"},{"name":"price","type":{"type":"bytes","logicalType":"decimal","precision":10,"scale":2}},{"name":"day","type":{"type":"int","logicalType":"date"}},{"name":"note","type":["null","string"],"default":null}]}
```

## Files

| Function | What it does |
| --- | --- |
| `Dataset.readAvro[T](path)` | Reads a file, or all that fit a path with `*` |
| `Dataset.readAvro[T](path, inChunks = true)` | Gives a `ChunkedDataset`, for files [larger than memory](/jez/library/datasets/#files-that-dont-fit-in-memory) |
| `sales.writeAvro(path)` | Writes a file, also from a `ChunkedDataset` |
| `Avro.schemaIn(path)` | The schema in a file |

All of them give a `Result`. Both directions use all processor cores.

`writeAvro` compresses with `AvroCodec.Deflate`. The others are `codec = AvroCodec.Snappy` and `codec = AvroCodec.Plain`. `readAvro` finds out by itself, and also reads files with zstandard. It can't read bzip2 and xz.

A tuple becomes a record with the names of its columns, so `sales.map((product, price as cost))` can be written too, as long as it has no `Decimal`. If you don't know the type of the rows, use `Dataset.readAvro[Json]`.

## Changed schemas

A file has the schema that it was written with. If the type has changed since then, `readAvro` still reads the file, by the rules of Avro:

- A new field needs a default value, or has to be optional.
- A field that is gone is ignored.
- A field with a new name needs `@alias` with the old one.
- An `Int` can become a `Long`, a `Float` or a `Double`, and a `T` can become a `T+`.

```jez
import avro.*

record OldUser(id: Int, name: String, age: Int)
record User(id: Long, @alias("name") nick: String, language: String = "en")

fn main(): Unit = {
  vl bytes = OldUser(1, "Ann", 30).toAvro
  print(bytes.toHex)
  print(Avro.read[User](bytes, writer = Some(Avro.schemaOf[OldUser])))
  print(Avro.schemaOf[User].canRead(Avro.schemaOf[OldUser]))
  print(Avro.schemaOf[OldUser].canRead(Avro.schemaOf[User]).isOk)
}
```

```text title="Output"
0206416e6e3c
Ok(User(1, Ann, en))
Ok(())
false
```

`canRead` tells whether one schema can read everything that was written with another. That is good for a test: keep the schemas of older versions in files, and check that the type can still read them.

## Single values

`value.toAvro` gives the bytes of a value, without the schema. Whoever reads them has to know it. `Avro.read[T](bytes)` takes the schema of `T`, or another one with `writer`.

`value.toAvroMessage` puts a fingerprint of the schema in front, 10 bytes in all. With `Avro.readMessage[T](bytes, schemas)`, a program can then read messages from different versions:

```jez
import avro.*

record OldUser(id: Int, name: String)
record User(id: Long, name: String, language: String = "en")

fn main(): Unit = {
  vl known = Vector(Avro.schemaOf[OldUser])
  print(Avro.readMessage[User](OldUser(1, "Ann").toAvroMessage, known))
  print(Avro.readMessage[User](User(2L, "Bob", "de").toAvroMessage, known))
  print(Avro.readMessage[User](OldUser(1, "Ann").toAvroMessage).mapErr(_.message))
}
```

```text title="Output"
Ok(User(1, Ann, en))
Ok(User(2, Bob, de))
Err(the message was written with an unknown schema, whose fingerprint is -4581645172559089791)
```

`Avro.messageFingerprint(bytes)` gives the fingerprint of a message.

## Types

| jez | Avro |
| --- | --- |
| `Byte`, `SByte`, `Short`, `UShort`, `Int` | `int` |
| `UInt` | `long` |
| `Half` | `float` |
| `ULong` | Not possible, because `long` ends earlier. Use `Long` or `Decimal` |
| `Long`, `Float`, `Double`, `Bool`, `String`, `Bytes` | The same |
| `Decimal` with `@decimal(10, 2)` | `bytes` with `decimal` |
| `Date` | `int` with `date` |
| `Time` | `long` with `time-micros` |
| `Instant` | `long` with `timestamp-micros` |
| `DateTime` | `long` with `local-timestamp-micros` |
| `T+` | A union with `null` |
| `Vector`, `Set` and other collections | `array` |
| `Map` | `map`, with the keys as texts |
| Record, tuple | `record` |
| Enum without fields | `enum` |
| Enum with fields | A union with a `record` for each case |
| `Char`, `Duration`, `Period` and other types of `jez.time` | `string` |

- A `Decimal` needs the annotation `@decimal(10, 2)` before its field: how many digits there are in all, at most 38, and how many of them behind the point. A number with more digits isn't rounded, but is a mistake when writing. A list or a map of `Decimal` takes the annotation too.
- Times have microseconds. Smaller parts of a second are cut off.
- Names can only have letters from A to Z, digits and `_`. `@name` gives a field another name.
- An optional can't hold another optional directly, and a type can't have a field of type `Json`.

The compiler checks the last three rules, and names the field.

## Schemas

| Expression | What it gives |
| --- | --- |
| `Avro.schemaOf[T]` | The `AvroSchema` of a type. It prints as JSON. |
| `AvroSchema.parse(text)` | A `Result` with a schema from its JSON |
| `schema.canonical` | The form in which equal schemas are the same text |
| `schema.fingerprint` | A `Long` that stands for the schema |
| `Avro.fromJson(json, schema)` | A `Result` with the bytes of a `Json` |
| `Avro.toJson(bytes, schema)` | A `Result` with a `Json` |

With `schema = Some(…)`, `writeAvro` takes a schema that isn't the one of the rows, for example one that another team has decided on. A row that doesn't fit makes the result an `Err`.

```jez
import avro.*
import jez.json.Json

fn run(): Result[Unit, Error] = {
  vl schema = AvroSchema.parse("""
    {"type": "record", "name": "Point", "fields": [
      {"name": "x", "type": "int"},
      {"name": "label", "type": ["null", "string"], "default": null}
    ]}
    """)?
  vl point = Json.parse("{\"x\": 5, \"label\": \"start\"}")?
  vl bytes = Avro.fromJson(point, schema)?
  print(bytes.toHex)
  print(Avro.toJson(bytes, schema)?)
  Ok(())
}

fn main(): Unit = run() match {
  case Ok(_) => ()
  case Err(error) => print(error.message)
}
```

```text title="Output"
0a020a7374617274
{"x":5,"label":"start"}
```
