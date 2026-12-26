---
title: HOCON
description: Reading configuration files with includes, references and variables of the system, and changing them.
---

`jez.hocon` reads HOCON, the format of `application.conf` files, into records and other values, and writes it. Every JSON text is also HOCON. All types that work with [JSON](/jez/library/json/) work here too, with the same annotations.

```jez
import jez.hocon.*
import jez.time.Duration

record Server(host: String, port: Int = 80, timeout: Duration)
record Config(name: String, upload: Long, main: Server, spare: Server)

fn main(): Unit = {
  // In a text of jez, a '$' needs a '\'. In a file, it doesn't.
  vl text = """
    # The shop
    name = shop
    upload = 5 MB
    main {
      host = \${name}".example"
      timeout = 10s
    }
    main.port = 8080
    spare = \${main} { host = spare.example }
    """
  print(Hocon.read[Config](text))
  print(Hocon.read[Config]("name = shop\nupload = many").mapErr(_.message))
}
```

```text title="Output"
Ok(Config(shop, 5000000, Server(shop.example, 8080, PT10S), Server(spare.example, 8080, PT10S)))
Err(upload: expected a whole number, found "many" (line 2, column 10))
```

## Reading

| Function | What it gives |
| --- | --- |
| `Hocon.load[T](path)` | A `Result` with a value of the type, from a file and those that it includes |
| `Hocon.read[T](text)` | The same from a text |
| `Hocon.validate[T](text)` | The same, but with [all mistakes](/jez/library/json/#all-mistakes-at-once) and not only the first one |
| `Hocon.parse(text)` | A `Result` with a `Json`, for [reaching in](/jez/library/json/#reaching-in) and all its other functions |

`Hocon.load[Json](path)` gives a file as a `Json`. A mistake is a `JsonError` with the reason, the path, the line and the column. If it is in a file, the reason names it.

The functions take these arguments too:

- `variables = Map("PORT" -> "80")` gives values for references that nothing in the text has a value for.
- `strict = true` makes fields that the record doesn't have a mistake. `parse` doesn't have it.
- `limits = HoconLimits(depth = 128, bytes = …, referenceBytes = 10000000)` protects a program from texts of others. `referenceBytes` is how much all references together can stand for.
- `folder = Some("conf")` allows a text to include files from there, and `environment = true` lets it see the variables of the system. `load` always allows both. A text can't do either by default, so it is safe to read one from somebody else. With `folder`, a text can also name files outside of that folder.

## References and includes

```jez
import jez.hocon.*
import jez.io.File
import jez.json.Json

fn main(): Unit = {
  File("defaults.conf").write("""
    http { host = localhost, port = 80 }
    tags = [web]
    """)
  File("app.conf").write("""
    include "defaults"

    http.port = 9000
    http.port = \${?SHOP_PORT}
    url = "http://"\${http.host}":"\${http.port}
    tags += new
    """)
  print(Hocon.load[Json]("app.conf"))
  print(Hocon.load[Json]("app.conf", variables = Map("SHOP_PORT" -> "1234")))
}
```

```text title="Output"
Ok({"http":{"host":"localhost","port":9000},"tags":["web","new"],"url":"http://localhost:9000"})
Ok({"http":{"host":"localhost","port":"1234"},"tags":["web","new"],"url":"http://localhost:1234"})
```

| In the text | Meaning |
| --- | --- |
| `a.b.c = 1` | The same as `a { b { c = 1 } }` |
| The same key twice | Two objects are merged. Otherwise the last value counts. |
| `${a.b}` | The value at this place in the whole result. Without one, reading is a mistake. |
| `${?a.b}` | The same, but without a value the field or the element is left out |
| `path = ${path}":/bin"` | A reference to its own key means the value before |
| `list += 1` | Adds an element |
| `${base} { b = 2 }`, `${list} [3]` | Merges two objects, or joins two lists |
| `include "name"` | Puts the fields of `name.json` and `name.conf` here. A file that isn't there is left out. |
| `include required("name")` | The same, but the file has to be there |

Names of files start from the folder of the file that includes them. References that find nothing in the files look in `variables`, then in the variables of the system.

## Values

HOCON makes no strict difference between a text and a number, so a field takes what it can use. This is only so here, not in `Json.read`.

| Type of the field | What it accepts |
| --- | --- |
| `String` | Also numbers and `true`, as they were written. `version = 1.10` stays `1.10`. |
| Numbers | Also in quotes, such as a port from a variable of the system |
| `Bool` | `true`, `yes`, `on`, `false`, `no`, `off` |
| Whole numbers | Also sizes in bytes: `10 B`, `5 kB` and `5 MB` with steps of 1000, `5 KiB`, `5 MiB`, `5k` and `5M` with steps of 1024 |
| `Duration` | `500 ms`, `10s`, `5 minutes`, `1.5 hours`, `2d`, also `ns` and `us`. A number without a unit is in milliseconds. |
| `Period` | `3 days`, `2w`, `6 months`, `1y`. A number without a unit is in days. |
| `Vector` | Also an object with the keys `0`, `1` and so on |

A `Json` from `Hocon.parse` has these values as they are in the text, so `10s` is a text there. Use `read` or `load` with a type to get a `Duration`.

## Writing

`value.toHocon()` writes a record, a map or a list. References and includes aren't written. A field that is `None` is left out, and `toHocon(nulls = true)` writes it as `null`.

```jez
import jez.hocon.*

record Server(host: String, port: Int, tags: Vector[String])
record Config(name: String, main: Server)

fn main(): Unit = printch(Config("shop", Server("a.example", 80, Vector("x", "y"))).toHocon())
```

```text title="Output"
name = "shop"
main {
  host = "a.example"
  port = 80
  tags = ["x", "y"]
}
```

## Changing a file

`HoconDocument` keeps the comments, the order, the layout, references and includes of a text. `set` and `remove` take a path as in [`Json`](/jez/library/json/#making-and-changing), and give a new document. `has` tells whether the text itself sets a place.

```jez
import jez.hocon.*
import jez.json.JsonError

fn changed(text: String): Result[HoconDocument, JsonError] = {
  vl document = HoconDocument.parse(text)?
  Ok(document.set(_.http.port, 9000).set(_.http.host, "b.example").remove(_.old))
}

fn main(): Unit = {
  vl text = """
    # Changed by the release script
    include "defaults"
    old = true

    http {
      port = 80   # behind the proxy
      url = "http://"\${http.host}
    }
    """
  changed(text) match {
    case Ok(document) => print(document)
    case Err(error)   => print(error.message)
  }
}
```

```text title="Output"
# Changed by the release script
include "defaults"

http {
  port = 9000   # behind the proxy
  url = "http://"${http.host}
  host = "b.example"
}
```

- A path has keys and indexes of lists. It can't stand for several places.
- `set` replaces all values that the text has for this place. The program stops if that isn't possible.
- The document doesn't follow references and includes, so it has no function that gives a value. Use `Hocon.read` with `document.toString` for that.

## What is different

Compared with Lightbend's library for Java:

- `include url(…)`, `include classpath(…)` and `.properties` files don't work.
- `${NAME[]}`, a list from several variables, doesn't work.
- Text without quotes next to an object or a list, as in `a = {} x`, is a mistake. The library ignores the text.
- `a = {q = 1, r = ${a.q}}` followed by `a = ${a} {q = 2}` gives `r` the last value of `q`, 2. The library gives 1.
- Values that lead back to themselves in several steps can give another result, or be a mistake in only one of the two.
- Several hundred `+=` for the same key are a mistake, because more than 1000 references would lead to each other.

## All functions

The API has everything about [`jez.hocon`](/jez/api/jez.hocon/).
