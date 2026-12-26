---
title: YAML
description: Reading and writing YAML, and changing a file without losing its comments.
---

`jez.yaml` reads YAML 1.2 into records and other values, and writes them. All types that work with [JSON](/jez/library/json/) work here too, with the same annotations.

```jez
import jez.yaml.*

record Server(host: String, port: Int = 80, tags: Vector[String] = Vector())
record Config(name: String, servers: Vector[Server])

fn main(): Unit = {
  vl text = """
    # The shop
    name: shop
    servers:
      - host: a.example
        port: 8080
      - host: b.example
        tags: [spare, "no"]
    """
  vl config = Yaml.read[Config](text)
  print(config)
  print(Yaml.read[Config]("name: shop\nservers:\n  - host: a\n    port: many").mapErr(_.message))
  print(Server("c.example", 443, Vector("new")).toYaml())
}
```

```text title="Output"
Ok(Config(shop, Vector(Server(a.example, 8080, Vector()), Server(b.example, 80, Vector(spare, no)))))
Err(servers[0].port: expected a whole number, found "many" (line 4, column 11))
host: c.example
port: 443
tags:
  - new

```

## Reading

| Function | What it gives |
| --- | --- |
| `Yaml.read[T](text)` | A `Result` with a value of the type |
| `Yaml.load[T](path)` | The same from a file |
| `Yaml.validate[T](text)` | The same, but with [all mistakes](/jez/library/json/#all-mistakes-at-once) and not only the first one |
| `Yaml.parse(text)` | A `Result` with a `Json`, for [reaching in](/jez/library/json/#reaching-in) and all its other functions |
| `Yaml.readAll[T](text)`, `Yaml.parseAll(text)` | The same for a text with several documents, as a `Vector` |

A mistake is a `JsonError` with the reason, the path, the line and the column. All these functions take the same arguments after the text or the path:

- `strict = true` makes fields that the record doesn't have a mistake, and also tags that have no meaning here.
- `lastWins = true` allows a key that is there twice. The last one counts.
- `limits = YamlLimits(depth = 128, bytes = …, aliasBytes = 10000000)` protects a program from texts of others. `aliasBytes` is how much all aliases together can stand for, because a few lines of them can otherwise fill the memory.

```jez
import jez.json.Json
import jez.yaml.*

fn main(): Unit = {
  vl text = """
    defaults: &defaults
      retries: 3
      color: no
    job:
      <<: *defaults
      retries: 5
      start: 12:30
      size: 0x10
    """
  vl json = Yaml.parse(text).getOrElse(Json.Null)
  print(json.job)
  print(json.job.retries.as[Int])
  print(Yaml.parseAll("a: 1\n---\na: 2"))
}
```

```text title="Output"
{"color":"no","retries":5,"start":"12:30","size":16}
Ok(5)
Ok(Vector({"a":1}, {"a":2}))
```

What a value without quotes means:

| In the text | Meaning |
| --- | --- |
| `null`, `~` or nothing | `null`, which is `None` for an optional field |
| `true`, `false`, also `True` and `TRUE` | `Bool` |
| `12`, `-3`, `0x1F`, `0o17` | A whole number |
| `1.5`, `.5`, `1e3`, `.inf`, `-.inf`, `.nan` | A decimal number |
| Anything else, also `no`, `on`, `yes`, `12:30` and `2026-03-05` | A text. Fields of the types in [`jez.time`](/jez/library/time/) read dates from it. |

A number doesn't become a text by itself. For a `String` field, `version: 1.10` is a mistake and needs quotes, because the `0` would be lost otherwise.

Anchors, aliases, `<<`, tags such as `!!str`, and lists and maps in brackets all work. A list or a map can't be a key.

## Writing

`value.toYaml()` gives a text with two spaces for each level. A field that is `None` is left out as in `toJson`, and `toYaml(nulls = true)` writes it as `null`. Texts get quotes if another program could read them as something else, also one that only knows YAML 1.1, where `no` is `false`. Dates are written without quotes.

```jez
import jez.yaml.*

record Step(name: String, run: String, only: Vector[String], limit: Double)

fn main(): Unit = {
  vl steps = Vector(Step("test", "sbt compile\nsbt test\n", Vector("main", "on"), 1.0 / 0.0))
  printch(steps.toYaml())
}
```

```text title="Output"
- name: test
  run: |
    sbt compile
    sbt test
  only:
    - main
    - "on"
  limit: .inf
```

For several documents, join them with `---` between them: `values.map(_.toYaml()).mkString("---\n")`.

## Changing a file

`YamlDocument` keeps the comments, the order and the layout of a text. `set`, `update`, `remove`, `insert` and `append` take the same paths as those of [`Json`](/jez/library/json/#making-and-changing), and give a new document. Only the lines that have to change do.

```jez
import jez.json.JsonError
import jez.yaml.*

fn changed(text: String): Result[YamlDocument, JsonError] = {
  vl document = YamlDocument.parse(text)?
  Ok(
    document
      .set(_.version, "2.0")
      .update[Int](_.servers.each.port, _ + 1000)
      .append(_.servers[1].tags, "spare")
      .remove(_.old)
  )
}

fn main(): Unit = {
  vl text = """
    # Changed by the release script
    version: "1.9"   # also in the app
    old: true

    servers:
      - host: a   # the main one
        port: 80
      # Only for tests
      - {host: b, port: 81, tags: [test]}
    """
  changed(text) match {
    case Ok(document) => print(document)
    case Err(error)   => print(error.message)
  }
}
```

```text title="Output"
# Changed by the release script
version: "2.0"   # also in the app

servers:
  - host: a   # the main one
    port: 1080
  # Only for tests
  - {host: b, port: 1081, tags: [test, spare]}
```

`document.json` is the value as a `Json`, `document.as[T]` reads it into a type, and `document.toString` is the text.

- `remove` leaves comments that stand in lines of their own above the element. `insert` puts the new element above them.
- A value that replaces a list or a map takes the comments inside of it with it.
- The program stops if a change isn't possible in this text without changing other places too, for example inside of an alias, or next to an anchor that others use.
- Each change reads the whole text again, so many changes to a very long text are slow.

## What is different

- Comments and the layout are only kept by `YamlDocument`.
- `!!binary` gives the text in Base64, without the line breaks. `!!set` is a map whose values are `null`, `!!omap` a list, and `!!timestamp` a text.
- A `%YAML` line with another version than 1.2 is accepted, and the text is still read as 1.2.

## All functions

The API has everything about [`jez.yaml`](/jez/api/jez.yaml/).
