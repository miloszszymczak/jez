---
title: Datasets
description: Tables of records, stored by column and worked on step by step.
---

A `Dataset` is a table whose rows are usually records. It works like a `Dataset` in Apache Spark, on one computer. It stores each field of the records in an array of its own, so a step reads only the columns it needs.

```jez
record Person(name: String, age: Int)

fn main(): Unit = {
  vl people = Dataset(Person("Maciej", 21), Person("Andrzej", 22), Person("Andrzej", 23))
  vl limit = 22
  print(people.filter(age > 21))
  print(people.filter(age between 20 and limit).map(name))
}
```

```text title="Output"
Dataset(Person(Andrzej, 22), Person(Andrzej, 23))
Dataset(Maciej, Andrzej)
```

`people.toDataset` makes a `Dataset` from any other collection.

## Columns

Inside the operations of a `Dataset`, the name of a field means the column. If a variable outside has the same name, the column wins.

A lambda works too, and is the way to use the whole row: `people.filter(p => p.age > 21)` or `people.filter(_.age > 21)`.

`where` does the same as `filter`. [`between`](/jez/language/basics/#between) tests a number against two bounds.

## Steps run when they are needed

`filter`, `map`, `groupBy`, `agg`, `join` and `sorted` only describe what to do. The work starts when something needs the rows, such as `size`, `print`, `for` or `toVector`. Using the same `Dataset` twice does the work twice. `collect()` does it once and gives a `Dataset` that keeps its rows:

```jez
vl squares = Dataset(1, 2, 3).map { x =>
  print("working on $x")
  x * x
}
print("nothing has run yet")
vl kept = squares.collect()
print(kept.size)
print(kept)
```

```text title="Output"
nothing has run yet
working on 1
working on 2
working on 3
3
Dataset(1, 4, 9)
```

## All cores

Work on a `Dataset` that takes longer than about 0.1 milliseconds uses all processor cores, without being asked to. The rows and their order stay the same, down to the last digit of a sum of decimal numbers. Short work runs on one core as usual, because calling the others would take longer.

A step that others could notice stays on one core, so that everything happens in order. So does the rest of its chain, up to the next `groupBy` or `collect()`. These are steps that

- print, wait, or use files, the time or random numbers
- use or make something changeable, such as an `Array` or an object of a class with an `mt`

```jez
record Sale(shop: String, price: Double)

fn main(): Unit = {
  vl sales = (0 until 100000).map(i => Sale("shop ${i % 3}", (i % 10).toDouble)).toDataset
  print(sales.filter(price > 2).groupBy(shop).agg(shop, sum(price)))
}
```

```text title="Output"
Dataset((shop 0, 140004.0), (shop 1, 139997.0), (shop 2, 139999.0))
```

Some work always uses one core: `take` and `headOption`, which often need only the first rows, `toMap` after `groupBy`, and the calculation of windows. If several rows have a mistake that stops the program, the message can be about any of them.

## Groups

`groupBy` takes one or more columns. `toMap` then gives each group as a `Vector`, and `agg` makes one row from each group.

```jez
record Person(name: String, age: Int)

fn main(): Unit = {
  vl people = Dataset(Person("Maciej", 21), Person("Andrzej", 22), Person("Andrzej", 23))
  print(people.groupBy(name).toMap["Andrzej"])

  vl oldest = people.groupBy(name).agg(name, max(age) as oldest, count())
  print(oldest.filter(oldest > 22))
  print(oldest.toMap["Maciej"])
}
```

```text title="Output"
Vector(Person(Andrzej, 22), Person(Andrzej, 23))
Dataset((Andrzej, 23, 2))
(Maciej, 21, 1)
```

The functions in `agg` are `count()`, `sum`, `min`, `max`, `avg`, `countDistinct`, `first` and `last`. For large groups, `approxCountDistinct(user)`, `approxQuantile(ms, 0.99)` and `approxTop(page, 10)` give [estimates](/jez/library/sketches/) in little memory. Several results make a tuple, and `as` gives a result a name for the next steps. It works in `map` too. Groups come in no promised order.

Without `groupBy`, `agg` makes one row from all rows, as in `people.agg(count(), max(age))`. If there are no rows, it makes none.

## Sorting

`sorted` takes one or more columns, and `desc` turns the order of one around. Equal rows keep their order.

```jez
record Person(name: String, age: Int)

fn main(): Unit = {
  vl people = Dataset(Person("Maciej", 21), Person("Andrzej", 22), Person("Andrzej", 23))
  print(people.sorted(name, desc(age)).map(age))
}
```

```text title="Output"
Dataset(23, 22, 21)
```

`top` gives the first rows of such an order. It does the same as `sorted` and `take`, but only keeps the rows that it needs:

```jez
record Person(name: String, age: Int)

fn main(): Unit = {
  vl people = Dataset(Person("Ann", 30), Person("Bob", 25), Person("Eve", 41))
  print(people.top(2, desc(age)).map(name))
}
```

```text title="Output"
Dataset(Eve, Ann)
```

## Joins

`join` gives pairs of the rows that belong together. `leftJoin` also keeps the rows on the left that have no partner, so the right side of the pair is an optional.

```jez
record Person(id: Int, name: String)
record Order(personId: Int, price: Double)

fn main(): Unit = {
  vl people = Dataset(Person(1, "Ann"), Person(2, "Bob"))
  vl orders = Dataset(Order(1, 2.5), Order(1, 4.0))
  print(people.join(orders, _.id == _.personId))
  print(people.join(orders, _.id == _.personId).filter(price > 3).map((name, price)))
  print(people.leftJoin(orders, _.id == _.personId).filter(_[1].isEmpty).size)
}
```

```text title="Output"
Dataset((Person(1, Ann), Order(1, 2.5)), (Person(1, Ann), Order(1, 4.0)))
Dataset((Ann, 4.0))
1
```

After a `join`, the fields of both records are columns. If both have a field of the same name, use a lambda to say which one you mean.

## Windows

A window lets a row look at others, such as those of its group. Use it in `map`, with `over`:

```jez
record Score(team: String, player: String, points: Int)

fn main(): Unit = {
  vl scores = Dataset(Score("red", "Ann", 5), Score("blue", "Bob", 1), Score("red", "Eve", 7))
  vl best = Window.partitionBy(team).orderBy(desc(points))
  print(scores.map((player, rowNumber().over(best) as place)).filter(place == 1))
  print(scores.map((player, sum(points).over(best))))
}
```

```text title="Output"
Dataset((Bob, 1), (Eve, 1))
Dataset((Ann, 12), (Bob, 1), (Eve, 7))
```

`rowNumber()`, `rank()`, `lag(points)`, `lead(points)` and the functions of `agg` work with a window. `lag` and `lead` give the value from the row before or after, as an optional. As in Spark, `sum` and the others count only up to the current row and its equals if the window has an `orderBy`, and the whole group otherwise.

## CSV files

`readCsv` reads a file into a `Dataset` of records. All cores work on a large one. It takes a path or a [`File`](/jez/library/files/). It can fail, so it gives a [`Result`](/jez/language/errors/).

```jez
record Person(name: String, age: Int, city: String+)

fn main(): Unit = Dataset.readCsv[Person]("people.csv") match {
  case Ok(people) => print(people.filter(age > 21).size)
  case Err(error) => print(error.message)
}
```

```text title="Output"
can't read 'people.csv': No such file or directory
```

| Argument | Default | Meaning |
| --- | --- | --- |
| `delimiter` | `","` | What stands between two values |
| `header` | `true` | The first line has the names of the columns. They are matched with the names of the fields, in any order. [Annotations](/jez/language/records-and-enums/#names-in-files) can give a field another name. With `false`, the columns are in the order of the fields. |
| `nullValue` | `""` | The text that stands for a missing value |
| `ignoreInvalidRows` | `false` | Leave out rows that don't fit the record, instead of giving an `Err` |

The fields can be numbers, also [`Decimal`](/jez/library/decimal/), `Bool`, `Char`, `String`, types of [`jez.time`](/jez/library/time/) such as `Date`, enums without fields, and optional ones of these.

A missing value is `None` in an optional field such as `String+`. A `String` field keeps the text as it is, and any other field makes the row invalid. Text in quotes is never a missing value. Empty lines and columns without a field are skipped.

`writeCsv` writes a dataset, and gives a `Result` too:

```jez
import jez.io.*
import jez.time.Date

enum Kind { case Tea, Pot }
record Sale(id: Int, kind: Kind, price: Double, day: Date, note: String+)

fn main(): Result[Unit, Error] = {
  vl sales = List(
    Sale(1, Kind.Tea, 4.5, Date(2026, 12, 23), None),
    Sale(2, Kind.Pot, 30, Date(2026, 12, 24), Some("blue, large")),
    Sale(3, Kind.Tea, 5.5, Date(2026, 12, 24), None)
  ).toDataset
  sales.writeCsv("sales.csv")?
  printch(File("sales.csv").read()?)
  sales.groupBy(kind).agg(kind, sum(price) as total).writeCsv("totals.csv")?
  printch(File("totals.csv").read()?)
  print(Dataset.readCsv[Sale]("sales.csv")?.filter(day == Date(2026, 12, 24)).size)
  Ok(())
}
```

```text title="Output"
id,kind,price,day,note
1,Tea,4.5,2026-12-23,
2,Pot,30.0,2026-12-24,"blue, large"
3,Tea,5.5,2026-12-24,
kind,total
Tea,10.0
Pot,30.0
2
```

It has the arguments `delimiter`, `header` and `nullValue`, with the same defaults. The columns have the names of the fields, or those from `map` and `agg`. A column of a tuple without a name is called `column1` and so on. After a `join`, the fields of both records become columns. Values get quotes where reading needs them, so `readCsv` with the same arguments gives the same rows.

The file only gets its name once all of it is written. If something goes wrong, a file that was there before stays as it was.

## JSON files

`readJsonl` and `writeJsonl` are for files with a value in [JSON](/jez/library/json/) on each line, as many logs and exports have them. A row can be anything that `Json.read` can read, so records can have lists and other records in them:

```jez
import jez.io.*

record Visit(page: String, tags: List[String], user: String+)

fn main(): Result[Unit, Error] = {
  vl visits = Dataset(Visit("/home", List("new"), None), Visit("/shop", Nil, Some("ann")))
  visits.writeJsonl("visits.jsonl")?
  printch(File("visits.jsonl").read()?)
  visits.map((page, tags.size as count)).writeJsonl("counts.jsonl")?
  printch(File("counts.jsonl").read()?)
  print(Dataset.readJsonl[Visit]("visits.jsonl")?.filter(user.nonEmpty))
  Ok(())
}
```

```text title="Output"
{"page":"/home","tags":["new"]}
{"page":"/shop","tags":[],"user":"ann"}
{"page":"/home","count":1}
{"page":"/shop","count":0}
Dataset(Visit(/shop, List(), Some(ann)))
```

`readJsonl` has the arguments `ignoreInvalidRows`, as above, and `strict`, which makes an unknown key a mistake. Empty lines are skipped. `Dataset.readJsonl[Json]` takes rows of any form. When `writeJsonl` gets tuples, it writes objects with the names of the columns.

## Avro files

`readAvro` and `writeAvro` are for files in [Avro](/jez/library/avro/), which are compressed and have their schema with them. They need the package `avro`, and `import avro.*` in the file.

## Files that don't fit in memory

With `inChunks = true`, `readCsv`, `readJsonl` and `readAvro` give a `ChunkedDataset`. It reads about 16 MB at a time, and forgets the rows once all steps are done with them. All cores work on each chunk.

```jez
record Sale(id: Int, shop: String, price: Double)

fn main(): Result[Unit, Error] = {
  Dataset(Sale(1, "North", 4.5), Sale(2, "South", 30), Sale(3, "North", 5.5)).writeCsv("sales.csv")?
  vl sales = Dataset.readCsv[Sale]("sales.csv", inChunks = true)?
  print(sales.groupBy(shop).agg(shop, sum(price) as total)?.sorted(desc(total)))
  print(sales.top(1, desc(price))?)
  sales.filter(price > 5).writeJsonl("large.jsonl")?
  print(sales.size?)
  Ok(())
}
```

```text title="Output"
Dataset((South, 30.0), (North, 10.0))
Dataset(Sale(2, South, 30.0))
3
```

| These work in chunks | They give |
| --- | --- |
| `filter`, `where`, `map`, `take`, and `join` or `leftJoin` with an ordinary `Dataset` on the right | A `ChunkedDataset`. Nothing is read yet. |
| `agg`, also after `groupBy`, `top` and `collect()` | A `Result` with an ordinary `Dataset` |
| `size` and `foreach` | A `Result`, with a `Long` for `size` |
| `writeCsv`, `writeJsonl` and `writeAvro` | A `Result` |

The results are the same as in memory, also their order and the last digit of a sum. Everything that gives a `Result` reads the file again, and an `Err` says in which file and line something is wrong. Only a file on a disk can be read in chunks, not a pipe.

The groups of `agg` stay in memory, and so do the different values of `countDistinct`. `approxCountDistinct` needs at most 16 KB for each group. `sorted`, windows and methods such as `toVector` need all rows, so the compiler rejects them. Use `top`, or `collect()` if the rows that are left fit in memory.

## Several files

A `*` in the path stands for any characters in the name of a file or folder. All files that fit become one dataset, in the order of their names. This works with and without `inChunks`:

```jez
record Sale(id: Int, price: Double)

fn main(): Result[Unit, Error] = {
  Dataset(Sale(1, 4.5), Sale(2, 30)).writeCsv("sales-2025.csv")?
  Dataset(Sale(3, 5.5)).writeCsv("sales-2026.csv")?
  print(Dataset.readCsv[Sale]("sales-*.csv")?.map(id))
  Ok(())
}
```

```text title="Output"
Dataset(1, 2, 3)
```

## Other methods

`size`, `isEmpty`, `nonEmpty`, `head`, `headOption`, `take`, `foreach`, `toList`, `toVector`, `toArray` and `toSet` work as for other [collections](/jez/library/collections/). For the rest, use `toVector` first.

## All functions

The API has everything about [`Dataset`](/jez/api/jez/dataset/), [`ChunkedDataset`](/jez/api/jez/chunkeddataset/) and [`Window`](/jez/api/jez/window/).
