---
title: SQL and PostgreSQL
description: Queries with safe values, rows as records, transactions, and results as streams.
---

`jez.sql` has queries and what comes back from them. The package `postgres` connects to PostgreSQL, from version 14 on. The driver is written in jez, so nothing has to be installed for it. There are also packages for [SQLite and MySQL](/jez/library/sqlite-mysql/).

It is a [package of its own](/jez/start/packages/#native-packages), which doesn't come with the compiler. Add it to a [project](/jez/start/projects/):

```sh
jez add postgres
```

```jez
import jez.sql.*
import postgres.Postgres

record User(id: Int, fullName: String, age: Int+)

fn main(): Result[Unit, Error] = {
  vl db = Postgres.open("postgres://me:secret@localhost/shop")?
  db.runScript("drop table if exists users; create table users (id int primary key, full_name text not null, age int)")?

  vl name = "Miles O'Brien"
  db.run("insert into users values (1, $name, 41), (2, 'Ann', null)")?

  print(db.first[User]("select * from users where full_name = $name")?)
  vl ids = List(1, 2, 3)
  print(db.all[User]("select * from users where id = any($ids) order by id")?)
  print(db.one[Long]("select count(*) from users")?)
  Ok(())
}
```

```text title="Output"
Some(User(1, Miles O'Brien, Some(41)))
Vector(User(1, Miles O'Brien, Some(41)), User(2, Ann, None))
2
```

| Call | Result |
| --- | --- |
| `db.first[T](query)` | The first row, or `None` |
| `db.one[T](query)` | The only row. None or several are an error |
| `db.all[T](query)` | All rows, as a `Vector` |
| `db.stream[T](query)` | The rows as they arrive, as a [`Stream`](/jez/library/streams/) |
| `db.run(query)` | How many rows a command has changed, as a `Long` |
| `db.runScript(text)` | Runs several commands with `;` between them |

All of them give a `Result` with a `SqlError`.

## Values in queries

A text where a query is expected is a `Sql`. The values in it go to the server apart from the text, so they can't change what the query does. Only a text right there counts. The compiler refuses any other `String`:

```jez
import jez.sql.*

fn find(db: Database, text: String): Result[Long, SqlError] = db.run(text)

fn main(): Unit = ()
```

```text title="Compiler error"
test.jez:3:70: expected Sql, found String. A query has to be a text right here, so that its values can't change what it does. 'Sql.raw' takes any text, but nothing from outside may be in it
fn find(db: Database, text: String): Result[Long, SqlError] = db.run(text)
                                                                     ^
```

A query can consist of parts. A `Sql` in another one is a part of its text:

```jez
import jez.sql.*

fn main(): Unit = {
  vl oldest = 30
  mt filter: Sql = "age < $oldest"
  filter = filter + " and name <> ${"Ann"}"
  vl query: Sql = "select * from users where $filter order by ${Sql.name("full_name")}"
  print(query)

  vl words: Vector[Sql] = Vector("a = ${1}", "b = ${2}")
  print(Sql.join(words, " or "))
}
```

```text title="Output"
select * from users where age < $1 and name <> $2 order by "full_name"
a = $1 or b = $2
```

`Sql.raw(text)` takes any text as it is. Nothing from outside of the program may be in it. `Sql.name(text)` is for the name of a table or a column that is only known while the program runs.

## Queries without SQL

`db.from[User]` stands for the table of a record. The steps after it use the names of its fields, as those of a [`Dataset`](/jez/library/datasets/) do, and the compiler translates them to SQL. Nothing is sent before `all()` or another method at the end:

```jez
import jez.sql.*
import postgres.Postgres

@table("users")
record User(id: Int, name: String, age: Int+)
@table("users")
record NewUser(name: String, age: Int+)
record Purchase(userId: Int, price: Decimal)

fn main(): Result[Unit, Error] = {
  vl db = Postgres.open("postgres://me:secret@localhost/shop")?
  db.runScript("""
    drop table if exists users, purchase;
    create table users (id serial, name text, age int);
    create table purchase (user_id int, price numeric)""")?

  vl ann = db.into[User].insert(NewUser("Ann", Some(41)))?
  print(ann)
  db.into[User].insertAll(List(NewUser("Bob", None), NewUser("Eve", Some(17))))?
  db.insert(Purchase(ann.id, Decimal("9.50")))?
  db.insertAll(List(Purchase(ann.id, Decimal(20)), Purchase(2, Decimal(3))))?

  vl least = 18
  vl adults = db.from[User].where(_.age.exists(_ >= least)).orderBy(name).take(10)
  print(adults.all()?)
  print(adults.map((name, age)).sql)

  vl totals = db.from[User].join(db.from[Purchase], _.id == _.userId).groupBy(name).agg(name, sum(price) as total, count())
  print(totals.orderBy(desc(total)).all()?)

  print(db.from[User].where(id == 2).update(name = "Bo", age = Some(30))?)
  print(db.from[User].where(age.isEmpty).count()?)
  print(db.from[User].where(name.startsWith("E")).delete()?)
  Ok(())
}
```

```text title="Output"
User(1, Ann, Some(41))
Vector(User(1, Ann, Some(41)))
select t1."name", t1."age" from "users" t1 where (t1."age" is not null) and (t1."age" >= $1) order by t1."name" limit $2
Vector((Ann, 29.50, 2), (Bob, 3, 1))
1
0
1
```

The table of `OrderItem` is `order_item`, unless `@table` gives it another name, also one such as `shop.items`.

| Step | |
| --- | --- |
| `where` | Only the rows for which the condition is true. `filter` is the same |
| `orderBy(name, desc(age))` | The order of the rows |
| `take(n)`, `drop(n)`, `distinct()` | A part of the rows |
| `map((name, age))` | Other columns. A record works too, as in `map(u => Summary(u.name, u.age))` |
| `join(other, condition)`, `leftJoin` | Pairs of rows. The right side after `leftJoin` is an optional |
| `groupBy(city).agg(city, count())` | A row for each group, with `count`, `sum`, `min`, `max`, `avg` and `countDistinct` |

| End | Result |
| --- | --- |
| `all()`, `first()`, `one()`, `stream()` | The rows, as at the top of this page |
| `count()`, `exists()` | How many there are, or whether there is one |
| `update(name = "Bo")`, `delete()` | Changes the rows, only directly after `from` and `where` |
| `sql` | The query itself, also for a part of another one: `"… where id in (${ids.sql})"` |

In the steps, everything that uses no column is evaluated by the program and becomes a value of the query. The database can do calculations, comparisons, `if`, simple forms of `match`, `getOrElse`, `exists` and others on optionals, `startsWith`, `contains`, `toLowerCase` and similar ones on texts, `ids.contains(id)`, and the parts of a date. For anything else, the compiler reports an error. `sum` of whole numbers and `count()` are `Long`.

Two values that are both `None` are equal, as everywhere in jez, and the SQL takes care of that. The order of texts is the one of the database.

## Rows

The type in brackets says what a row becomes:

- **A record** takes the columns with the names of its fields. `fullName` is the column `full_name`, and `@name("e-mail")` before a field gives it another name. A field with a default value can be missing. Other columns don't matter.
- **A tuple** takes the columns in their order. Records in a tuple take theirs by name, each from the columns that are left. A record with a `+` is `None` if all its columns are `null`, as after a left join.
- **Any other type** stands for a single column.

```jez
import jez.sql.*
import postgres.Postgres

record Author(id: Int, name: String)
record Book(id: Int, title: String)

fn main(): Result[Unit, Error] = {
  vl db = Postgres.open("postgres://me:secret@localhost/shop")?
  print(db.all[(Author, Book+)]("""
    select * from (values (1, 'Lem'), (2, 'Nobody')) a (id, name)
    left join (values (7, 'Solaris', 1)) b (id, title, author) on b.author = a.id
    order by a.id""")?)
  print(db.one[(Int, String)]("select 1, 'one'")?)
  Ok(())
}
```

```text title="Output"
Vector((Author(1, Lem), Some(Book(7, Solaris))), (Author(2, Nobody), None))
(1, one)
```

| jez | PostgreSQL |
| --- | --- |
| `Int`, `Long`, `Short`, `Byte` and the others | `smallint`, `integer`, `bigint`, or a `numeric` without a fraction. A number that doesn't fit is an error |
| `Double`, `Float` | `double precision`, `real`. A `Double` also takes whole numbers and `numeric` |
| `Decimal` | `numeric` |
| `Bool`, `Bytes` | `boolean`, `bytea` |
| `String` | `text`, `varchar`, `uuid`, enums and types that jez doesn't know |
| `Date`, `Time`, `DateTime` | `date`, `time`, `timestamp` |
| `Instant` | `timestamptz` |
| `Duration`, `Period` | `interval` |
| `Json`, records, maps, enums with fields | `jsonb`, `json` |
| An enum without fields | An enum or `text` with the name of the case |
| `List`, `Vector` and other collections | An array, or `jsonb` if the elements are records |
| `T+` | The same, where `null` is `None` |

A `null` for a type without `+` is an error that names the column. The first time that a query runs, its columns are checked against the type.

## Errors

`SqlError` has a `problem` to match on, the message, and what the server says about it: `code`, `detail`, `hint`, `table`, `column` and `constraint`.

```jez
import jez.sql.*
import postgres.Postgres

fn main(): Result[Unit, Error] = {
  vl db = Postgres.open("postgres://me:secret@localhost/shop")?
  db.runScript("drop table if exists accounts; create table accounts (email text unique)")?
  for (_ : 1 to 2) db.run("insert into accounts values (${"ann@example.com"})") match {
    case Ok(_)                                    => print("welcome")
    case Err(e) if e.problem == SqlProblem.Unique => print("this address is taken (${e.constraint})")
    case Err(e)                                   => print(e.message)
  }
  print(db.one[Int]("select nothing").mapErr(e => e.message))
  Ok(())
}
```

```text title="Output"
welcome
this address is taken (accounts_email_key)
Err(column "nothing" does not exist, at: nothing)
```

## Transactions

`db.transaction` gives its function a database whose queries count together. They count if the function ends with `Ok`. After an `Err` of the function, or if the `Future` around it is cancelled while it runs, nothing of it has happened.

```jez
import jez.sql.*
import postgres.Postgres

record NoMoney(message: String) extends Error

fn move(db: Database, from: Int, to: Int, amount: Decimal): Result[Unit, Error] = db.transaction(tx => {
  tx.run("update wallets set money = money + $amount where id = $to")?
  vl left = tx.one[Decimal]("update wallets set money = money - $amount where id = $from returning money")?
  if (left < Decimal(0)) Err(NoMoney("wallet $from has too little")) else Ok(())
})

fn main(): Result[Unit, Error] = {
  vl db = Postgres.open("postgres://me:secret@localhost/shop")?
  db.runScript("drop table if exists wallets; create table wallets (id int, money numeric); insert into wallets values (1, 10), (2, 0)")?
  print(move(db, 1, 2, Decimal("7.50")))
  print(move(db, 1, 2, Decimal("7.50")).mapErr(e => e.message))
  print(db.all[(Int, Decimal)]("select * from wallets order by id")?)
  Ok(())
}
```

```text title="Output"
Ok(())
Err(wallet 1 has too little)
Vector((1, 2.50), (2, 7.50))
```

`isolation = Isolation.Serializable` and `readOnly = true` are options. An error tells what has happened with the transaction:

| `SqlProblem` | |
| --- | --- |
| `Conflict` | Nothing of it has happened, because another one was in its way. The same one can work if it starts again |
| `Unknown` | The connection broke, or the time was over, while the server ended the transaction. All of it has happened, or nothing |
| Any other | Nothing of it has happened |

jez never starts a transaction again by itself. A program can do that after `Conflict`. After `Unknown`, it first has to find out what happened, for example with an id of its own that the transaction writes into a unique column. The same goes for a `Future` that was cancelled just when the transaction ended.

A transaction inside of another one is a savepoint, so it can be undone without the rest. Until it is over, only its own database can be used, and not the one around it. So two `Future`s can't have one each in the same transaction. It has the isolation of the outer one and can't ask for a higher one, but it can be `readOnly` by itself.

## Large results

`db.stream` asks for 1000 rows at once, or for as many as `rows` says. It gets the next ones while the program works on the last ones. The stream has a connection for itself until it ends.

```jez
import jez.sql.*
import postgres.Postgres

fn main(): Result[Unit, Error] = {
  vl db = Postgres.open("postgres://me:secret@localhost/shop")?
  print(db.stream[Int]("select generate_series(1, 100000)").filter(n => n % 7 == 0).foldLeft(0, (count, n) => count + 1))
  Ok(())
}
```

```text title="Output"
Ok(14285)
```

## Many rows at once

`db.copyInto` adds many rows with PostgreSQL's `COPY`. That is much faster than an `insert` for each. All of the rows count, or none:

```jez
import jez.sql.*
import postgres.Postgres

record Reading(sensor: Int, celsius: Double)

fn main(): Result[Unit, Error] = {
  vl db = Postgres.open("postgres://me:secret@localhost/shop")?
  db.runScript("drop table if exists readings; create table readings (sensor int, celsius float8, note text)")?
  vl readings = (1 to 10000).toVector.map(i => Reading(i % 10, i.toDouble / 100.0))
  print(db.copyInto("readings", readings)?)
  print(db.one[Double]("select max(celsius) from readings")?)
  Ok(())
}
```

```text title="Output"
10000
100.0
```

The fields of a record say which columns get a value. A tuple needs one for each column of the table, in order. The rows can also be a `Dataset`, and `db.copyStreamInto(table, stream)` takes them from a stream as they arrive.

## Messages

`db.notify` tells something to all who listen to a channel, also in other programs. `db.listen` gives what they hear as a stream. In a transaction, messages go out when it counts.

```jez
import jez.sql.*
import postgres.Postgres
import jez.stream.*

fn main(): Result[Unit, Error] = {
  vl db = Postgres.open("postgres://me:secret@localhost/shop")?
  vl orders = db.listen("orders")?
  db.notify("orders", "17")?
  db.notify("orders", "18")?
  orders.take(2).foreach(notice => print("order ${notice.text}"))
}
```

```text title="Output"
order 17
order 18
```

The stream has a connection for itself. If that breaks, the stream ends with an error, because messages from then on are lost.

## Migrations

The tables of a program change with it. Each change is a file in the folder `migrations`, with a number in front: `001_users.sql`, `002_cities.sql`. `jez sql migrate` runs those that haven't run on the database yet:

```sh
export DATABASE_URL=postgres://me:secret@localhost/shop
jez sql migrate
```

A program can do the same when it starts, with `db.migrate("migrations")?`. That gives the names of the files that have run. Several programs can do it at once.

- Each file counts as a whole, or not at all. If it starts with `-- no transaction`, it runs outside of a transaction, and has only one command. Some need that, such as `create index concurrently`.
- The table `jez_migrations` remembers what has run. A file that has changed since then is an error, and so is a new one with a lower number.

For a file marked `-- no transaction`, the runner holds a session lock on one connection until it records success. Run these migrations outside `db.transaction`. If a command fails or the runner stops after recording its intent, the checksum starts with `pending:`. Further migrations stop before applying new changes.

Check the database before retrying. If the command completed, verify the file and remove the `pending:` prefix from that row's checksum. If it did not complete, undo any partial changes and remove the pending row before running the migration again. Keep other migration runners stopped during recovery.

## Checking queries

`jez sql` uses the package in `dependencies` that fits the address, such as `postgres` for `postgres://…`.

The compiler doesn't need a database, so it can't know whether a column exists. `jez sql check` asks the one in `DATABASE_URL` about all queries of the project, without running them:

```text
src/main.jez:19:9: column "nam" of relation "users" does not exist, at: nam = $1
  print(db.run("update users set nam = $name"))
        ^
```

It looks at names, at the types of columns and values, and at the records behind `db.from`. Queries that are put together while the program runs can only be checked then, so it says how many there are. Without `DATABASE_URL`, both commands use `sql.database` of [`project.jp`](/jez/start/projects/).

## Connections

One `Database` is for the whole program, and all `Future`s can use it at once. It opens connections when it needs them, up to 10, or as many as `connections` says. If all are busy, queries share them: they are sent without waiting for the answers before them. A transaction and a stream each have a connection alone, so if they have all of them, others wait.

```text
postgres://user:password@host:5432/database?sslmode=require&application_name=shop
```

- Special characters in the password are written as in other addresses, such as `%40` for `@`.
- Connections use TLS, and the server has to prove who it is. `trust = Some(Trust.read("ca.pem")?)` adds a certificate to those that the system trusts. Only on this computer, it goes without TLS unless the address has `sslmode=require`. `sslmode=disable` always goes without.
- `timeout` is for each query, 30 seconds unless you say otherwise. `db.within(5.minutes)` is the same database with another limit.
- The server is told to stop a query that took too long, or whose `Future` was cancelled.
- If a connection breaks, the queries on it end with `SqlProblem.Connection`, and the next one opens another. jez doesn't send a query again by itself, because the first one could have worked. That also holds for `SqlProblem.TimedOut`.

## All functions

The API has everything about [`jez.sql`](/jez/api/jez.sql/) and [`postgres`](/jez/api/postgres/).
