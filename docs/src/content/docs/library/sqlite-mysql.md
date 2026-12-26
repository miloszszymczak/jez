---
title: SQLite and MySQL
description: The packages sqlite and mysql, and what is different from PostgreSQL.
---

The packages `sqlite` and `mysql` open other databases for [`jez.sql`](/jez/library/sql/). Queries with safe values, rows as records, queries without SQL, transactions, streams, migrations and `jez sql check` work as they do with PostgreSQL. This page has the differences.

```sh
jez add sqlite
jez add mysql
```

## SQLite

SQLite 3.55.0 is a part of the program, so there is no server, and nothing has to be installed. The first build takes some seconds longer, because it compiles SQLite once.

```jez
import jez.sql.*
import sqlite.Sqlite

record User(id: Int, name: String, age: Int+)
@table("user")
record NewUser(name: String, age: Int+)

fn main(): Result[Unit, Error] = {
  vl db = Sqlite.open(":memory:")?
  db.runScript("create table user (id integer primary key, name text not null, age int)")?

  vl ann = db.into[User].insert(NewUser("Ann", Some(41)))?
  db.into[User].insertAll(List(NewUser("Bob", None), NewUser("Eve", Some(17))))?

  vl ids = List(ann.id, 3)
  print(db.all[User]("select * from user where id in ($ids) order by id")?)
  print(db.from[User].where(age.isEmpty).map(name).all()?)
  Ok(())
}
```

```text title="Output"
Vector(User(1, Ann, Some(41)), User(3, Eve, Some(17)))
Vector(Bob)
```

`Sqlite.open("shop.db")` opens a file, and creates it if it isn't there. With `readOnly = true` it has to be there, and nothing can change it. `:memory:` is a database that only this program sees.

- One query or transaction writes at a time, and the others wait. Up to `connections` queries read at once, also while another one writes. So a file has two more next to it, `shop.db-wal` and `shop.db-shm`.
- A transaction that ended with `Ok` has been written to the disk, not only to the memory of the system.
- `timeout` is for each query, including the time that it waits for others, 30 seconds unless you say otherwise.
- A column can have any type in SQLite, whatever its declaration says. So the check against the type of a row looks at the values.

## MySQL and MariaDB

The package `mysql` connects to MySQL from version 8.0 on, and to MariaDB from 10.6 on:

```jez
import jez.sql.*
import mysql.Mysql

fn shop(): Result[Database, SqlError] = Mysql.open("mysql://me:secret@localhost:3306/shop", connections = 20)

fn main(): Unit = ()
```

TLS, `sslmode`, `trust`, `timeout` and `connections` are the same as for [PostgreSQL](/jez/library/sql/#connections). Each query has a connection for itself while it runs.

- `"name"` in double quotes is a name, as in standard SQL, and not a text. `'a' || 'b'` joins texts. Names in backticks work too.
- The time zone of a connection is UTC.
- MySQL compares texts without case unless a column says otherwise, so `name == "ann"` also finds `Ann`.
- MySQL can't undo `create table`, `alter table` and similar commands. In a transaction, they make everything before them count. So a migration that fails can be half done. The next `jez sql migrate` then stops until somebody has looked, as after [`-- no transaction`](/jez/library/sql/#migrations).

## Types

| jez | SQLite | MySQL |
| --- | --- | --- |
| Whole numbers | `integer` | `tinyint` to `bigint` |
| `Double`, `Float` | `real` | `double`, `float` |
| `Decimal` | `text`, as SQLite has no exact numbers | `decimal` |
| `Bool` | `integer`, 0 or 1 | `boolean` |
| `String`, enums without fields | `text` | `varchar`, `text`, `enum` |
| `Bytes` | `blob` | `blob`, `varbinary` |
| `Date`, `Time` | `text` such as `2026-01-31`, `08:30:00` | `date`, `time(6)` |
| `DateTime`, `Instant` | `text` such as `2026-01-31 08:30:00` | `datetime(6)`, `timestamp(6)` |
| `Duration`, `Period` | `text` such as `PT1H30M` | `varchar` |
| `Json`, records, lists, maps | `text` with JSON | `json` |

Without the `(6)`, MySQL rounds to whole seconds.

## Differences

| | PostgreSQL | SQLite | MySQL |
| --- | --- | --- | --- |
| A list in a query | `id = any($ids)` | `id in ($ids)` | `id in ($ids)` |
| `null` in `orderBy` | Last | First | First |
| `listen`, `notify` | Yes | An error | An error |
| `copyInto` | `COPY` | An `insert` for the rows, in one transaction | An `insert` for many rows at once, in one transaction |
| `returning` in a query | Yes | Yes | No, but `db.into[T].insert` gives back the row |
| `isolation` | Yes | Always as `Serializable` | Yes |

A query as text is in the language of its database. Those from code, such as `db.from[User].where(…)`, are translated.

`sql` and `print` show a query as it is for PostgreSQL. `first` without a `limit` in the query can read more rows than it returns.

`jez sql` takes the package that fits the address of the database: `postgres://…`, `mysql://…`, `mariadb://…` or `sqlite:shop.db`.

## All functions

The API has everything about [`sqlite`](/jez/api/sqlite/) and [`mysql`](/jez/api/mysql/).
