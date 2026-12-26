# SQLite and MySQL as packages

`packages/sqlite` and `packages/mysql` are [native packages](packages.md) like `postgres`. All of `jez.sql` works with them, unless the database can't do it.

## Decisions

| Question | Decision |
| --- | --- |
| Where SQLite comes from | Its source, version 3.55.0, is in `packages/sqlite/src/sqlite`. So every program has the same one, and nothing has to be installed. |
| Which servers | MySQL from 8.0 on, and MariaDB from 10.6 on. Tests use 8.4 and 10.11. |
| Queries as text | In the language of each database. Values are the same everywhere. `id in ($ids)` takes a list. |
| Queries from code | The compiler writes them for PostgreSQL, and `sql/others.c` translates the text while the program runs. For PostgreSQL nothing changes. |
| Rows | Each driver brings them into the binary format of PostgreSQL, which `jez.sql` reads. `sql/others.c` has the common part. |
| Lists in a column | As JSON, because neither database has arrays |
| `listen`, `notify` | An error that says so |
| Native interface | Version 2: all of version 1 and `sql_put_cell`, `_Handle` and others. `postgres` and `avro` stay with version 1. |

## SQLite

One connection writes and others read, with a write-ahead log. Whoever wants to write waits for a turn in the program instead of trying again and again. If another program is writing, it tries again until the time is over. A database in memory has one connection for everything.

A long query keeps its processor core until it ends, because SQLite is a library and not a server. The time limit ends it.

## MySQL

Each query has a connection for itself, from a pool. Queries are prepared once for each connection. Passwords work with `caching_sha2_password` and `mysql_native_password`. The connection has `ANSI_QUOTES` and `PIPES_AS_CONCAT`, so `"name"` is a column as in the other databases, and the time zone is UTC.

MySQL can't undo `create table` and the like, so each migration is written down before it runs, as with `-- no transaction`. It has no `returning` either: `db.into[T].insert` reads the new rows by their key.

## Stages

| Stage | What |
| --- | --- |
| 1 (done) | `jez.sql` for several databases, and version 2 of the interface |
| 2 (done) | `sqlite` |
| 3 (done) | `mysql` |
| 4 (done) | `jez sql` by the address, pages, README, status |

## Speed

On an Apple Silicon Mac, with the servers in Docker and small rows of three columns:

| | SQLite, file | MySQL 8.4 | MariaDB 10.11 |
| --- | --- | --- | --- |
| `copyInto` with 300,000 rows | 0.14 s | 1.0 s | 0.73 s |
| Read 300,000 rows | 0.03 s | 0.07 s | 0.07 s |
| 5,000 queries, one after another | 0.02 s | 1.15 s | 1.18 s |
| 5,000 queries at once | 0.03 s | 0.31 s | 0.31 s |
| 1,000 updates, each on its own | 0.03 s | 0.25 s | 0.26 s |
