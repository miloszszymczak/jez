# PostgreSQL for jez

The driver for PostgreSQL, from version 14 on. It speaks the protocol itself, so nothing has to be installed for it.

```sh
jez add postgres
```

```jez
import jez.sql.*
import postgres.Postgres

record User(id: Int, name: String)

fn main(): Result[Unit, Error] = {
  vl db = Postgres.open("postgres://me:secret@localhost/shop")?
  vl least = 10
  for (user : db.all[User]("select id, name from users where id > $least")?) print(user)
  Ok(())
}
```

Values in a query are always sent apart from its text. [SQL and PostgreSQL](https://jez-lang.github.io/jez/library/sql/) describes the rest: transactions, streams, `COPY`, messages, TLS and migrations.

## Changes

The source is in [`packages/postgres`](https://github.com/jez-lang/jez/tree/main/packages/postgres) of jez, together with its tests. This repository has the published versions, so please open issues and pull requests there.

This is a [native package](https://jez-lang.github.io/jez/start/packages/#native-packages). `native = 1` in `project.jp` is the version of the interface to the compiler that it needs.

## License

[Mozilla Public License 2.0](LICENSE). The [additional permission](https://github.com/jez-lang/jez/blob/main/RUNTIME-EXCEPTION.md) of jez for compiled programs also holds for this package.
