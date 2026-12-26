# SQLite for jez

SQLite 3.55.0 as a part of the program, so nothing has to be installed for it.

```sh
jez add sqlite
```

```jez
import jez.sql.*
import sqlite.Sqlite

record User(id: Int, name: String)

fn main(): Result[Unit, Error] = {
  vl db = Sqlite.open("shop.db")?
  db.runScript("create table if not exists users (id integer primary key, name text not null)")?
  db.run("insert into users (name) values (${"Ann"})")?
  for (user : db.all[User]("select id, name from users")?) print(user)
  Ok(())
}
```

Values in a query are always apart from its text. [SQLite and MySQL](https://jez-lang.github.io/jez/library/sqlite-mysql/) describes what is different from PostgreSQL.

## Changes

The source is in [`packages/sqlite`](https://github.com/jez-lang/jez/tree/main/packages/sqlite) of jez, together with its tests. This repository has the published versions, so please open issues and pull requests there.

This is a [native package](https://jez-lang.github.io/jez/start/packages/#native-packages). `native = 2` in `project.jp` is the version of the interface to the compiler that it needs.

## License

[Mozilla Public License 2.0](LICENSE). The [additional permission](https://github.com/jez-lang/jez/blob/main/RUNTIME-EXCEPTION.md) of jez for compiled programs also holds for this package. SQLite itself, in `src/sqlite`, is in the [public domain](https://www.sqlite.org/copyright.html).
