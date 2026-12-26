# PostgreSQL and Avro as packages of their own

Decided on 2026-12-26. Answers the open boxes on packages in [the audit](audit.md), and builds on [projects](projects.md).

## Why these two

Both follow something outside of jez: the versions of PostgreSQL, and those of Avro and its codecs. As packages they get versions of their own, and a project can take a new one without a new compiler.

## Decisions

| Question | Decision |
| --- | --- |
| Where they live | In `packages/postgres` and `packages/avro` (later also [`sqlite` and `mysql`](databases.md)), each a whole project. Each can move to a repository of its own later, because the index needs one with version tags. |
| Imports | `import postgres.Postgres` and `import avro.*` instead of `jez.sql.postgres` and `jez.avro` |
| Private functions of the library, and C | Only a *native package* may use them. It has `native = 1` in `project.jp`. |
| Who may write one | Packages in a folder, because those are the user's own, and those from `github.com/jez-lang`. From elsewhere, `native` is an error. |
| How the compiler treats one | As a part of the library that comes from outside. So it is just as fast, and only what a program calls is compiled. |
| What `1` means | The version of the *native interface*: the private names of the library that such packages use, and the headers in `native/`. A compiler that doesn't have that version says so. |
| What a native package can't do | Have dependencies, or a program of its own |

## The border

**`jez.sql` keeps** `Sql`, `Database`, tables, migrations, and the form of rows. The compiler makes code that reads the rows of each type directly from the bytes, so their form belongs to the compiler: it is the binary format of PostgreSQL. A driver for another database would bring its rows into that form.

**`postgres` gets** the connection: messages, passwords, the pool, transactions, `COPY`, `LISTEN`, which types of columns fit, and the tools behind `jez sql`.

**The compiler keeps** the schema of a type, because it makes that while it compiles, and errors such as "Avro has to know its digits" have a place in the program. `Dataset.readAvro` and `writeAvro` look for their functions in the package that the file imports.

**`avro` gets** all else: the binary format, codecs, files, resolving of schemas, fingerprints and messages.

## The native interface

- C files next to the jez files are compiled one by one. Those in folders below are only there to be included.
- `jez.h` has texts, arrays, output, exact numbers and errors. `jez-json.h` adds the reader for JSON, buffers and Deflate. The runtime itself is built with the same headers, so they can't differ from it.
- `packages/interface-1.txt` has the declaration of each private name that the packages use. A test compares it with the library. If a declaration changes, the test asks for a new version.
- The checksum in `project.lock` covers the C files.

## Stages

| Stage | What |
| --- | --- |
| 1 (done) | Native packages: `native`, who may use it, C files, headers, errors with a place |
| 2 (done) | `postgres`, and `jez sql` with the driver of the project |
| 3 (done) | `avro` |
| 4 (done) | Pages, README, status |

Files of Avro with 400,000 rows take as long as before: 0.14 s to write and 0.026 s to read.
So do queries: 0.23 s for 500,000 rows, and 1.17 s for 5,000 queries one after another, from PostgreSQL in Docker.

## Publishing

The source stays in `packages`, because the tests of the compiler need it. `tools/publish.sh avro --push` brings its commits and the tag of its version into `jez-lang/avro`. A new version needs another number in `project.jp` first. A published one can't change.

The entries of the index are in `index/packages`, and are on GitHub in `jez-lang/index`. Version 0.1.0 of both packages is published.
