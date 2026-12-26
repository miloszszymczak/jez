---
title: Projects
description: A folder with a name, a version and its own commands.
---

A small program needs nothing but its file. For everything larger, there are projects:

```sh
jez new shop
cd shop
jez run
```

This makes a folder with these files:

| File | What it is |
| --- | --- |
| `project.jp` | Tells what the project is called and where its parts are |
| `src/main.jez` | The program |
| `.gitignore` | Keeps the executable out of Git |

## Commands

They work in the folder of the project and in all folders inside it.

| Command | What it does |
| --- | --- |
| `jez run` | Compiles the program and runs it. What follows a `--` are its arguments, as in `jez run -- fast`. |
| `jez build` | Writes the executable to `build/shop` |
| `jez check` | Looks for errors in all files, also in those that the program doesn't use, and in [what only shows later](#what-check-finds) |
| `jez check --services` | Shows what each call of [`inject`](/jez/language/services/) creates |
| `jez add`, `jez remove`, `jez update` | Change which [packages of others](/jez/start/packages/) the project uses |
| `jez sql check`, `jez sql migrate` | Compare the queries of the project with its [database](/jez/library/sql/#checking-queries), and bring that up to date |
| `jez test` | Runs the [tests](/jez/start/tests/) |
| `jez format` | Writes all files in [one style](/jez/start/editors/#formatting) |

`jez run` and `jez build` take `--release` too, and `jez build --report` says [why a loop is slow](/jez/start/first-program/#why-is-this-loop-slow). `jez run src/tools/clean.jez` runs another program of the project.

### What check finds

- **`jez check`** reads all files with their tests. It reports wrong syntax and types, warnings, and what only shows when functions become machine code, such as changeable data that two `Future`s would share. It looks at functions with type parameters as if they were for `Int`. Those whose types need a certain trait are only looked at this closely once a program or a test uses them.
- **`jez check file.jez`** looks at the program that starts in this file, and at what that uses.
- **`jez sql check`** compares the queries with the database.
- None of them runs the program. `jez test` does that with the tests.

## `project.jp`

The file is written in [HOCON](/jez/library/hocon/):

```hocon
name = shop
version = 1.2.0
main = src/main.jez

folders { source = src, test = test }
```

| Key | Meaning |
| --- | --- |
| `name` | Small letters, digits, `-` and `_`. The only one that every project needs. |
| `version` | Three numbers. `0.1.0` if there is none. |
| `main` | The file with the `main` to start from. `src/main.jez` if it exists. Without one, the project is only for others to use. |
| `dependencies` | [Packages of others](/jez/start/packages/) |
| `sql` | The [database](/jez/library/sql/#migrations) for `jez sql`, as in `sql { database = "postgres://...", migrations = migrations }` |
| `native` | Only for [native packages](/jez/start/packages/#native-packages), which contain C |
| `description`, `license` | For people who look at the project |
| `folders` | Where the source files and the tests are. `src` and `test` are the usual ones. |

`${name}` stands for another value of the same file. `include` and variables of the system aren't possible here, so that a project means the same on every computer. A key that doesn't exist is an error.

## Packages

The [packages](/jez/language/files-and-packages/) of a project start in `src`, so `src/orders/Order.jez` belongs to the package `orders`. Files in `test/orders` belong to it too, and can use what is `private` there. The program can't use anything from `test`.
