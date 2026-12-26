---
title: Your first program
description: Build the compiler, then compile and run a jez program.
---

## What you need

There is no ready-made download yet, so you build the compiler from its source code. You need:

- JDK 17 or newer
- [sbt](https://www.scala-sbt.org/)
- `clang` on your `PATH`

```sh
git clone https://github.com/jez-lang/jez
cd jez
sbt install
```

This puts the `jez` command into `~/.local/bin`. If your shell doesn't find it, add that folder to your `PATH`, or choose another one: `sbt "install /some/folder"` puts the command into `/some/folder/bin`.

To update jez, run `git pull` and `sbt install` again. To remove it, delete `~/.local/bin/jez`, `~/.local/lib/jez` and the folder with the cache.

The first program takes some seconds longer to compile, because jez keeps the compiled C code that programs share. It is in `~/Library/Caches/jez` on macOS and in `~/.cache/jez` on Linux. The variable `JEZ_CACHE` chooses another folder. You can delete it at any time.

## Write and run it

Save this as `fib.jez`:

```jez title="fib.jez"
fn fib(n: Int): Int = if (n < 2) n else fib(n - 1) + fib(n - 2)

fn main(): Unit = print("fib(30) is ${fib(30)}")
```

```text title="Output"
fib(30) is 832040
```

A program starts at `main`. Run it with:

```sh
jez run fib.jez
```

## Commands

| Command | What it does |
| --- | --- |
| `jez run fib.jez` | Compiles the program and runs it. What follows the file are [its arguments](/jez/language/functions/#arguments-and-errors-of-a-program). |
| `jez build fib.jez` | Writes the executable `fib` to the current folder |
| `jez check fib.jez` | Looks for errors without running the program |
| `jez tree fib.jez` | Prints the syntax tree |
| `jez test fib.jez` | Runs the [tests](/jez/start/tests/) in the file |
| `jez new shop` | Starts a [project](/jez/start/projects/) in the new folder `shop` |
| `jez help` | Lists the commands |

## Development and release builds

`run` and `build` make a development build. Add `--release` for a release build:

```sh
jez build --release fib.jez
```

They differ in what happens to whole numbers:

| | Development | Release |
| --- | --- | --- |
| A result is too big for its type | The program stops | The number wraps around |
| `toInt` or `toLong` doesn't fit | The program stops | Gives the same result as Scala |

Dividing a whole number by zero, or using an index that doesn't exist, stops the program in both.

## Why is this loop slow?

`jez build --report` also prints what the compiler did with each loop and each chain of steps, and what kept it from doing more:

```sh
jez build --release --report shop.jez
```

```text
shop.jez:5:9: 'map', 'filter' and 'sum' share one loop
shop.jez:5:9: LLVM works on 4 elements at once, in 4 groups for each round
shop.jez:9:3: the loop checks an index in each round, because only a 'for' over a range with steps of 1 or over elements can check them before it starts
```

- **Steps** that run one after the other make a collection for each step. `lazy` in front of them asks for one loop.
- **Indexes** that are checked once, before the loop, let the processor work on several elements at once.
- **References** to data have to be counted when a loop hands them on, which takes some time in each round.
- **LLVM** is what turns the program into machine code. Its reasons are in its own words. Sums of `Double` and `Float`, for example, keep their order, because another one would give another result.

The report changes nothing about the program. Loops inside the library only show up as the step of a chain that uses them.

## When something is wrong

The compiler shows the place of an error:

```jez
fn main(): Unit = {
  vl count = 1
  count = 2
}
```

```text title="Compiler error"
test.jez:3:3: 'count' can't be changed. Only an 'mt' can
  count = 2
  ^
```
