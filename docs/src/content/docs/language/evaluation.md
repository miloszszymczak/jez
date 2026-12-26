---
title: Order of evaluation
description: What happens first, what can be left out, and when data is freed.
---

A program runs as it is written. The compiler can do things in another order only if nobody can notice, whatever the program does, in every kind of build.

## First things first

- The object in front of a dot comes first, then the arguments from left to right as they are written, also if they have names. Then the function runs.
- Defaults that a call leaves out come after its arguments.
- An argument has the value from its turn. What a later one changes doesn't matter for it.
- `&&` and `||` leave out the right side if the left one decides. `if` and `match` evaluate only the branch that they take.
- An argument for a parameter with [`=>`](/jez/language/functions/#arguments-that-may-not-be-needed) runs each time the function uses it, or never.

```jez
fn say(n: Int): Int = {
  print("say $n")
  n
}
fn sum(a: Int, b: Int, c: Int = say(3)): Int = a + b + c

fn main(): Unit = {
  print(sum(b = say(2), a = say(1)))
  mt x = 1
  print(sum(x, { x = 10; x }, 0))
  print(false && say(4) == 4)
}
```

```text title="Output"
say 2
say 1
say 3
6
11
false
```

## Collections do one step after the other

A step such as `map` goes through all elements before the next step starts. The compiler makes one loop of several steps, but only if that can't show:

```jez
fn main(): Unit = {
  vl all = Vector(1, 0).map(x => 10 / x).map(x => Array(1)[x])
  print(all.size)
}
```

```text title="The program stops"
test.jez:2:34: division by zero
```

So this stops at the `0`, and not at the index 10 that the second step has for the first element.

With `lazy`, each element goes through all steps before the next one starts. Nothing runs before something needs the elements, and `take` leaves out the rest:

```jez
print(Vector(1, 2, 3).lazy.map(x => { print("first $x"); x }).map(x => x * 10).take(1).toVector)
```

```text title="Output"
first 1
Vector(10)
```

`parallel` calls its function in any order and on several threads. So that function can't change anything outside of it. If it fails for several elements, the message can be about any of them.

## When a program stops

A mistake such as an index out of range ends the program at once, with status 1. What was printed before is there. Nothing after it runs, in no `Future` either. Errors that a program should handle are values, a [`Result`](/jez/language/errors/).

A `Future` can start before or after the next line of the one that made it. When it is [cancelled](/jez/library/concurrency/), it ends where it waits, and nowhere else.

## When data is freed

- A value lives at least until the end of the block of each variable that holds it. Only [`weak`](/jez/language/memory/#objects-that-refer-to-each-other) fields and the end of a `Future`, a file or a connection can show that.
- Data that nothing else can observe may be freed or used again earlier.
- Objects that refer to each other in a circle are never freed, unless one direction is `weak`.
