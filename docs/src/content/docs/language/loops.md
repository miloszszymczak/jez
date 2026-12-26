---
title: Loops and ranges
description: for, while, yield and ranges.
---

## `for`

`for` goes through a range, a [collection](/jez/library/collections/) or the characters of a string. `:` means "in".

```jez
for (i : 1 to 3) printch("$i ")
for (name : Array("Ann", "Bob")) printch("$name ")
for (c : "żółw") printch("$c ")
print()
```

```text title="Output"
1 2 3 Ann Bob ż ó ł w 
```

You can't write a type for the loop variable.

It takes several sources, separated by commas, and conditions:

```jez
for (x : 1 to 3, y : 1 to 3 if x < y) print("$x $y")
```

```text title="Output"
1 2
1 3
2 3
```

A pattern can take the elements apart:

```jez
record Point(x: Int, y: Int)

fn main(): Unit = for (Point(x, y) : Array(Point(1, 2), Point(3, 4))) print(x * y)
```

```text title="Output"
2
12
```

## `yield`

`yield` builds a new collection of the same kind as the one that the loop goes through.

```jez
vl xs = Array(1, 2, 3, 4)
print(for (x : xs if x > 2) yield x * 10)
```

```text title="Output"
Array(30, 40)
```

For a range, it gives a `Vector`:

```jez
vl squares = for (i : 1 to 3) yield i * i
print(squares)
```

```text title="Output"
Vector(1, 4, 9)
```

A loop can also go through [optionals and results](/jez/language/errors/#loops-over-optionals-and-results).

## Ranges

`to` includes the end and `until` doesn't. `by` sets the step.

```jez
for (i : 0 to 3) printch("$i ")
print()
for (i : 0 until 3) printch("$i ")
print()
for (i : 10 to 0 by -5) printch("$i ")
print()
```

```text title="Output"
0 1 2 3 
0 1 2 
10 5 0 
```

A range can be stored:

```jez
vl days = 1 to 7
mt sum = 0
for (day : days) sum += day
print(sum)
```

```text title="Output"
28
```

The numbers can also be of the type `Long`, as in `1L to 5000000000L`. With a name, that is a `LongRange`.

A range can contain more than 2,147,483,647 elements. Then `size` stops the program because the count doesn't fit in an `Int`. You can still go through the range with `for` or read a few elements with `lazy.take`.

`print` shows the numbers of a range, and `==` compares them:

```jez
print(1 to 3)
print((1 to 3) == (1 until 4))
```

```text title="Output"
Range(1, 2, 3)
true
```

## `while`

```jez
mt n = 100
while (n > 1) n /= 3
print(n)
```

```text title="Output"
1
```

## What is left out

There is no three-part `for` as in C, and no `break`, `continue` or early `return`.
