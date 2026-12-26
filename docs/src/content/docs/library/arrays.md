---
title: Arrays
description: Creating, reading, changing and comparing arrays.
---

An `Array` has a fixed size, and its elements can be changed. They are next to each other in memory.

## Creating an array

```jez
print(Array(1, 2, 3))
print(Array.fill(3, "x"))
print(Array.tabulate(5) { i => i * i })
```

```text title="Output"
Array(1, 2, 3)
Array(x, x, x)
Array(0, 1, 4, 9, 16)
```

`Array.fill` works out its second argument again for each element, so the rows of this grid are separate arrays:

```jez
vl grid = Array.fill(2, Array.fill(3, 0))
grid[1][0] = 7
print(grid)
```

```text title="Output"
Array(Array(0, 0, 0), Array(7, 0, 0))
```

## Reading and changing

The first element has the index 0. `size` is the number of elements.

```jez
vl xs = Array(10, 20, 30)
xs[0] += 5
print(xs[0])
print(xs[xs.size - 1])
```

```text title="Output"
15
30
```

An index that doesn't exist always stops the program, in release builds too:

```jez
fn main(): Unit = {
  vl xs = Array(10, 20, 30)
  print(xs[3])
}
```

```text title="The program stops"
test.jez:3:9: there is no element 3, because the size is 3
```

## Comparing

`==` compares the content.

```jez
print(Array(1, 2) == Array(1, 2))
```

```text title="Output"
true
```

## Methods and slices

Arrays have the methods that all [collections](/jez/library/collections/#methods) share, and [slices](/jez/library/collections/#indexes-and-slices). Both give a new array.

```jez
vl xs = Array(3, 1, 2)
print(xs.sorted)
print(xs.map(_ * 10))
print(xs[1:])
```

```text title="Output"
Array(1, 2, 3)
Array(30, 10, 20)
Array(1, 2)
```

## All functions

The API has everything about [`Array`](/jez/api/jez/array/).
