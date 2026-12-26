---
title: Collections
description: Lists, vectors, maps and sets.
---

## Which one to use

| Can't be changed | Changeable | Good at |
| --- | --- | --- |
| `List` | `MtList` | Adding and removing at the front. It is a linked list. |
| `Vector` | `MtVector` | Fast `xs[i]`. An `MtVector` can also grow. |
| `Map` | `MtMap` | Finding a value by its key |
| `Set` | `MtSet` | Checking whether something is in it |
| [`SortedMap`](#sorted-maps-and-sets) | | The same as `Map`, with the keys in order |
| [`SortedSet`](#sorted-maps-and-sets) | | The same as `Set`, with the elements in order |
| | [`MtPriorityQueue`](#priority-queues) | Taking out the smallest element again and again |
| | [`Array`](/jez/library/arrays/) | Fast `xs[i]`, with a fixed size |

For tables of records, see [Datasets](/jez/library/datasets/). [More collections](/jez/library/more-collections/), such as `Counter`, need an import.

`Map` and `Set` promise no order. That lets them be as fast as possible. If you need an order, use `SortedMap` and `SortedSet`.

## Lists

`::` puts an element in front of a list, and `Nil` is the empty list. Both work in patterns too.

```jez
fn sum(xs: List[Int]): Int = xs match {
  case head :: tail => head + sum(tail)
  case Nil          => 0
}

fn main(): Unit = print(sum(0 :: List(1, 2, 3)))
```

```text title="Output"
6
```

`xs[i]` works on a list too, but has to walk to the element.

## Maps

```jez
vl ages = Map("Ann" -> 31, "Bob" -> 25)
print(ages["Ann"])
print(ages.get("Eve"))
print(ages.removed("Bob").updated("Ann", 32))

mt sum = 0
for ((name, age) : ages) sum += age
print(sum)
```

```text title="Output"
31
None
Map(Ann -> 32)
56
```

`ages["Eve"]` stops the program if the key is missing. `ages.get("Eve")` gives an `Int+`.

Map keys and set elements treat all `NaN` values of the same type as equal. This also applies when comparing the contents of collections and the fields of records and enums with generated equality. The numbers `0.0` and `-0.0` have the same key. Comparing two floating-point numbers directly still gives `false` for `NaN == NaN`.

`ages.keys` gives a `Set`, and `ages.values` gives a `Vector`. Methods such as `map` go through pairs, and a lambda can name both values of a pair:

```jez
vl ages = Map("Ann" -> 31)
print(ages.keys)
print(ages.values)
print(ages.map((name, age) => (name, age + 1)))
print(ages.map((name, age) => "$name is $age"))
```

```text title="Output"
Set(Ann)
Vector(31)
Map(Ann -> 32)
Vector(Ann is 31)
```

`map` on a map gives a map if the results are pairs, and a `Vector` otherwise.

## Sorted maps and sets

A `SortedMap` works like a `Map` and keeps its keys in order. It can also look for what is near a key:

```jez
vl prices = SortedMap(100 -> "bronze", 500 -> "gold", 250 -> "silver")
print(prices)
print(prices.atOrBefore(300))
print(prices.from(250))
print(prices.updated(1000, "platinum").last)
```

```text title="Output"
SortedMap(100 -> bronze, 250 -> silver, 500 -> gold)
Some((250, silver))
SortedMap(250 -> silver, 500 -> gold)
(1000, platinum)
```

A `SortedSet` does the same for single elements:

```jez
vl primes = SortedSet(7, 2, 5, 3)
print(primes)
print(primes.atOrAfter(4))
print(primes.rank(5))
print(primes.elementAt(-1))
```

```text title="Output"
SortedSet(2, 3, 5, 7)
Some(5)
2
7
```

The keys can be whatever `sorted` can sort: numbers, characters, strings, types that extend `Ordered`, and tuples of these. Two keys count as the same if neither comes before the other.

| Method | Result |
| --- | --- |
| `from(key)`, `until(key)` | The part that starts at a key, or ends before it |
| `between(start, end)` | The part from `start` up to `end`, without `end` |
| `atOrBefore(key)`, `atOrAfter(key)` | The nearest entry in each direction, as an optional |
| `rank(key)` | How many keys come before this one |
| `entryAt(index)`, or `elementAt(index)` for a set | The entry at a position. Negative indexes count from the end. |
| `head`, `last` | The first and the last entry |

`filter`, `partition`, `take` and `drop` give a sorted collection again. `map`, `reversed` and `sorted` give a `Vector`, because their results can have any order. `toSortedMap` and `toSortedSet` convert other collections.

Finding, adding and removing take 5 to 10 times as long as with a `Map`, so use one only if you need the order. Keeping many versions is much faster, though: `updated` copies only a small part of a `SortedMap` if something still uses the old version, but all of a `Map`.

## Adding and joining

`+` joins two collections. `append` gives a new collection with one more element. A set can also drop one with `removed`. The old collection stays as it is, so `xs.append(4)` on a line of its own is an error: nothing would use the result.

```jez
vl xs = Vector(1, 2) + Vector(3)
print(xs.append(4))
print(Set(7, 8).removed(7))
```

```text title="Output"
Vector(1, 2, 3, 4)
Set(8)
```

Sets can be compared with any other collection:

```jez
vl even = Set(2, 4, 6)
print(even.intersect(List(1, 2, 3)))
print(even.diff(List(2, 4)))
print(even.isSubsetOf(1 to 6))
```

```text title="Output"
Set(2)
Set(6)
true
```

## Changing a collection

The `Mt` collections change in place with `add`, `insert`, `remove`, `removeAt` and `clear`.

```jez
vl xs = MtVector(1, 2)
xs.add(5)
xs.insert(0, 9)
print(xs)
xs.remove(5)
xs.removeAt(0)
print(xs)
xs.clear()
print(xs)
```

```text title="Output"
MtVector(9, 1, 2, 5)
MtVector(1, 2)
MtVector()
```

An `MtMap` changes with `ages["Ann"] = 32`. `append` makes a new collection here too.

## Priority queues

An `MtPriorityQueue` gives its elements back in order, the smallest first. Give it a function to say what decides the order, as for `sorted`, and `reverse = true` to get the largest first.

```jez
record Task(name: String, due: Int)

fn main(): Unit = {
  vl tasks = MtPriorityQueue[Task](_.due)
  tasks.add(Task("Write", 3))
  tasks.add(Task("Plan", 1))
  tasks.add(Task("Publish", 7))
  print(tasks.head)
  print(tasks.removeHead())
  print(tasks.removeHead())
  print(tasks.size)
}
```

```text title="Output"
Task(Plan, 1)
Task(Plan, 1)
Task(Write, 3)
1
```

`removeHead()` stops the program if the queue is empty, while `removeHeadOption()` gives an optional.

Elements with the same priority come out in no particular order, and `for` and `print` promise no order either. Methods such as `map` and `filter` give a `Vector`. Two priority queues can't be compared with `==`.

## Methods

The names are Scala's, with a few exceptions: `reversed` stands for `reverse`, `join` for `mkString`, and `sorted` also does the job of `sortBy`.

| For | Methods |
| --- | --- |
| Going through | `map`, `flatMap`, `filter`, `foreach`, `foldLeft`, `reduce` |
| Asking | `exists`, `forall`, `find`, `count`, `contains`, `indexOf`, `size`, `isEmpty`, `nonEmpty` |
| Taking a part | `head`, `last`, `tail`, `take`, `drop`, `takeWhile`, `dropWhile` |
| Rearranging | `reversed`, `sorted`, `distinct`, `zip`, `zipWithIndex`, `partition`, `groupBy`, `updated` |
| Summing up | `sum`, `min`, `max`, `join` |
| Converting | `toList`, `toVector`, `toArray`, `toSet`, `toMap`, `toSortedSet`, `toSortedMap` |

`head`, `min` and `max` stop the program if the collection is empty. `headOption`, `minOption`, `maxOption`, `find` and `indexOf` give an optional instead, such as `Int+`.

### Indexes and slices

`[]` works as in Python. An index can count from the end, and a slice gives the same kind of collection. A slice that reaches past the end is cut short, while a single index that doesn't exist stops the program.

```jez
vl xs = Vector(0, 1, 2, 3, 4)
print(xs[-1])
print(xs[1:4])
print(xs[:2])
print(xs[::2])
print(xs[::-1])
```

```text title="Output"
4
Vector(1, 2, 3)
Vector(0, 1)
Vector(0, 2, 4)
Vector(4, 3, 2, 1, 0)
```

`Map` and `Set` have no slices, because they have no order. `SortedMap` and `SortedSet` have `between`, `take` and `drop` instead, because `[]` stands for a key there.

### Sorting

`sorted` and `reversed` always give a new collection. `sorted` can take what to sort by, and `reverse = true` for the opposite order. Equal elements keep their order.

```jez
record Person(name: String, age: Int)

fn main(): Unit = {
  vl people = List(Person("Ann", 31), Person("Bob", 25))
  print(people.sorted(_.age))
  print(people.sorted(_.age, reverse = true))
}
```

```text title="Output"
List(Person(Bob, 25), Person(Ann, 31))
List(Person(Ann, 31), Person(Bob, 25))
```

### Chains

```jez
vl xs = List(1, 2, 3)
print(xs.map(_ * 2).filter(_ > 2))
```

```text title="Output"
List(4, 6)
```

Each step of a chain acts as if it runs right away.

The compiler turns `map`, `filter`, `flatMap`, `take`, `drop`, `takeWhile`, `dropWhile` and `zipWithIndex` and the method after them into one loop if nobody can notice. The same goes for `for (x : xs.map(f))`. Then a chain is about as fast as a loop that you write yourself, and it makes no collections in between. This works for functions that only calculate. A step that prints, changes something or uses a random number runs for all elements before the next step starts.

If an element can stop the program, for example with a division by zero, another element may now be the first to do that. The program still stops before anything else happens.

### Lazy chains

After `xs.lazy`, each step runs for one element after the other, and only when something needs that element. Use it to stop early, or for steps that print, change something or may fail:

```jez
fn load(id: Int): Int = { print("loading $id"); id * 100 }

fn main(): Unit = {
  vl found = Vector(1, 2, 3, 4).lazy.map(id => load(id)).find(_ > 100)
  print(found)
}
```

```text title="Output"
loading 1
loading 2
Some(200)
```

`map`, `filter`, `flatMap`, `take`, `drop`, `takeWhile`, `dropWhile`, `zip` and `zipWithIndex` give another `Lazy[T]`. For `zip`, the other collection has to be lazy too. All other methods run the steps, and those that give a collection give a `Vector`.

A `Lazy[T]` keeps its steps, not their results. If you use it twice, the steps run twice. Keep the results with `toVector` if you need them again.

An array's `lazy` takes a snapshot of its elements. Changing the array later leaves the snapshot alone. The elements themselves are shared. A `Future` can only use a lazy collection if its elements and the values captured by its steps can be shared.

It doesn't need to have an end. Three functions make one from nothing:

| Function | Elements |
| --- | --- |
| `Lazy.iterate(1, x => x * 2)` | The start, then what the function makes of the last one: 1, 2, 4, 8 |
| `Lazy.repeat(() => random.int(1 to 6))` | What the function gives each time |
| `Lazy.unfold(start, f)` | `f` takes a state and gives `Some((element, next state))`, or `None` at the end |

```jez
vl powers = Lazy.iterate(1, x => x * 2)
print(powers.filter(_ > 10).take(3).toVector)
print(powers.takeWhile(_ < 50).sum)
```

```text title="Output"
Vector(16, 32, 64)
63
```

Methods that need all elements, such as `size` or `sum`, never finish without an end. So use `take` or `takeWhile` first. There are no slices.

## All functions

The API has everything about [`Collection`](/jez/api/jez/collection/), [`List`](/jez/api/jez/list/), [`Vector`](/jez/api/jez/vector/), [`Map`](/jez/api/jez/map/) and [`Set`](/jez/api/jez/set/).
