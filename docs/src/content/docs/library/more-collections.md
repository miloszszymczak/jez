---
title: More collections
description: Collections for special jobs, in the package jez.collections.
---

These collections need an import from `jez.collections`. `for`, `size`, `foldLeft`, `exists` and most other methods work as for the [collections](/jez/library/collections/) that are always there. `map` gives a `Vector`.

| Type | Good at |
| --- | --- |
| `Counter` | Counting how often each value occurs |
| `MultiMap` | Keeping several values for each key |
| `BiMap` | Finding a value by its key, and a key by its value |
| `OrderedMap`, `OrderedSet` | Keeping the order in which something was added |
| `MtDeque` | Adding and removing at both ends |
| `MtKeyedQueue` | Taking out the smallest priority again and again, while priorities change |
| `MtLruCache` | Remembering what was used last, up to a limit |
| `MtDisjointSet` | Joining groups, and asking whether two elements are in the same one |
| `RangeSet` | Knowing which spans of time or numbers are taken, and which are free |
| `RangeMap` | Giving each span a value, such as a rate or a rule |
| `IntervalIndex` | Finding all entries at some point, when their spans can overlap |
| `BitSet` | Sets of small whole numbers, combined quickly |
| `PrefixMap` | Finding strings by how they start |

As everywhere in jez, only the types whose names start with `Mt` can change.

## Counters

A `Counter` tells how often each value occurs. `Counter.from` counts the elements of any collection:

```jez
import jez.collections.Counter

fn main(): Unit = {
  vl words = Counter.from("the cat and the dog and the bird".split(" "))
  print(words["the"])
  print(words["fish"])
  print(words.mostCommon(2))
}
```

```text title="Output"
3
0
Vector((the, 3), (and, 2))
```

A value that isn't there has the count 0, so `[]` never stops the program. If several values are equally common, `mostCommon` gives them in no particular order.

A `Counter` can't be changed. `add` gives a new one, which is as fast as changing it if nothing else uses the old one.

```jez
import jez.collections.Counter

fn main(): Unit = {
  mt stock = Counter[String]()
  stock = stock.add("apple", 5).add("pear")
  stock = stock.add("apple", -2)
  print(stock["apple"])
  print(stock.add("pear", -1))
  for ((fruit, count) : stock.filter((fruit, count) => count > 1)) print("$fruit: $count")
}
```

```text title="Output"
3
Counter(apple -> 3)
apple: 3
```

A value whose count becomes 0 is gone. Counts can also go below 0.

| Method | Result |
| --- | --- |
| `counter[value]` | The count of a value |
| `add(value)`, `add(value, times)` | With one more, or several |
| `removed(value)` | Without the value, whatever its count was |
| `mostCommon(n)` | The `n` most common values with their counts, the most common first |
| `total` | The sum of all counts. `size` is the number of different values. |
| `a + b`, `a - b` | The counts of both added or subtracted |
| `a.union(b)`, `a.intersect(b)` | The larger or the smaller count of each value |
| `keys`, `toMap` | The values as a `Set`, or with their counts as a `Map` |

## Several values for a key

A `MultiMap` keeps a `Vector` of values for each key, in the order in which they were added:

```jez
import jez.collections.MultiMap

fn main(): Unit = {
  vl courses = MultiMap[String, String]().add("Ann", "math").add("Bob", "art").add("Ann", "music")
  print(courses["Ann"])
  print(courses["Eve"])
  for ((name, course) : courses) print("$name: $course")
}
```

```text title="Output"
Vector(math, music)
Vector()
Ann: math
Ann: music
Bob: art
```

A key without values gives an empty `Vector`, so `[]` never stops the program. The same pair can be there several times.

| Method | Result |
| --- | --- |
| `MultiMap.from(pairs)` | A `MultiMap` with the pairs of any collection |
| `map[key]` | The values of a key |
| `add(key, value)` | With one more pair |
| `removed(key)` | Without all values of a key |
| `removedPair(key, value)` | Without one pair. If it is there several times, the first one goes. |
| `map + pairs` | With the pairs of another collection |
| `keys`, `toMap` | The keys as a `Set`, or a `Map` with a `Vector` for each key |

`size` is the number of pairs, not of keys. Like all collections without `Mt`, a `MultiMap` can't be changed, and its methods give a new one.

## Bidirectional maps

A `BiMap` is a map in which each value belongs to only one key. You can look up a value by its key, or a key by its value. `BiMap.from` takes the pairs of any collection:

```jez
import jez.collections.BiMap

fn main(): Unit = {
  vl codes = BiMap.from(List(("apple", 5), ("pear", 7)))
  print(codes["apple"])
  print(codes.keyOf(7))
  print(codes.keyOf(9))
  print(codes.inverse[7])
}
```

```text title="Output"
5
Some(pear)
None
pear
```

A `BiMap` can't be changed. `updated` and `removed` give a new map, as fast as changing it if nothing else uses the old one. Giving a key a new value frees its old value. Giving another key the same value stops the program. The same rules apply to the pairs given to `BiMap.from`.

```jez
import jez.collections.BiMap

fn main(): Unit = {
  mt codes = BiMap[String, Int]()
  codes = codes.updated("apple", 5).updated("pear", 7)
  codes = codes.updated("apple", 8).updated("plum", 5)
  print(codes)
  print(codes.removed("pear").keyOf(7))
}
```

```text title="Output"
BiMap(apple -> 8, pear -> 7, plum -> 5)
None
```

`inverse` swaps the keys and values without copying the map.

| Method | Result |
| --- | --- |
| `map[key]` | The value of a key. Stops the program if the key isn't there. |
| `get(key)`, `keyOf(value)` | The value of a key or the key of a value, as an optional |
| `contains(key)`, `containsValue(value)` | Whether the key or value is there |
| `updated(key, value)` | With the pair added or the key's value changed |
| `removed(key)` | Without the key and its value |
| `inverse` | A `BiMap` with the keys and values swapped |
| `keys`, `values` | The keys or values as a `Set` |
| `toMap` | The pairs as a `Map` |

## Ordered maps and sets

An `OrderedMap` keeps its pairs in the order in which the keys were added. `OrderedMap.from` takes the pairs of any collection. If a key occurs several times, its last value counts, at the place of its first pair.

```jez
import jez.collections.OrderedMap

fn main(): Unit = {
  mt stock = OrderedMap.from(List("apple" -> 5, "pear" -> 7, "apple" -> 3))
  print(stock)
  stock = stock.updated("plum", 2).removed("apple").updated("apple", 4)
  print(stock)
  print(stock.keys)
  print(stock.values)
}
```

```text title="Output"
OrderedMap(apple -> 3, pear -> 7)
OrderedMap(pear -> 7, plum -> 2, apple -> 4)
OrderedSet(pear, plum, apple)
Vector(7, 2, 4)
```

Giving a key a new value keeps its place. Removing it and adding it again puts it at the end. `OrderedMap[String, Int]()` makes an empty map. `updated` and `removed` give a new map, as fast as changing it if nothing else uses the old one.

An `OrderedSet` keeps its elements in the order in which they were added. Adding an element that is already there leaves its place unchanged. `OrderedSet[String]()` makes an empty set.

```jez
import jez.collections.OrderedSet

fn main(): Unit = {
  vl names = OrderedSet.from(List("Bob", "Ann", "Bob", "Cat"))
  print(names)
  print(names.append("Dan").removed("Ann").append("Ann"))
  print(names.intersect(List("Cat", "Bob")))
}
```

```text title="Output"
OrderedSet(Bob, Ann, Cat)
OrderedSet(Bob, Cat, Dan, Ann)
OrderedSet(Bob, Cat)
```

With either type, `head` and `last` give the first or the last element, and stop the program if it is empty. `headOption` gives the first element as an optional. `take` and `drop` count from the start. `filter` and `partition` keep the order and the kind of collection. The order also counts when two ordered maps or sets are compared with `==`.

| Method | Result |
| --- | --- |
| `map[key]` | The value of a key. Stops the program if the key isn't there. |
| `get(key)` | The value of a key, as an optional |
| `contains(key)`, `contains(value)` | Whether the key or element is there |
| `updated(key, value)` | With the pair added or the key's value changed |
| `append(pair)`, `append(value)` | With a pair or element added |
| `removed(key)`, `removed(value)` | Without the key or element |
| `map + pairs`, `set + values` | With the elements of another collection added |
| `set.intersect(values)`, `set.diff(values)` | With only the elements that are in the other collection, or only those that aren't |
| `set.isSubsetOf(values)` | Whether all elements of the set are in the other collection |
| `keys`, `values` | The keys of a map as an `OrderedSet`, or its values as a `Vector` |
| `toMap`, `toSet` | The pairs as a `Map`, or the elements as a `Set` |

## Deques

An `MtDeque` is a queue that can change at both ends. `add` adds at the end and `addFirst` adds at the start. `MtDeque.from` makes one from any collection:

```jez
import jez.collections.MtDeque

fn main(): Unit = {
  vl queue = MtDeque.from(List("Bob", "Cat"))
  queue.addFirst("Ann")
  queue.add("Dan")
  print(queue.removeHead())
  print(queue.removeLast())
  queue[-1] = "Eve"
  print(queue)
}
```

```text title="Output"
Ann
Dan
MtDeque(Bob, Eve)
```

Adding and removing at either end takes constant time on average. `head`, `last`, `size` and reading or changing an element by index take constant time. Negative indexes count from the end. A wrong index stops the program, as do `head` and `last` if the queue is empty.

You can set a limit on the number of elements. When the queue is full, adding at one end removes an element at the other end. The limit must be at least 1.

```jez
import jez.collections.MtDeque

fn main(): Unit = {
  vl recent = MtDeque[Int](limit = 2)
  for (i : 1 to 3) recent.add(i)
  print(recent)
  recent.addFirst(4)
  print(recent)
  recent.clear()
  print(recent.removeHeadOption())
}
```

```text title="Output"
MtDeque(2, 3)
MtDeque(4, 2)
None
```

| Method | Result |
| --- | --- |
| `add(value)`, `addFirst(value)` | Adds at the end or the start |
| `removeHead()`, `removeLast()` | Removes and gives the first or the last element. Stops the program if empty. |
| `removeHeadOption()`, `removeLastOption()` | The removed element as `Some`, or `None` if empty |
| `head`, `last`, `headOption` | The first or the last element, or the first as an optional value |
| `queue[index]`, `queue[index] = value` | Reads or changes an element by index |
| `clear()` | Removes all elements |
| `limit` | The maximum number of elements |

## Keyed priority queues

An `MtKeyedQueue` has a priority for each key. It gives the pair with the smallest priority first, and a key's priority can change. This is useful when finding the shortest paths in a graph.

```jez
import jez.collections.MtKeyedQueue

fn main(): Unit = {
  vl queue = MtKeyedQueue[String, Int]()
  queue["A"] = 10
  queue["B"] = 50
  queue["B"] = 1
  print(queue.head)
  print(queue.removeHead())
  print(queue.get("B"))
  print(queue)
}
```

```text title="Output"
(B, 1)
(B, 1)
None
MtKeyedQueue(A -> 10)
```

Use `reverse = true` to get the largest priority first. Pairs with the same priority come in no particular order.

```jez
import jez.collections.MtKeyedQueue

fn main(): Unit = {
  vl queue = MtKeyedQueue[String, Int](reverse = true)
  queue["A"] = 10
  queue["B"] = 50
  queue["C"] = 100
  queue.remove("C")
  while (queue.nonEmpty) print(queue.removeHead())
  print(queue.headOption)
}
```

```text title="Output"
(B, 50)
(A, 10)
None
```

Looking up a key and reading the head take constant time on average. Adding a key, changing its priority or removing it takes logarithmic time on average. A `for` loop gives all pairs in no particular order.

| Method | Result |
| --- | --- |
| `queue[key]`, `get(key)` | The priority of a key. `[]` stops the program if the key isn't there, and `get` gives `None`. |
| `queue[key] = priority` | Adds a key or changes its priority |
| `contains(key)` | Whether the key is there |
| `remove(key)` | Removes a key if it is there |
| `head`, `headOption` | The first pair, or the first pair as an optional value |
| `removeHead()`, `removeHeadOption()` | Removes and gives the first pair, or `None` if empty for the optional method |
| `clear()` | Removes all pairs |

`head` and `removeHead()` stop the program if the queue is empty. `size` is the number of keys.

## Caches

An `MtLruCache` is a map with a limit on the number of entries. When it is full, a new key replaces the key that was used least recently. The capacity must be at least 1.

```jez
import jez.collections.MtLruCache

fn main(): Unit = {
  vl cache = MtLruCache[String, Int](2)
  cache["a"] = 1
  cache["b"] = 2
  print(cache["a"])
  cache["c"] = 3
  print(cache)
  print(cache.get("b"))
}
```

```text title="Output"
1
MtLruCache(a -> 1, c -> 3)
None
```

Reading or changing an entry makes it the most recently used one. `contains`, printing and going through the cache leave the order alone. `for` goes from the least to the most recently used entry.

`getOrAdd` makes a value only if the key isn't there. The function can itself use the cache:

```jez
import jez.collections.MtLruCache

fn fib(cache: MtLruCache[Int, Long], n: Int): Long =
  if (n < 2) n.toLong else cache.getOrAdd(n, () => fib(cache, n - 1) + fib(cache, n - 2))

fn main(): Unit = {
  vl cache = MtLruCache[Int, Long](100)
  print(fib(cache, 40))
  print(cache.size)
}
```

```text title="Output"
102334155
39
```

| Method | Result |
| --- | --- |
| `cache[key]` | The value of a key. Stops the program if the key isn't there. |
| `cache[key] = value` | Adds or changes an entry |
| `get(key)` | The value of a key as an optional |
| `getOrAdd(key, make)` | The value of a key, or the result of `make()` added to the cache |
| `contains(key)` | Whether the key is there |
| `remove(key)` | Removes the key and its value |
| `clear()` | Removes all entries |
| `capacity` | The maximum number of entries |

## Disjoint sets

An `MtDisjointSet` keeps elements in groups that can be joined. Each element belongs to just one group. `MtDisjointSet.from` takes the elements of any collection, each in its own group:

```jez
import jez.collections.MtDisjointSet

fn main(): Unit = {
  vl friends = MtDisjointSet.from(List("Ann", "Bob", "Cat", "Dan"))
  friends.union("Ann", "Cat")
  friends.union("Dan", "Bob")
  print(friends.groups)
  print(friends.connected("Ann", "Cat"))
  print(friends.union("Cat", "Dan"))
  print(friends.union("Ann", "Bob"))
  print(friends.groups)
}
```

```text title="Output"
Vector(Vector(Ann, Cat), Vector(Bob, Dan))
true
true
false
Vector(Vector(Ann, Bob, Cat, Dan))
```

`union` adds either element if it isn't there. It gives `true` if it joined two different groups. `add` adds an element in its own group if it isn't there yet. Groups can grow but can't be split.

An element that isn't there behaves as if it were alone in its group when you ask about it. Asking adds nothing.

```jez
import jez.collections.MtDisjointSet

fn main(): Unit = {
  vl parts = MtDisjointSet[Int]()
  parts.union(1, 2)
  print(parts.representative(1) == parts.representative(2))
  print(parts.representative(9))
  print(parts.groupSize(9))
  print(parts.connected(9, 9))
  print(parts.size)
  print(parts.groupCount)
}
```

```text title="Output"
true
9
1
true
2
1
```

Going through the set gives the elements in the order in which they were added. `groups` also follows this order, both within each group and by the first element of each group. Joining groups and finding their representatives are fast even when the groups are large.

| Method | Result |
| --- | --- |
| `add(value)` | Adds an element alone in its group, if it isn't there |
| `union(a, b)` | Joins the groups, adding missing elements. Whether they were in different groups. |
| `connected(a, b)` | Whether both elements belong to the same group |
| `representative(value)` | The element that stands for the group, or the value itself if it isn't there |
| `groupSize(value)` | The number of elements in the group, 1 if the value isn't there |
| `groupCount` | The number of groups |
| `groups` | A `Vector` of the groups, each as a `Vector` |
| `clear()` | Removes all elements |

The representative of a group stays the same until the group is joined with another one. `size` and `groupCount` take constant time.

## Spans

A `Span` is everything from a start up to an end. The start belongs to it, and the end doesn't. So `Span(1, 4)` has 1, 2 and 3, and it touches `Span(4, 6)` without overlapping it. The ends can have any type with an order: numbers, strings, tuples or your own types with `Ordered`.

```jez
import jez.collections.Span

fn main(): Unit = {
  vl morning = Span(9, 12)
  print(morning.contains(9))
  print(morning.contains(12))
  print(morning.overlaps(Span(11, 14)))
  print(morning.overlaps(Span(12, 14)))
  vl Span(start, end) = morning
  print(end - start)
}
```

```text title="Output"
true
false
true
false
3
```

A span whose start and end are the same is empty. The collections below stop the program if a span ends before it starts:

```jez
import jez.collections.{Span, RangeSet}

fn main(): Unit = {
  vl booked = RangeSet[Int]()
  print(booked.append(Span(12, 9)))
}
```

```text title="The program stops"
test.jez:5:9: the end of a span can't come before its start
```

## Sets of spans

A `RangeSet` holds everything in some spans. Spans that overlap or touch become one, and removing something can cut a span in two:

```jez
import jez.collections.{Span, RangeSet}

fn main(): Unit = {
  vl booked = RangeSet.from(List(Span(9, 11), Span(10, 12), Span(14, 16)))
  print(booked)
  print(booked.contains(11))
  print(booked.gaps(Span(8, 18)))
  print(booked.overlaps(Span(12, 14)))
  print(booked.removed(Span(10, 11)))
}
```

```text title="Output"
RangeSet(Span(9, 12), Span(14, 16))
true
RangeSet(Span(8, 9), Span(12, 14), Span(16, 18))
false
RangeSet(Span(9, 10), Span(11, 12), Span(14, 16))
```

`for`, `size` and `map` go through the spans, in order. Finding, adding and removing take logarithmic time for each span that they touch.

| Method | Result |
| --- | --- |
| `contains(x)` | Whether something is in one of the spans |
| `spanAt(x)` | The span that something is in, as an optional |
| `covers(span)` | Whether all of a span is in the set |
| `overlaps(span)` | Whether any part of a span is in the set |
| `append(span)`, `removed(span)` | With or without everything in a span |
| `gaps(span)` | The parts of a span that are not in the set |
| `set + spans` | Everything in either one |
| `intersect(spans)`, `diff(spans)` | What is in both, or only in this set |
| `isSubsetOf(spans)` | Whether the other one has everything in this set |
| `headOption`, `last` | The first and the last span |

## Values for spans

A `RangeMap` has a value for each span. A new value replaces what was in its span:

```jez
import jez.collections.{Span, RangeMap}

fn main(): Unit = {
  vl prices = RangeMap[Int, String]().updated(Span(0, 24), "normal").updated(Span(1, 5), "low")
  print(prices[3])
  print(prices[5])
  print(prices.get(24))
  print(prices)
}
```

```text title="Output"
low
normal
None
RangeMap(Span(0, 1) -> normal, Span(1, 5) -> low, Span(5, 24) -> normal)
```

Two spans that touch stay separate, even if their values are equal.

| Method | Result |
| --- | --- |
| `map[x]`, `get(x)` | The value at some point. `[]` stops the program if there is none, and `get` gives an optional. |
| `contains(x)` | Whether there is a value |
| `spanAt(x)` | The span around a point that has the value, as an optional |
| `updated(span, value)`, `append(pair)` | With a value for everything in a span |
| `removed(span)` | Without the values in a span |
| `map + pairs` | With several spans and their values |
| `keys` | Where there are values, as a `RangeSet` |
| `values` | The values as a `Vector`, in the order of the spans |
| `headOption`, `last` | The first and the last span, with their values |

## Spans that overlap

An `IntervalIndex` has a span for each key. Unlike in the types above, the spans can overlap, and each one stays as it is:

```jez
import jez.collections.{Span, IntervalIndex}

fn main(): Unit = {
  vl meetings = IntervalIndex.from(List("review" -> Span(9, 11), "lunch" -> Span(12, 13), "call" -> Span(10, 12)))
  print(meetings.containing(10))
  print(meetings.overlapping(Span(11, 13)))
  print(meetings.updated("lunch", Span(13, 14)).overlapping(Span(12, 13)))
}
```

```text title="Output"
Vector((review, Span(9, 11)), (call, Span(10, 12)))
Vector((call, Span(10, 12)), (lunch, Span(12, 13)))
Vector()
```

The results are in the order of the starts. Of equal starts, the one that was added first comes first. An index finds a few spans among many without looking at all of them.

| Method | Result |
| --- | --- |
| `containing(x)` | The keys and spans at some point |
| `overlapping(span)` | The keys and spans that have something in common with a span |
| `index[key]`, `get(key)` | The span of a key. `[]` stops the program if the key isn't there, and `get` gives an optional. |
| `contains(key)` | Whether the key is there |
| `updated(key, span)`, `append(pair)` | With a key added or its span changed |
| `removed(key)` | Without the key |
| `index + pairs` | With several keys and their spans |
| `keys` | The keys as a `Set` |

## Sets of small numbers

A `BitSet` is a set of whole numbers from 0 on. It has a bit for each number up to the largest one, so it needs little memory and is much faster than a `Set[Int]` if the numbers are close together. A set with only the number 1,000,000 still needs 125 kB.

```jez
import jez.collections.BitSet

fn main(): Unit = {
  vl even = BitSet.from(0 to 10 by 2)
  vl small = BitSet.from(List(3, 1, 4, 2))
  print(small)
  print(even + small)
  print(even.intersect(small))
  print(even.diff(small).append(7))
}
```

```text title="Output"
BitSet(1, 2, 3, 4)
BitSet(0, 1, 2, 3, 4, 6, 8, 10)
BitSet(2, 4)
BitSet(0, 6, 7, 8, 10)
```

The numbers are always in order. Adding a negative number stops the program.

| Method | Result |
| --- | --- |
| `contains(number)` | Whether the number is there |
| `append(number)`, `removed(number)` | With or without a number |
| `set + other` | The numbers of both sets |
| `intersect(other)`, `diff(other)` | The numbers that are in both, or only in this set |
| `isSubsetOf(other)` | Whether the other set has all numbers of this one |
| `headOption`, `last` | The smallest and the largest number |

The other set has to be a `BitSet` too. `BitSet.from` makes one from any collection.

## Keys that start the same

A `PrefixMap` is a [sorted map](/jez/library/collections/#sorted-maps-and-sets) with strings as keys, which also finds them by how they start:

```jez
import jez.collections.PrefixMap

fn main(): Unit = {
  vl pages = PrefixMap.from(List("/" -> "home", "/docs" -> "manual", "/docs/api" -> "reference", "/blog" -> "news"))
  print(pages.startingWith("/docs"))
  print(pages.longestPrefixOf("/docs/start"))
  print(pages.longestPrefixOf("/about"))
  print(pages.longestPrefixOf("about"))
}
```

```text title="Output"
PrefixMap(/docs -> manual, /docs/api -> reference)
Some((/docs, manual))
Some((/, home))
None
```

`startingWith` suits completing what someone types, and `longestPrefixOf` suits choosing the most exact rule. Both compare characters, not words: `/docs` is also a prefix of `/docset`.

| Method | Result |
| --- | --- |
| `startingWith(prefix)` | The entries whose keys start with something, as a `PrefixMap` |
| `longestPrefixOf(text)` | The key and value of the longest key that a text starts with, as an optional |
| `map[key]`, `get(key)`, `contains(key)` | As for `Map` |
| `updated(key, value)`, `append(pair)`, `removed(key)`, `map + pairs` | As for `Map` |
| `keys`, `values` | The keys as a `SortedSet`, or the values as a `Vector` |
| `headOption`, `last` | The first and the last entry |
| `toSortedMap` | The same entries as a `SortedMap`, without copying them |

## All functions

The API has everything about [`jez.collections`](/jez/api/jez.collections/).
