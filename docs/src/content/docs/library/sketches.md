---
title: Sketches
description: Estimates in little memory, for more values than fit in it.
---

A sketch answers one question about many values without keeping them. The answer is an estimate, but the sketch stays small, no matter how many values you add. `jez.sketches` has five of them:

| Type | Question | Memory | Error |
| --- | --- | --- | --- |
| `HyperLogLog` | How many different values are there? | 16 KB | About 0.8%, rarely more than 2.5% |
| `Quantiles` | What is the median, or the 99th percentile? | About 1,000 values | About 0.5% of the positions, rarely more than 1.5% |
| `HeavyHitters` | Which values are the most frequent? | Up to 2,000 values with their counts | At most 0.1% of the number of values |
| `BloomFilter` | Has this value been added? | 1.2 bytes for each value | 1% wrong "yes", never a wrong "no" |
| `Sample` | What does a typical part look like? | The size that you choose | None. Each value has the same chance |

All of them have `from`, `add` and `+`:

```jez
import jez.sketches.*

fn main(): Unit = {
  mt visitors = HyperLogLog[String]()
  for (i : 0 until 1000) visitors = visitors.add("user ${i % 400}")
  print(visitors.count)

  vl monday = HyperLogLog.from(List("Anna", "Ben"))
  vl tuesday = HyperLogLog.from(List("Ben", "Cleo"))
  print((monday + tuesday).count)
}
```

```text title="Output"
400
3
```

`add` gives a new sketch, like `add` of a `Counter`. If nothing else uses the old one, that happens in place, so it stays fast. `+` joins two sketches, for example from several files or threads. Both need the same size.

For small amounts, answers are exact: up to 512 different values in a `HyperLogLog`, 199 values in `Quantiles`, and 2,000 different values in `HeavyHitters`.

## Different values

`HyperLogLog[T](precision = 14)` uses 2^precision bytes, with a precision from 4 to 18. One step more doubles the memory and makes the error 1.4 times smaller. The values need the same as keys of a `Map`, and they can't be objects of a class.

## Quantiles

```jez
import jez.sketches.*

fn main(): Unit = {
  vl times = Quantiles.from(1 to 100)
  print("${times.quantile(0.5)} ${times.quantile(0.99)} ${times.quantile(1.0)}")
  print(times.rank(25))
}
```

```text title="Output"
50 99 100
0.25
```

`quantile` always gives one of the values. 0 and 1 give the exact smallest and largest one. `rank` goes the other way: which part of the values isn't larger than this one. This works for all types that have an order, also for `String`. A higher `precision` than 200 makes the error smaller and needs more memory, both in proportion.

## Frequent values

```jez
import jez.sketches.*

fn main(): Unit = {
  vl words = HeavyHitters.from("the cat and the dog and the bird".split(" "))
  print(words.top(2))
}
```

```text title="Output"
Vector((the, 3), (and, 2))
```

A count is never too low, and at most `error` too high. With `size = 1000`, every value that makes up more than 0.1% of all is there. `add(value, times = 5L)` adds one several times.

## Filters

```jez
import jez.sketches.*

fn main(): Unit = {
  vl known = BloomFilter[String](expected = 1000000, errors = 0.01).add("anna@example.com")
  print(known.mayContain("anna@example.com"))
}
```

```text title="Output"
true
```

Use it to skip slow work, such as looking for a value in a file that doesn't have it. If `mayContain` is `false`, the value was never added. With more values than `expected`, there are more errors than `errors`.

## Samples

`Sample[T](size)` keeps some of the values, each one with the same chance. `values` gives them in no special order. With a `seed`, the same values give the same sample.

## In a Dataset

[Datasets](/jez/library/datasets/) have these estimates in `agg` and with a window, without an import:

```jez
record Visit(page: String, user: Int, ms: Double)

fn main(): Unit = {
  vl visits = List(Visit("home", 1, 20.0), Visit("home", 2, 35.0), Visit("shop", 1, 90.0)).toDataset
  print(visits.groupBy(page).agg(page, approxCountDistinct(user), approxQuantile(ms, 0.5), approxTop(user, 1)).sorted(page))
}
```

```text title="Output"
Dataset((home, 2, 20.0, Vector((1, 1))), (shop, 1, 90.0, Vector((1, 1))))
```

## All functions

The API has everything about [`jez.sketches`](/jez/api/jez.sketches/).
