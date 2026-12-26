---
title: Streams
description: Values that arrive over time, with steps on them.
---

`Stream` from `jez.stream` is for values that come one after the other over time, such as the parts of a file that a client sends, messages, or the lines of a long answer. Steps such as `map` work on them while they arrive:

```jez
import jez.stream.*
import jez.time.*

fn price(item: String): Int = {
  sleep(5.milliseconds)
  item.size * 10
}

fn main(): Result[Unit, Error] = {
  vl items = Stream("tea", "coffee", "milk")
  items.mapParallel(8, item => "$item ${price(item)}").foreach(line => print(line))?
  Ok(())
}
```

```text title="Output"
tea 30
coffee 60
milk 40
```

The reader asks for each element, and every step asks the one before it. So a fast source can't fill the memory, and nothing is read that nobody wants. If the reader stops, everything behind it stops too.

A stream does nothing until one of the functions under [Reading](#reading) starts it. If two of them read the same stream, it runs twice.

## Where streams come from

| | |
| --- | --- |
| `Stream(1, 2, 3)`, `vector.toStream` | These values |
| `channel.toStream` | What arrives in a [channel](/jez/library/concurrency/#channels), until it is closed |
| `Stream.iterate(1, n => n * 2)` | 1, 2, 4 and so on, without an end |
| `Stream.ticks(1.seconds)` | 0, 1, 2 and so on, one each second |
| `Stream.from[Int] { out => … }` | What the function sends with `out.send(x)` |
| `Stream.failed[Int](error)` | Nothing but this error |
| `topic.stream` | What somebody sends to a [topic](#one-sender-many-readers) from now on |
| `request.stream`, `response.stream` | The body of a message in [HTTP](/jez/library/http/#bodies-as-streams) |

The function of `Stream.from` runs in a `Future` of its own. `out.send` waits until the reader has taken the element before, and `room = 100` behind the function lets that many wait. `out.fail(error)` ends the stream with an error.

## Steps

| | |
| --- | --- |
| `map`, `filter`, `take`, `drop`, `takeWhile`, `dropWhile`, `zip`, `zipWithIndex` | As for [collections](/jez/library/collections/) |
| `a + b` | All of `a`, and then `b` |
| `flatMap(f)` | `f` gives a stream for each element. They follow each other |
| `scan(0, f)` | The results so far, such as running sums |
| `tap(f)` | Calls `f` with each element that goes by |
| `grouped(100)` | Vectors with 100 elements |
| `groupedWithin(100, 1.seconds)` | The same, but no element waits longer than this for others |
| `throttle(100.milliseconds)` | At most one element in this time. The others wait |
| `lines()` | The lines of a text, for a `Stream[Bytes]` |

These do several things at once, in `Future`s:

| | |
| --- | --- |
| `mapParallel(8, f)` | Calls `f` for up to 8 elements at once. The results keep their order |
| `merge(others…)` | The elements of several streams, as they come |
| `ahead(100)` | Reads up to 100 elements before somebody asks for them |

Functions in steps can run in another `Future`. So they can't use changeable data from outside, and the compiler rejects that:

```jez
import jez.stream.*

fn main(): Unit = {
  vl seen = MtVector[Int]()
  print(Stream(1, 2).map(n => { seen.add(n); n }).toVector())
}
```

```text title="Compiler error"
test.jez:5:9: a step of a Stream can't use 'seen', because the content of MtVector[Int] can change
  print(Stream(1, 2).map(n => { seen.add(n); n }).toVector())
        ^
```

## Reading

| | |
| --- | --- |
| `s.foreach(f)` | Calls `f` with each element |
| `s.foldLeft(start, f)` | Puts all of them together |
| `s.toVector()` | All elements. The stream needs an end |
| `s.headOption()` | The first one, or `None`. It reads no further |

All of these give back a `Result`, because a stream can end with an error. The functions of `each` and `fold` run right here, so they can use everything. There is no `for` over a stream, because it would hide the error.

## Errors

The first error ends a stream. `tryMap` is a `map` whose function can fail:

```jez
import jez.stream.*

record Wrong(message: String) extends Error

fn half(n: Int): Result[Int, Error] = if (n % 2 == 0) Ok(n / 2) else Err(Wrong("$n is odd"))

fn main(): Unit = {
  vl halves = Stream(4, 6, 7, 8).tryMap(n => half(n))
  print(halves.toVector())
  print(halves.recover(e => Stream(0)).toVector())
}
```

```text title="Output"
Err(Wrong(7 is odd))
Ok(Vector(2, 3, 0))
```

| | |
| --- | --- |
| `tryMap(f)` | An `Err` from `f` ends the stream |
| `recover(e => other)` | Goes on with another stream after an error |
| `retry(3, 1.seconds)` | Starts again from the beginning, up to 3 times, and waits a second before each |
| `timeout(5.seconds)` | An error if an element takes longer |

`retry` doesn't take back what came before the error, so the reader can get the first elements again.

## One sender, many readers

A `Topic` sends each value to everyone who reads it at that time, such as all users in a chat:

```jez
import jez.stream.*
import jez.time.*

fn main(): Unit = {
  vl news = Topic[String]()
  vl readers = (1 to 2).toVector.map(i => Future { news.stream.toVector() })
  while (news.readers < 2) sleep(1.milliseconds)
  news.send("rain")
  news.send("sun")
  news.close()
  for (r : readers) print(r.await())
}
```

```text title="Output"
Ok(Vector(rain, sun))
Ok(Vector(rain, sun))
```

`send` never waits. If a reader has more than 100 values waiting, its stream ends with an error, so that a slow one neither holds up the others nor fills the memory. `Topic[String](room = 1000)` changes that number. Several `Future`s that send at the same time wait for each other, because only one at a time can put its value to the readers.

Whoever stops reading is forgotten: after the last element, an error, `take`, or the end of the `Future`. `news.readers` doesn't count them any more. What was still waiting for them is freed when somebody next uses the topic.

## Stream or Future

One result that takes a while is a `Future`, and a function that answers a request can simply wait: that blocks nobody else. A `Stream` pays if there are many values, if they don't fit into memory, or if they should go on to somebody before all of them are there.

## All functions

The API has everything about [`jez.stream`](/jez/api/jez.stream/).
