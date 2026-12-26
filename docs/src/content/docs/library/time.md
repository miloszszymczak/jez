---
title: Dates and time
description: Moments, dates, times, time zones, lengths of time and their formats.
---

`jez.time` has a type of its own for each kind of time, and the compiler keeps them apart:

| Type | What it is | Example |
| --- | --- | --- |
| `Instant` | A moment, the same for the whole world | `2026-12-24T17:30:00Z` |
| `Date` | A day in the calendar | `2026-12-24` |
| `Time` | A time of day | `18:30` |
| `DateTime` | Both, as on a clock on the wall. Without a zone, it isn't a certain moment. | `2026-12-24T18:30` |
| `Zoned` | A moment, as clocks in a time zone show it | `2026-12-24T18:30+01:00[Europe/Warsaw]` |
| `Duration` | An exact length | `PT1H30M` |
| `Period` | A length in months and days | `P1M3D` |

```jez
import jez.time.*

fn main(): Unit = {
  vl day = Date(2026, 12, 24)
  vl dinner = DateTime(day, Time(18, 30)).in(Zone("Europe/Warsaw"))
  print(dinner)
  print(dinner.in(Zone("America/New_York")).time)
  print(dinner + 90.minutes)
  print("${day.weekday}, ${day + 1.months}")
}
```

```text title="Output"
2026-12-24T18:30+01:00[Europe/Warsaw]
12:30
2026-12-24T20:00+01:00[Europe/Warsaw]
Thursday, 2027-01-24
```

All types count nanoseconds, and years go from -9999 to 9999. They can be compared and sorted, except for `Period`, and used as keys. Printing gives the forms of ISO 8601.

## Now

`Instant.now()` is the current moment. `Date.today()`, `DateTime.now()` and `Zoned.now()` use the time zone that the computer is set to, or another one: `Date.today(Zone("Asia/Tokyo"))`.

The computer can set its clock while a program runs, so measure with a `Stopwatch`, which never jumps:

```jez
import jez.time.*

fn main(): Unit = {
  vl watch = Stopwatch()
  sleep(20.milliseconds)
  print(watch.elapsed >= 20.milliseconds)
}
```

```text title="Output"
true
```

`watch.restart()` gives the time so far and starts again from zero. `sleep` waits at least as long as it is told.

## Lengths

A `Duration` is exact: `5.seconds`, `90.minutes`, `36.hours`, `1.5.hours`, and also `milliseconds`, `microseconds` and `nanoseconds`. A `Period` counts in the calendar: `3.days`, `2.weeks`, `1.months`, `1.years`. How long a month is depends on where it starts, and a day has 23 or 25 hours when clocks change.

```jez
import jez.time.*

fn main(): Unit = {
  print(Date(2026, 1, 31) + 1.months)
  print(Date(2026, 12, 24) - (1.years + 2.months + 3.days))
  print(DateTime(Date(2026, 1, 1), Time(8, 0)) + 36.hours)
  print(Time(18, 30) - Time(12, 0))
  print(90.minutes * 3)
}
```

```text title="Output"
2026-02-28
2025-10-21
2026-01-02T20:00
PT6H30M
PT4H30M
```

Months are added before days. A day that the new month doesn't have becomes its last one.

A `Date` only takes a `Period`, and an `Instant` or a `Time` only a `Duration`. `DateTime` and `Zoned` take both. Anything else is an error:

```jez
import jez.time.*

fn main(): Unit = print(Instant.now() + 1.months)
```

```text title="Compiler error"
test.jez:3:41: expected Duration, found Period
fn main(): Unit = print(Instant.now() + 1.months)
                                        ^
```

Between two dates, `daysUntil` gives a number and `until` a `Period`. Subtracting two values of any other type gives a `Duration`.

`toHours`, `toSeconds`, `toMilliseconds` and so on give the whole units in a `Duration`. `a.ratio(b)` says how many times `b` fits into `a`.

## Dates

```jez
import jez.time.*

fn main(): Unit = {
  vl day = Date(2026, 12, 24)
  print("${day.year} ${day.month} ${day.day} ${day.week}")
  print(day.until(Date(2028, 2, 29)))
  print(day.next(Weekday.Monday))
  print(day.lastOfMonth)
  print(day.datesUntil(Date(2026, 12, 27)))
}
```

```text title="Output"
2026 12 24 52
P1Y2M5D
2026-12-28
2026-12-31
Vector(2026-12-24, 2026-12-25, 2026-12-26)
```

There are also `weekday`, `dayOfYear`, `isLeapYear`, `daysInMonth`, `weekYear`, `firstOfMonth`, `previous`, `withYear`, `withMonth` and `withDay`. Weeks start on Monday, as in ISO 8601. `weekYear` is the year that the week belongs to, which can differ around New Year.

`floor` rounds down: `Time(18, 44).floor(15.minutes)` is `18:30`. `DateTime` and `Instant` have it too.

A date that doesn't exist stops the program. `Date.of` and `Time.of` give a `Result` instead, for numbers that come from outside:

```jez
import jez.time.*

fn main(): Unit = Date.of(2026, 2, 30) match {
  case Ok(day)  => print(day)
  case Err(error) => print(error.message)
}
```

```text title="Output"
February 2026 has 28 days, not 30
```

## Time zones

`Zone("Europe/Warsaw")` has the rules of a place, `Zone.utc` is UTC, `Zone("+02:00")` always has the same offset, and `Zone.system` is the zone of the computer. `Zone.of(name)` gives a `Result`.

In spring, clocks skip an hour, so some times don't exist. In autumn, an hour happens twice. `in` always finds a moment: a missing time moves forward by the length of the gap, and of two moments it takes the earlier one, or the later one with `later = true`. `inExactly` gives an error in both cases:

```jez
import jez.time.*

fn main(): Unit = {
  vl warsaw = Zone("Europe/Warsaw")
  vl missing = DateTime(Date(2026, 3, 29), Time(2, 30))
  vl double = DateTime(Date(2026, 10, 25), Time(2, 30))
  print(missing.in(warsaw))
  print(double.in(warsaw))
  print(double.in(warsaw, later = true))
  missing.inExactly(warsaw) match {
    case Ok(moment) => print(moment)
    case Err(error) => print(error.message)
  }
}
```

```text title="Output"
2026-03-29T03:30+02:00[Europe/Warsaw]
2026-10-25T02:30+02:00[Europe/Warsaw]
2026-10-25T02:30+01:00[Europe/Warsaw]
2026-03-29T02:30 doesn't exist in Europe/Warsaw
```

A `Period` keeps the time on the clock, and a `Duration` is exact. On the night when clocks change, that is not the same:

```jez
import jez.time.*

fn main(): Unit = {
  vl before = DateTime(Date(2026, 3, 28), Time(12, 0)).in(Zone("Europe/Warsaw"))
  print(before + 1.days)
  print(before + 24.hours)
}
```

```text title="Output"
2026-03-29T12:00+02:00[Europe/Warsaw]
2026-03-29T13:00+02:00[Europe/Warsaw]
```

`date.startIn(zone)` and `zoned.startOfDay` give the first moment of a day, which isn't always midnight. `zone.nextChange(instant)` tells when clocks are turned next, and `zone.isSummerTime(instant)` and `zone.offset(instant)` what they show.

Governments change these rules several times a year. Programs use the rules of the system, so they get such changes with its updates. If the system has none, they use a copy inside the program. It takes about 220 KB, and only programs that use zones have it.

## Reading and formatting

`parse` gives a `Result`. Without a pattern it reads the forms of ISO 8601, which are also what is printed:

```jez
import jez.time.*

fn show[T](result: Result[T, Error]): Unit = result match {
  case Ok(value)  => print(value)
  case Err(error) => print(error.message)
}

fn main(): Unit = {
  show(Instant.parse("2026-12-24T18:30:00+01:00"))
  show(Duration.parse("PT1H30M"))
  show(Date.parse("24.12.2026", "dd.MM.yyyy"))
  show(Date.parse("2026-02-29"))
  print(Date(2026, 12, 24).format("EEEE, d MMMM yyyy"))
}
```

```text title="Output"
2026-12-24T17:30:00Z
PT1H30M
2026-12-24
'2026-02-29' is wrong: February 2026 has 28 days, not 29
Thursday, 24 December 2026
```

Patterns use the letters of Java:

| Letters | Meaning | Example |
| --- | --- | --- |
| `yyyy`, `yy` | Year | `2026`, `26` |
| `MMMM`, `MMM`, `MM`, `M` | Month | `December`, `Dec`, `12`, `12` |
| `dd`, `d` | Day | `04`, `4` |
| `EEEE`, `EEE` | Weekday | `Thursday`, `Thu` |
| `HH`, `H` | Hour from 0 to 23 | `08`, `8` |
| `hh`, `h` and `a` | Hour from 1 to 12, and the half of the day | `08`, `8`, `PM` |
| `mm`, `ss` | Minute and second | `30`, `05` |
| `SSS` | Fraction of the second, with 1 to 9 digits | `250` |
| `xxx`, `xx`, `x` | Offset | `+01:00`, `+0100`, `+01` |
| `XXX`, `XX`, `X` | The same, but `Z` for UTC | `Z` |
| `VV` | Zone | `Europe/Warsaw` |
| `z` | Short name of the offset, only for `format` | `CET` |

Other letters go in single quotes, as in `"HH 'o''clock'"`. The compiler checks a pattern that is written in the call, so mistakes such as `YYYY` or a missing month are found before the program runs:

```jez
import jez.time.*

fn main(): Unit = print(Date(2026, 12, 24).format("YYYY-MM-dd"))
```

```text title="Compiler error"
test.jez:3:51: 'Y' has no meaning in a pattern. Write 'y' for the year
fn main(): Unit = print(Date(2026, 12, 24).format("YYYY-MM-dd"))
                                                  ^
```

### Other languages

Names of months and days are in English. For another language, pass a `Names` with its words:

```jez
import jez.time.*

fn main(): Unit = {
  vl polish = Names(months = Vector(
    "stycznia", "lutego", "marca", "kwietnia", "maja", "czerwca",
    "lipca", "sierpnia", "września", "października", "listopada", "grudnia"
  ))
  print(Date(2026, 12, 24).format("d MMMM yyyy", polish))
}
```

```text title="Output"
24 grudnia 2026
```

The other fields are `shortMonths`, `weekdays`, `shortWeekdays` and `halves`.

## All functions

The API has everything about [`jez.time`](/jez/api/jez.time/).
