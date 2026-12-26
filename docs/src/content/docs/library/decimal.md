---
title: Exact numbers
description: Decimal, for amounts of money and other numbers that must not be rounded by surprise.
---

A `Double` can't hold `0.1` exactly, so `0.1 + 0.2` isn't `0.3`. `Decimal` holds up to 38 digits exactly as they are written, and is made for money. It needs no import.

```jez
record Item(name: String, price: Decimal, count: Int)

fn main(): Unit = {
  print(0.1 + 0.2 == 0.3)
  print(Decimal("0.1") + Decimal("0.2") == Decimal("0.3"))

  vl items = Vector(Item("Lamp", Decimal("19.99"), 3), Item("Bulb", 4, 2))
  vl net = items.map(i => i.price * i.count).sum
  vl tax = (net * Decimal("0.23")).round(2)
  print("$net + $tax = ${net + tax}")
}
```

```text title="Output"
false
true
67.97 + 15.63 = 83.60
```

## Making one

| Written | Result |
| --- | --- |
| `Decimal("19.90")` | `19.90`. The compiler checks the text, so a mistake in it is an error before the program runs. |
| `Decimal(count)`, `count.toDecimal` | From a whole number |
| `text.toDecimal` | `Some(...)`, or `None` if the text isn't a number with up to 38 digits |
| `Decimal.parse(text)` | The same as a `Result`, which says what is wrong |
| `0.1.toDecimal` | `0.1`, the number that the `Double` prints |

Where a `Decimal` is needed, a written whole number becomes one, as in `Item("Bulb", 4, 2)`. A number with a point doesn't, because `0.10` is a `Double` in jez. The compiler then says to write `Decimal("0.10")`.

The digits stay as they are, so `19.90` prints with its zero. `Decimal("1.0") == Decimal("1.00")` is still true, and both are the same key in a `Map`.

## Calculating

`+`, `-`, `*`, `/`, `%` and comparisons work between two of them, and between one and a whole number: `price * 3`, `1 - rate`, `price > 100`. With a `Double`, one of the two has to be converted first.

- `+`, `-`, `*` and `%` are exact, as long as the result has no more than 38 digits. After that, the last digits behind the point are rounded.
- `/` is exact if the result has an end, as in `10 / 4`. Otherwise it has 38 digits.
- The program stops if the digits before the point alone are too many, or if it divides by 0. This is so in development and release builds.

Rounding goes to the closest number. If two are as close, it goes to the one with an even last digit, so that many roundings don't add up in one direction. All functions that round can take another `Rounding`:

```jez
fn main(): Unit = {
  vl price = Decimal("2.345")
  print(price.round(2))
  print(price.round(2, Rounding.HalfUp))
  print(Decimal(5).round(2))
  print(Decimal(1250).round(-2))
  print(Decimal(100) / 3)
  print(Decimal(100).divide(3, 2))
  print(Decimal(100).divide(3, 2, Rounding.Up))
}
```

```text title="Output"
2.34
2.35
5.00
1200
33.333333333333333333333333333333333333
33.33
33.34
```

| `Rounding` | Goes to | `2.5` | `-2.5` |
| --- | --- | --- | --- |
| `HalfEven` | The closest, or the even one | 2 | -2 |
| `HalfUp` | The closest, or away from 0 | 3 | -3 |
| `HalfDown` | The closest, or towards 0 | 2 | -2 |
| `Up` | Away from 0 | 3 | -3 |
| `Down` | Towards 0 | 2 | -2 |
| `Ceiling` | The larger one | 3 | -2 |
| `Floor` | The smaller one | 2 | -3 |

## Methods

| Method | Result |
| --- | --- |
| `round(scale, rounding)` | Exactly this many digits behind the point. Without arguments, a whole number. A negative `scale` rounds to tens, hundreds and so on. |
| `divide(other, scale, rounding)` | Divides and rounds in one step |
| `pow(exponent)` | A power with a whole exponent of 0 or more |
| `scale` | How many digits stand behind the point |
| `trimmed` | The same number without the zeros at the end of its fraction |
| `abs`, `sign`, `isZero`, `isNegative`, `isWhole` | What their names say |
| `toInt`, `toLong` | The whole part. The program stops if it doesn't fit. |
| `toDouble` | The closest `Double` |

`sum`, `min`, `max` and `sorted` work on collections of them. The functions of `jez.math` only take the basic types.

## In files

In JSON, YAML and HOCON, a `Decimal` is a number, and all of its digits are kept in both directions. In [Avro](/jez/library/avro/#types), its field needs `@decimal(10, 2)`. In a CSV file it is a column like other numbers, and `sum` and `avg` of a [Dataset](/jez/library/datasets/) give a `Decimal`.

```jez
import jez.json.{Json, toJson}

record Payment(id: Int, amount: Decimal)

fn main(): Unit = {
  print(Payment(1, Decimal("0.10")).toJson())
  print(Json.read[Payment]("{\"id\": 2, \"amount\": 12345678901234567890.10}"))
}
```

```text title="Output"
{"id":1,"amount":0.10}
Ok(Payment(2, 12345678901234567890.10))
```

- Many services send amounts as text, `"amount": "0.10"`. Use a field of the type `String` for these, and `toDecimal`.
- `Json.parse` keeps the value of a number, but not the zeros at its end. Read into a record if they matter.

## All functions

The API has everything about [`Decimal`](/jez/api/jez/decimal/).
