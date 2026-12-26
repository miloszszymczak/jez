---
title: Random numbers and math
description: Random numbers and mathematical functions.
---

## Math

`jez.math` has the usual functions and the constants `pi` and `e`:

```jez
import jez.math.*

fn main(): Unit = {
  print(sqrt(2))
  print(max(3, 5))
  print(gcd(12, 18))
  print(clamp(12, 0, 10))
}
```

```text title="Output"
1.4142135623730951
5
6
10
```

| Functions | Work with |
| --- | --- |
| `abs`, `sign`, `min`, `max`, `clamp` | Any number |
| `gcd`, `lcm` | `Int` and `Long` |
| `wrappingAdd`, `checkedAdd`, `saturatingAdd` and others for [results that are too big](#results-that-are-too-big) | `Int` and `Long` |
| `sqrt`, `cbrt`, `pow`, `hypot` | `Double` and `Float` |
| `exp`, `exp2`, `exp10`, `log`, `log2`, `log10` | `Double` and `Float` |
| `expm1`, `log1p`: `exp(x) - 1` and `log(1 + x)`, also precise for an `x` close to 0 | `Double` and `Float` |
| `sin`, `cos`, `tan`, `asin`, `acos`, `atan`, `atan2(y, x)`, `toRadians`, `toDegrees` | `Double` and `Float` |
| `sinpi`, `cospi`, `tanpi` | `Double` and `Float` |
| `sinh`, `cosh`, `tanh`, `asinh`, `acosh`, `atanh` | `Double` and `Float` |
| `floor`, `ceil`, `trunc`, `round` | `Double` and `Float` |
| `lerp(start, end, part)` | `Double` and `Float` |
| `erf`, `erfc`, `gamma`, `logGamma` | `Double` and `Float` |

The result has the type of the arguments, so `sqrt` of a `Float` is a `Float`. Only `round` always gives a `Long`. A whole number that isn't written out needs `.toDouble` first: `sqrt(n.toDouble)`.

### Rounding

`round` takes a half away from zero. `floor` goes down, `ceil` goes up, and `trunc` drops the fraction.

```jez
import jez.math.*

fn main(): Unit = {
  print("${round(2.5)} ${round(-2.5)}")
  print("${floor(-1.5)} ${ceil(-1.5)} ${trunc(-1.5)}")
}
```

```text title="Output"
3 -3
-2.0 -1.0 -1.0
```

A number that is too big for a `Long` becomes the closest `Long`.

### Angles in half turns

`sin(pi)` isn't quite 0, because a `Double` can't hold the exact pi. `sinpi`, `cospi` and `tanpi` take the angle in half turns instead, so 1 is 180 degrees:

```jez
import jez.math.*

fn main(): Unit = {
  print(sin(pi))
  print(sinpi(1))
}
```

```text title="Output"
1.2246467991473532E-16
0.0
```

### When there is no result

The program stops if a function has no result for a number:

```jez
import jez.math.*

fn main(): Unit = {
  vl area = -4.0
  print(sqrt(area))
}
```

```text title="The program stops"
test.jez:5:9: 'sqrt' has no result for -4.0
```

If an argument is already `NaN` (not a number), so is the result, also for `min` and `max`. Only `round` stops then, because a `Long` can't be `NaN`. `log(0)` is `-Infinity`.

`abs`, `gcd` and `lcm` can give a whole number that is too big. That works as in [other calculations](/jez/language/basics/): development builds stop, and release builds go on with a wrong number.

### Results that are too big

`+`, `-` and `*` stop a development build if the result doesn't fit into its type, and wrap around in a release build. These functions do the same in both. Each has a version with `Add`, `Subtract` and `Multiply`:

```jez
import jez.math.*

fn main(): Unit = {
  vl largest = 2147483647
  print(wrappingAdd(largest, 1))
  print(checkedAdd(largest, 1))
  print(checkedMultiply(6, 7))
  print(saturatingAdd(largest, 1))
}
```

```text title="Output"
-2147483648
None
Some(42)
2147483647
```

`wrapping…` keeps the lowest bits, `checked…` gives `None`, and `saturating…` the largest or smallest number of the type.

### Precision

Almost all functions give the number that is closest to the exact result, for `Double` and `Float`, so they give the same on every system. They come from [CORE-MATH](https://core-math.gitlabpages.inria.fr/).

Only `tan` of a `Double` comes from the system's C library, because the exact one takes about twice as long. Its last digit can differ between systems. `jez.math.precise` has all the functions that aren't simple instructions, from `cbrt` to `logGamma`, and there `tan` is exact too:

```jez
import jez.math.*
import jez.math.precise.tan

fn main(): Unit = print(tan(1) + sqrt(4))
```

```text title="Output"
3.5574077246549023
```

`import jez.math.precise.*` gives them all, for a program that must print the same everywhere.

## Math on whole arrays

`jez.math.vector` works on several numbers of an array at once, with the SIMD instructions of the processor. That is about 3 to 4 times as fast as calling a function for each number.

```jez
import jez.math.vector.*

fn main(): Unit = print(exp(Array(0.0, 1.0, 2.0)))
```

```text title="Output"
Array(1.0, 2.7182818284590455, 7.38905609893065)
```

| Functions | Result |
| --- | --- |
| `sqrt`, `exp`, `log`, `sin`, `cos`, `tanh` | A new array |
| `sum(xs)`, `dot(xs, ys)` | One number |
| `toHalves(xs)`, `toFloats(xs)` | An `Array[Half]` from an `Array[Float]`, and back |
| `sumHalves(xs)`, `dotHalves(xs, ys)` | A `Float` from arrays of `Half` |

They take an `Array` of `Double` or `Float`. The names are the same as in `jez.math`, so give them others if you need both:

```jez
import jez.math.sqrt
import jez.math.vector.{dot, sqrt as roots}

fn main(): Unit = {
  vl xs = Array(1.0, 4.0, 9.0)
  print(roots(xs))
  print(sqrt(dot(xs, xs)))
}
```

```text title="Output"
Array(1.0, 2.0, 3.0)
9.899494936611665
```

The price is a little precision: a `Double` can be one step of its last digit away from the closest result, and two steps for `tanh`. `sqrt` is exact. `sum` and `dot` round differently than adding from the first number to the last. The results are still the same on every system. The program stops if a number has no result, as in `jez.math`.

## Random numbers

`Random` is in the package `jez.random`. `Random.int` works right away, and gives other numbers each time the program runs. `Random(42)` always gives the same numbers in the same order, on every system, which helps in tests.

```jez
import jez.random.Random

fn main(): Unit = {
  vl dice = Random.int(1 to 6)
  print(dice >= 1 && dice <= 6)

  vl repeatable = Random(42)
  print(repeatable.int(1 to 6))
  print(repeatable.shuffled(List("a", "b", "c", "d")))
}
```

```text title="Output"
true
6
Vector(a, b, d, c)
```

Both have the same functions:

| Function | Result |
| --- | --- |
| `int(1 to 6)` | One number of a range |
| `long()` | Any `Long` |
| `double()`, `double(5, 10)` | A `Double` from 0 or the first number, and less than 1 or the second one |
| `bool()`, `bool(0.9)` | `true` with a chance of one half, or with the given one |
| `normal()`, `normal(100, 15)` | A normally distributed `Double`. Without arguments, the mean is 0 and the standard deviation is 1. |
| `pick(xs)` | One element of a collection |
| `shuffled(xs)` | A `Vector` with all elements in a random order |
| `sample(xs, 3)` | A `Vector` with some of the elements, each at most once |

The results are exactly even: no number of a range is more likely than another. The program stops if there is nothing to choose from, such as an empty range.

A `Random` that is passed to a function changes with each use, so two functions that share one get different numbers.

### The generator

The numbers come from ChaCha8, in the form that [Go uses too](https://c2sp.org/chacha8rand). It is a cipher, so nobody can work out the next numbers from earlier ones, and no statistical test is known to find a pattern. Generators such as xoshiro256++ are faster, but their next numbers can be worked out. The difference is about one nanosecond for each number.

A number from `Random(42)` is only as secret as its seed. For keys and passwords, use a library that is made for them.

## All functions

The API has everything about [`jez.math`](/jez/api/jez.math/), [`jez.math.vector`](/jez/api/jez.math.vector/), [`jez.math.precise`](/jez/api/jez.math.precise/) and [`jez.random`](/jez/api/jez.random/).
