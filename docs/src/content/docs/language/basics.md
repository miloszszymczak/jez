---
title: Basics
description: Values, variables, blocks, numbers and conditions in jez.
---

## Values and variables

`vl` defines a value, which can't be reassigned. `mt` defines a variable, which can.

```jez
vl name = "jez"
mt count = 1
count = 5
count += 1
print("$name $count")
```

```text title="Output"
jez 6
```

`+=`, `-=`, `*=`, `/=` and `%=` change a variable. There is no `count++`.

The type is worked out from the value, or you write it after a colon:

```jez
vl price: Double = 5
print(price)
```

```text title="Output"
5.0
```

`vl` protects only the name. Arrays and objects of a class are shared, and their content can change through a `vl`:

```jez
vl xs = Array(1, 2)
vl same = xs
xs[0] = 5
print(same)
```

```text title="Output"
Array(5, 2)
```

### Names in backticks

A name in backticks can be a word of the language, or have a `-` or a space in it. This helps with names that come from somewhere else, such as the fields of a file:

```jez
import jez.json.toJson

record Item(`type`: String, `unit-price`: Double)

fn main(): Unit = print(Item("tea", 2.5).toJson())
```

```text title="Output"
{"type":"tea","unit-price":2.5}
```

## Blocks and lines

Braces group code, and indentation has no meaning. The last expression in a block is its value.

```jez
vl area = {
  vl width = 3
  vl height = 4
  width * height
}
print(area)
```

```text title="Output"
12
```

You can leave the braces out around a single expression and in the body of a `case`.

A new line ends a statement, unless the line is clearly unfinished, for example because it ends in `+`. A line that starts with `.` or `else` continues the one before. `;` separates statements on one line.

## Comments

```jez
// The rest of this line is a comment.
/* This one can take
   several lines. */
print("done")
```

```text title="Output"
done
```

## Conditions

The condition is in parentheses. `if` gives a value.

```jez
vl points = 72
vl grade = if (points > 90) "great" else if (points > 50) "good" else "try again"
print(grade)
```

```text title="Output"
good
```

## Numbers

`Int` has 32 bits and `Long` has 64. `ULong` also has 64, but no numbers below 0. `Float` and `Double` are for decimals. For amounts of money and other exact numbers, there is [`Decimal`](/jez/library/decimal/). Types that need less memory, such as `Byte`, are described [below](#small-numbers).

| Written | Type |
| --- | --- |
| `42`, `1_000`, `0xFF` | `Int` |
| `5L` | `Long` |
| `1.5`, `1e9` | `Double` |
| `1.5f` | `Float` |

Written numbers adapt to the type that is needed, and so does a calculation made only of written numbers. A variable needs a conversion:

```jez
vl half: Double = 1 / 2
vl count = 3
print(half)
print(count.toDouble / 2)
print(count / 2)
```

```text title="Output"
0.5
1.5
1
```

The conversions are `toInt`, `toLong`, `toULong`, `toFloat`, `toDouble`, and those to the [small types](#small-numbers), such as `toByte`.

A whole number that gets too big stops the program in a development build and wraps around in a release build. Dividing a whole number by zero always stops it:

```jez
fn share(sweets: Int, children: Int): Int = sweets / children

fn main(): Unit = print(share(10, 0))
```

```text title="The program stops"
test.jez:1:45: division by zero
```

Decimals print as in Scala:

```jez
print(2.0)
print(1e10)
```

```text title="Output"
2.0
1.0E10
```

These rules hold in both kinds of builds:

- Two types in one calculation give the larger one: `Int` and `Long` make a `Long`, and `Int` and `Double` a `Double`.
- `/` drops the fraction, and `%` has the sign of the left number: `-7 / 2` is `-3`, and `-7 % 2` is `-1`.
- Shifts count modulo the size of the type, so `1 << 33` is `2`. `>>` keeps the sign, and `>>>` fills up with zeros.
- An index and the size of a collection are an `Int`, and an index out of range always stops the program.
- `Float`, `Double` and `Half` follow IEEE 754. They hold binary fractions, so `0.1 + 0.2` is `0.30000000000000004`. A result that is too big is `Infinity`, and `0.0 / 0.0` is `NaN`, for which `==` is always `false`.
- As the key of a map, in `distinct`, and inside records, enums and collections that are compared, `NaN` equals itself, and `0.0` equals `-0.0`.

Where a program needs one behavior in both builds, [`jez.math`](/jez/library/random-math/#results-that-are-too-big) has functions such as `wrappingAdd`, `checkedAdd` and `saturatingAdd`. The collections and packages of jez follow the same rules: `sum` stops a development build at the place of the call.

### Numbers without a sign

`ULong` goes from 0 to 18,446,744,073,709,551,615. It is for hashes, bits and numbers that other systems give out. It calculates as itself, and a result below 0 stops a development build:

```jez
vl largest: ULong = 0xFFFFFFFFFFFFFFFF
vl half = largest / 2
print(largest)
print(half + 1)
print(half < largest)
```

```text title="Output"
18446744073709551615
9223372036854775808
true
```

There is no `-x` for it, and a range such as `0 until n` needs an `Int` or a `Long`. For counting, `Long` is the better choice.

### Small numbers

Some types only store numbers. They save memory in arrays, collections and records, and fit what files and networks contain:

| Type | Values | Calculates as |
| --- | --- | --- |
| `Byte` | 0 to 255 | `Int` |
| `SByte` | -128 to 127 | `Int` |
| `Short` | -32,768 to 32,767 | `Int` |
| `UShort` | 0 to 65,535 | `Int` |
| `UInt` | 0 to 4,294,967,295 | `Long` |
| `Half` | decimals up to 65,504, with 3 to 4 digits | `Float` |

Calculations with them give the type in the last column, so `a - b` can go below 0:

```jez
vl level: Byte = 200
vl sum = level + level
print(sum)
print((sum / 2).toByte)
print(100 - level)
```

```text title="Output"
400
200
-100
```

A written number that doesn't fit is an error, such as `vl level: Byte = 300`. A conversion that doesn't fit stops a development build, like a calculation. In a release build, it keeps the lowest bits. To keep only these on purpose, write `(n & 255).toByte`.

Unlike in Scala and Java, a `Byte` has no sign. With hexadecimal digits, a type with a sign takes the bits as they are:

```jez
vl last: Byte = 0xFF
vl signed: SByte = 0xFF
vl color: UInt = 0xFF8800FF
print(last)
print(signed)
print(color >> 24)
```

```text title="Output"
255
-1
255
```

`Half` has 16 bits after the standard IEEE 754. It is common in models for machine learning, where a list of a million numbers matters more than their digits. A conversion of a larger number gives `Infinity`, as for `Float`. [`jez.math.vector`](/jez/library/random-math/) converts whole arrays at once.

```jez
vl weight: Half = 0.1
print(weight)
print(weight * 3)
print(1000.5.toHalf)
```

```text title="Output"
0.1
0.29992676
1000.5
```

A single variable isn't faster in a small type. Use `Int` unless there are many values.

## Operators

Operators and their order are the same as in Scala, so `0 until n + 1` means `0 until (n + 1)`. The bit operators `&`, `|`, `^`, `~`, `<<`, `>>` and `>>>` work only on whole numbers.

### Between

`x between a and b` tests a number against two bounds, which are included. A `-` behind a bound leaves it out. A `+` in front says that it is included, which is the same as no mark.

```jez
vl low = 20
vl age = 23
print(age between 20 and 23)
print(age between low and 23-)
print(age between low- and +age)
```

```text title="Output"
true
false
true
```

## Printing

`print` ends the line and `printch` doesn't. `print()` prints an empty line.

```jez
printch("a")
printch("b")
print("c")
```

```text title="Output"
abc
```

`"$name"` and `"${a + b}"` put values into a string. [Strings and characters](/jez/library/strings/) has more about them.

## Tuples

A tuple holds a few values of different types. Read it by index, or take it apart.

```jez
vl pair = (1, "one")
print(pair[0])

vl (id, name) = pair
print("$id is $name")
```

```text title="Output"
1
1 is one
```
