---
title: Strings and characters
description: Building, reading and comparing text.
---

## Values in strings

`$name` and `${...}` work in every string. Write `\$` for a dollar sign.

```jez
vl name = "Ann"
vl price = 5
print("Hi $name, two cost \$${price * 2}")
```

```text title="Output"
Hi Ann, two cost $10
```

All values are worked out first, and then the text is put together. So a collection that changes on the way is shown with its latest content, wherever it stands in the string:

```jez
vl xs = MtVector(1, 2, 3)
print("$xs is left after taking out ${xs.removeAt(0)}")
```

```text title="Output"
MtVector(2, 3) is left after taking out 1
```

Special characters are written as in Scala: `\n`, `\t`, `\"`, `\\` and `\u0041`.

## Several lines

Strings in `"""` can take several lines. They drop the indentation that all lines share, and the first and last line breaks. A backslash in them is an ordinary character, except in `\$`.

```jez
vl poem = """
  Roses are red,
    C:\new is a folder.
  """
print(poem)
```

```text title="Output"
Roses are red,
  C:\new is a folder.
```

## Joining

`+` joins a string only with another string. For anything else, use `"$n"` or `n.toString`.

```jez
mt text = "one"
text += ", two"
text += ", " + 3.toString
print(text)
```

```text title="Output"
one, two, 3
```

Adding to the end of a string is fast, so long strings need no special builder.

## Characters

A string is stored as UTF-8. `size` counts whole characters, and `s[i]` is always a whole character, of the type `Char`. This is instant if the text is plain ASCII, and slower otherwise.

```jez
vl word = "żółw"
print(word.size)
print(word[1])
print(word[0] == 'ż')
print('a'.toInt)
```

```text title="Output"
4
ó
true
97
```

There is no arithmetic on characters, such as `c + 1`.

## Comparing

`==` compares the text. `<`, `<=`, `>` and `>=` follow the order of the characters' Unicode numbers.

```jez
print("jez" == "je" + "z")
print("abc" < "abd")
```

```text title="Output"
true
true
```

## Slices

`[]` works as in Python. An index can count from the end, and a slice gives a part of the string.

```jez
vl word = "żółw"
print(word[-1])
print(word[1:3])
print(word[::-1])
```

```text title="Output"
w
ół
włóż
```

## Methods

**On strings:** `toUpperCase`, `toLowerCase`, `trim`, `split`, `contains`, `startsWith`, `endsWith`, `indexOf`, `replace`, `take`, `drop`, `isEmpty`, `nonEmpty`, `map`, `filter`, `toInt`, `toLong`, `toDouble` and [`toDecimal`](/jez/library/decimal/).

- `split(",")` gives a `Vector`.
- `"42".toInt` gives an `Int+`, because the text may not be a number.
- `indexOf` gives an `Int+` too, which is `None` if the text isn't there.
- `map` gives a `String` if the lambda returns a character, and a `Vector` otherwise.

**On characters:** `isDigit`, `isLetter`, `isWhitespace`, `toUpper` and `toLower`. `65.toChar` turns a number into a character.

```jez
for (part : "a, b, c".split(",")) print(part.trim.toUpperCase)
```

```text title="Output"
A
B
C
```

```jez
print("42".toInt)
print("forty".toInt)
print('7'.isDigit)
print(65.toChar)
```

```text title="Output"
Some(42)
None
true
A
```

```jez
print("jez 1.0".filter(_.isDigit))
print("jez".map(_.toUpper))
print("abc".map(_.toInt))
```

```text title="Output"
10
JEZ
Vector(97, 98, 99)
```

## Bytes

`Bytes` is another name for `Vector[Byte]`, so all methods of a [`Vector`](/jez/library/collections/) work. A `Byte` goes from 0 to 255 and takes one byte of memory. A few methods are only for bytes:

```jez
vl bytes = "Zoë".toBytes
print(bytes)
print(bytes.toText)
print(bytes.toHex)
print(bytes.toBase64())
print(Bytes(1, 0xFF).toText.mapErr(_.message))
```

```text title="Output"
Vector(90, 111, 195, 171)
Ok(Zoë)
5a6fc3ab
Wm/Dqw==
Err(these bytes are not text in UTF-8)
```

- `toText` gives a [`Result`](/jez/language/errors/), because not all bytes are text in UTF-8.
- `toBase64(forUrl = true)` uses `-` and `_`, and leaves out `=` at the end, so the result can stand in an address.
- `Bytes.fromHex` and `Bytes.fromBase64` go the other way and give a `Result` too. `fromBase64` reads both forms.

[`File`](/jez/library/files/) reads and writes bytes.

## Input

`input` shows a question and reads a line. It gives a `String+`, which is `None` when the input has ended.

```jez
input("Name? ") match {
  case Some(name) => print("Hi $name")
  case None       => print("Bye")
}
```

```text title="Output"
Name? Bye
```

Here the input was empty. The question can be left out. The end of the line isn't part of the result. Bytes that aren't text in UTF-8 become `�`.

## All functions

The API has everything about [`String`](/jez/api/jez/string/) and [`Char`](/jez/api/jez/char/).
