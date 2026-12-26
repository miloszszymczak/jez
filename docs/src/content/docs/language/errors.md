---
title: Errors and missing values
description: Result, optional types and the ? operator.
---

There are no exceptions in jez, and there is no `null`. Bugs such as an index that doesn't exist stop the program.

## Missing values

`String+` is a type for a `String` that may be missing. It is what Scala writes as `Option[String]`. It is either `Some` with a value or `None`.

```jez
record User(name: String, email: String+)

fn main(): Unit = {
  vl user = User("Ann", Some("ann@example.com"))
  user.email match {
    case Some(email) => print(email)
    case None        => print("no email")
  }
}
```

```text title="Output"
ann@example.com
```

`?` takes the value out of a `Some`. If there is none, it ends the function, which then returns `None`:

```jez
record Address(city: String)
record User(name: String, address: Address+)

fn cityOf(user: User): String+ = {
  vl address = user.address?
  Some(address.city)
}

fn main(): Unit = {
  print(cityOf(User("Ann", Some(Address("Gdynia")))))
  print(cityOf(User("Bob", None)))
}
```

```text title="Output"
Some(Gdynia)
None
```

Optionals have these methods: `map`, `flatMap`, `filter`, `foreach`, `exists`, `forall`, `contains`, `isEmpty`, `nonEmpty`, `getOrElse`, `orElse` and `toResult`. There is no `get`. The last three evaluate their argument only if the value is missing.

```jez
print("42".toInt.map(_ + 1))
print("forty".toInt.getOrElse(0))
print("forty".toInt.orElse("40".toInt))
print("forty".toInt.toResult("not a number"))
```

```text title="Output"
Some(43)
0
Some(40)
Err(not a number)
```

## Results

A function that can fail returns a `Result`: `Ok` with the value, or `Err` with the error. `?` takes the value out of an `Ok`. For an `Err`, the function ends and returns that error.

```jez
fn parseAge(text: String): Result[Int, String] = text.toInt match {
  case Some(age) => Ok(age)
  case None      => Err("'$text' is not a number")
}

fn total(texts: List[String]): Result[Int, String] = {
  mt sum = 0
  for (text : texts) sum += parseAge(text)?
  Ok(sum)
}

fn main(): Unit = {
  print(total(List("31", "25")))
  print(total(List("31", "old")))
}
```

```text title="Output"
Ok(56)
Err('old' is not a number)
```

Results have the methods `map`, `flatMap`, `mapErr`, `foreach`, `exists`, `forall`, `contains`, `getOrElse`, `orElse`, `isOk`, `isErr` and `toOption`. `getOrElse` and `orElse` evaluate their argument only after an error.

### Results that nobody looks at

A line such as `File("log.txt").write("done")` can fail, and then nothing happens: the program goes on, and the error is lost. That is allowed. Put `?` after it to pass the error on. If you leave it out on purpose, `vl _ =` shows that to others:

```jez
import jez.io.File

fn main(): Unit = {
  vl _ = File("no/such/folder/log.txt").write("done")
  print("goes on")
}
```

```text title="Output"
goes on
```

Two things are errors, because a line with them can't do anything: a `Future` that nobody waits for, and a method that gives a changed copy, such as `names.sorted` for a `Vector`.

## Loops over optionals and results

`for` with `yield` can go through several optionals, and gives an optional. The first `None` ends it:

```jez
vl prices = Map("tea" -> 3, "cake" -> 5)
print(for (tea : prices.get("tea"), cake : prices.get("cake")) yield tea + cake)
print(for (tea : prices.get("tea"), soup : prices.get("soup")) yield tea + soup)
```

```text title="Output"
Some(8)
None
```

The same works for results, where the first `Err` ends the loop and is its value:

```jez
fn parse(text: String): Result[Int, String] = text.toInt.toResult("'$text' is not a number")

fn area(width: String, height: String): Result[Int, String] =
  for (w : parse(width), h : parse(height)) yield w * h

fn main(): Unit = {
  print(area("3", "4"))
  print(area("3", "four"))
}
```

```text title="Output"
Ok(12)
Err('four' is not a number)
```

- One loop goes through one kind. `toResult` and `toOption` turn one kind into the other.
- An `if` works for optionals. For results, nothing would say which error to give.
- Without `yield`, a loop over an optional runs its body once or not at all.

## Error types

An error can be any type. Those that extend the trait `Error` have a `message`. If a function returns `Result[..., Error]`, `?` accepts all of them:

```jez
record NotANumber(text: String) extends Error {
  fn message: String = "'$text' is not a number"
}

record TooYoung(age: Int) extends Error {
  fn message: String = "$age is too young"
}

fn parse(text: String): Result[Int, NotANumber] = text.toInt match {
  case Some(n) => Ok(n)
  case None    => Err(NotANumber(text))
}

fn check(age: Int): Result[Int, TooYoung] = if (age < 18) Err(TooYoung(age)) else Ok(age)

fn read(text: String): Result[Int, Error] = {
  vl age = parse(text)?
  Ok(check(age)?)
}

fn main(): Unit =
  for (text : List("31", "old", "7")) {
    read(text) match {
      case Ok(age)    => print("welcome at $age")
      case Err(error) => print(error.message)
    }
  }
```

```text title="Output"
welcome at 31
'old' is not a number
7 is too young
```

## In a lambda

`?` ends only the lambda that it is in. The lambda then has to return an optional or a `Result` itself:

```jez
print(List("1", "two").map(text => Some(text.toInt? * 10)))
```

```text title="Output"
List(Some(10), None)
```
