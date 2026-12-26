---
title: Tests
description: Functions that check the others, and jez test.
---

A test is a function with `@test`. `check` tells what has to be true:

```jez
fn doubled(x: Int): Int = x * 2

@test
fn doublesNumbers(): Unit = {
  check(doubled(4) == 8)
  check(doubled(0) == 0)
}
```

`jez test` runs all tests of a [project](/jez/start/projects/), and `jez test numbers.jez` those in one file:

```text title="jez test"
ok      doublesNumbers

1 passed, 0 failed
```

A test has no parameters. Its result is `Unit`, or a `Result[Unit, ...]` so that it can use [`?`](/jez/language/errors/).

## Given, when, then

Longer tests can have sections:

```jez
record Order(id: Int, total: Double) {
  fn discounted: Double = if (total > 100.0) total * 0.9 else total
}

@test("large orders get a discount")
fn discountForLargeOrders(): Unit = {
  given("an order over the limit") {
    vl order = Order(1, 250.0)
  }
  when {
    vl price = order.discounted
  }
  then {
    price == 225.0
    price < order.total
  }
}
```

```text title="jez test"
ok      discountForLargeOrders: large orders get a discount

1 passed, 0 failed
```

| Section | What it is for |
| --- | --- |
| `given` | What the test starts from |
| `when` | What happens |
| `then` | What has to be true. Each line that is a `Bool` is a check of its own. |

All sections are optional. Each can have a text, and can come several times. What `given` and `when` define can be used in all later sections. In front of a `Bool` that isn't a line of its own, for example in a loop, `check` works in `then` too.

`given`, `when`, `then` and `check` need no import. They only have this meaning in a function with `@test`, and a definition of the program with the same name counts first.

## When a check fails

`jez test` shows the code, and the values of both sides if it is a comparison:

```jez
fn average(xs: Vector[Double]): Double = xs.sum / 2.0

@test
fn averages(): Unit = {
  given("three numbers") {
    vl xs = Vector(1.0, 2.0, 6.0)
  }
  then {
    average(xs) == 3.0
    average(xs) < xs.max
  }
}
```

```text title="jez test"
FAILED  averages
  numbers.jez:9:5: average(xs) == 3.0
    given three numbers
    left:  4.5
    right: 3.0

0 passed, 1 failed
```

The test goes on after that, so one run shows all checks that fail. A test has also failed if it ends with an `Err`, stops the program or takes longer than a minute. What a test prints is only shown if it failed.

## Where tests are

They can stand next to the code, or in the folder `test` of a project. A file in `test/orders` belongs to the [package](/jez/language/files-and-packages/) `orders`, so it can test what is `private` there.

## Parts that a test replaces

With [services](/jez/language/services/#tests), a test passes its own part to `inject`, such as a mailer that sends nothing. All others are those of the program.

## Which tests run

| Command | Which ones |
| --- | --- |
| `jez test` | All tests of the project |
| `jez test discount` | Those with `discount` in their package, name or text |
| `jez test test/orders/OrderTest.jez` | Those in this file |

Each test runs in a process of its own, and several run at the same time. If they need the same file or port, `jez test --sequential` runs one after the other. The current folder of a test is that of the project.
