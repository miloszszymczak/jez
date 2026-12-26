---
title: The jez language
description: What jez is, and what a program looks like.
---

jez is a programming language with syntax close to Scala's, compiled to native code. It supports both object-oriented and functional styles. Its goal is speed close to C++ and Rust, and always faster than Scala, Java and Kotlin.

```jez
trait Shape {
  fn area: Double
  fn isLarge: Bool = area > 50
}

record Circle(r: Double) extends Shape {
  fn area: Double = 3.14 * r * r
}

record Rect(w: Double, h: Double) extends Shape {
  fn area: Double = w * h
}

fn main(): Unit = {
  vl shapes: Array[Shape] = Array(Circle(2), Rect(8, 9))
  for (shape : shapes) print("$shape has the area ${shape.area}")

  vl large = for (shape : shapes if shape.isLarge) yield shape
  print("Large: $large")
}
```

```text title="Output"
Circle(2.0) has the area 12.56
Rect(8.0, 9.0) has the area 72.0
Large: Array(Rect(8.0, 9.0))
```

## How to read these pages

jez is still being built. Everything on these pages works today: every change to jez compiles and runs the samples, and compares what they print with the output shown. [What works today](/jez/start/status/) lists all parts, and the few that are decided but still missing.

New here? Start with [your first program](/jez/start/first-program/), or see what a larger one looks like in the [web shop](/jez/language/services/#a-web-shop).

Short samples leave out `main`. Put their code inside `fn main(): Unit = { ... }` to try them.
