---
title: Memory
description: How jez frees memory without a garbage collector.
---

jez has no garbage collector. A program counts the references to its data and frees the data as soon as nothing uses it. You write nothing for this.

## Where data is stored

- **In place:** numbers, and small records and enum values. They need no memory of their own. An optional string, array or object takes no more space than one that isn't optional, and an enum without fields takes one byte.
- **With a reference count:** objects of a class, arrays, strings, large records, and types that contain themselves.

The compiler leaves out the counting where it can see that it isn't needed, for example when a function only reads what it gets.

## Changing data that nothing else uses

Records, enum values and collections like `Vector` never change, so each step makes a new one. If nothing else uses the old one, the program takes its place instead of copying it:

```jez
record State(items: Vector[Int], count: Int)

fn added(state: State, x: Int): State =
  state.copy(items = state.items.append(x), count = state.count + 1)

fn main(): Unit = {
  mt state = State(Vector(), 0)
  for (x : 1 to 3) state = added(state, x)
  vl before = state
  state = added(state, 4)
  print(before)
  print(state)
}
```

```text title="Output"
State(Vector(1, 2, 3), 3)
State(Vector(1, 2, 3, 4), 4)
```

The first three calls of `added` add to the same vector. The last one copies it, because `before` still needs the old one. The same goes for a field of an object, as in `items = items.append(x)`, and for a function that takes a tree apart and makes a new one from its parts.

The same goes for parts of strings. If the program only looks at a part, it doesn't copy it:

```jez
fn main(): Unit = {
  vl line = "ann,42,berlin"
  vl parts = line.split(",")
  if (parts[2].startsWith("b")) print(parts[1].toInt)
}
```

```text title="Output"
Some(42)
```

Nothing here makes a string for a part of the line. A part that you keep, for example in a record or a `Vector`, becomes a string of its own. So a small part never keeps a large string in memory for longer.

## Objects that refer to each other

Two objects that refer to each other keep each other alive, so they are never freed. Mark one direction with `weak`, which doesn't count as a use:

```jez
class Node(vl name: String) {
  weak mt parent: Node+ = None
  mt children: List[Node] = Nil

  fn add(child: Node): Unit = {
    children = child :: children
    child.parent = Some(this)
  }
}

fn show(node: Node): Unit = print(node.parent.map(_.name))

fn makeChild(): Node = {
  vl root = Node("root")
  vl child = Node("child")
  root.add(child)
  show(child)
  child
}

fn main(): Unit = show(makeChild())
```

```text title="Output"
Some(root)
None
```

A `weak` field has an optional type, and is `None` once the object is gone. Here, nothing uses `root` any more after `makeChild`.

An object lives at least until the end of the block of every variable that holds it, so a `weak` field can't become `None` before that.

`jez run --memory file.jez` tells how many objects a program never freed, such as `2 objects not freed`. If it says nothing, there are no such circles. The functions of a class can be part of one too: a function value that an object keeps, and that uses this object.

The type of a `weak` field is a class, or a trait that only classes extend.
