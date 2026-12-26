---
title: Graphs
description: Vertices and edges, paths, components and dependencies, in the package jez.graph.
---

A `Graph` has vertices and edges between them. The vertices can be anything that can be the key of a `Map`: names, numbers, records. `Graph.directed` makes a graph whose edges go in one direction, such as steps that need others:

```jez
import jez.graph.Graph

fn main(): Unit = {
  vl steps = Graph.directed(List("crypto" -> "auth", "auth" -> "app", "database" -> "app"))
  print(steps)
  print(steps.vertices)
  print(steps.neighbors("auth"))
  print(steps.predecessors("app"))
}
```

```text title="Output"
Graph(crypto -> auth, auth -> app, database -> app)
Vector(crypto, auth, app, database)
Vector(app)
Vector(auth, database)
```

`Graph.undirected` makes one whose edges go both ways, such as roads. Vertices and edges keep the order in which they were added, so the results below are always the same. Adding an edge again changes nothing. An edge can go from a vertex to itself.

A graph can't change. `addVertex` and `addEdge` give a new one, as fast as changing it if nothing else uses the old one. A graph is also a collection of its vertices, so `for`, `size`, `contains` and `map` work. `filter` and `partition` give graphs with the edges between the vertices that stay.

| Method | Result |
| --- | --- |
| `vertices`, `edges` | All vertices or edges, as a `Vector` |
| `addVertex(vertex)` | With a vertex, if it isn't there |
| `addEdge(from, to)` | With an edge, and with its vertices |
| `hasEdge(from, to)` | Whether the edge is there |
| `neighbors(vertex)` | Where the edges of a vertex lead |
| `predecessors(vertex)` | Where the edges to a vertex come from |
| `degree(vertex)` | How many ends of edges are at a vertex |
| `reversed` | With all edges in the other direction |
| `subgraph(vertices)` | Only some vertices, with the edges between them |
| `isDirected` | Whether the edges have a direction |

A method that gets a vertex stops the program if the vertex isn't in the graph. Only `contains`, `hasEdge`, `addVertex` and `addEdge` take any vertex. Two graphs are equal if they have the same vertices and edges, in any order.

## Finding a way

```jez
import jez.graph.Graph

fn main(): Unit = {
  vl links = Graph.directed(List("home" -> "docs", "home" -> "blog", "docs" -> "guide", "guide" -> "api", "blog" -> "api"))
  print(links.breadthFirst("home"))
  print(links.depthFirst("home"))
  print(links.shortestPath("home", "api"))
  print(links.shortestPath("api", "home"))
}
```

```text title="Output"
Vector(home, docs, blog, guide, api)
Vector(home, docs, guide, api, blog)
Some(Vector(home, blog, api))
None
```

| Method | Result |
| --- | --- |
| `breadthFirst(start)` | The vertices that can be reached, the closest ones first |
| `depthFirst(start)` | The same vertices, following each edge as far as possible first |
| `reachableFrom(start)` | The same vertices as a `Set` |
| `shortestPath(from, to)` | A path with as few edges as possible, as an optional |

All of them include the start.

## Costs

`cheapestPath` finds the path with the lowest sum of costs. A function gives the cost of each edge, so the costs can come from a map, a formula or anywhere else. The result is an optional `Path` with its `vertices` and `cost`:

```jez
import jez.graph.{Graph, Path}

fn main(): Unit = {
  vl minutes = Map(("Bern", "Basel") -> 55, ("Basel", "Zurich") -> 53, ("Bern", "Zurich") -> 125)
  vl trains = Graph.directed(minutes.toVector.map((edge, _) => edge))
  trains.cheapestPath("Bern", "Zurich", (from, to) => minutes[(from, to)]) match {
    case Some(Path(stops, cost)) => print("$cost minutes: $stops")
    case None                    => print("no way")
  }
}
```

```text title="Output"
108 minutes: Vector(Bern, Basel, Zurich)
```

All costs must be finite and at least zero. The search stops with an error if it encounters an invalid cost. It can finish without visiting every edge. Paths whose cost is too large for the result type are skipped. If the destination is reachable but every path costs too much, the program stops in both development and release builds. In an undirected graph, the function gets the two ends in the direction of travel, so it has to know both.

`spanningForest(cost)` keeps only the cheapest edges that still connect everything that was connected. It needs an undirected graph:

```jez
import jez.graph.Graph

fn main(): Unit = {
  vl cables = Graph.undirected(List(1 -> 2, 2 -> 5, 1 -> 5, 7 -> 9))
  print(cables.spanningForest((a, b) => (a - b) * (a - b)))
}
```

```text title="Output"
Graph(1 -- 2, 7 -- 9, 2 -- 5)
```

## Dependencies

`layers` puts the vertices of a directed graph in layers, so that each edge leads to a later layer. What is in the same layer can happen at the same time. `topologicalSort` gives the same vertices as one `Vector`. That is impossible if there is a cycle, so both give a `Result`:

```jez
import jez.graph.{Graph, Cycle}

fn main(): Unit = {
  vl steps = Graph.directed(List("crypto" -> "auth", "auth" -> "app", "database" -> "app"))
  print(steps.layers)
  print(steps.topologicalSort)
  steps.addEdge("app", "crypto").topologicalSort match {
    case Ok(order)        => print(order)
    case Err(Cycle(path)) => print("a cycle: $path")
  }
}
```

```text title="Output"
Ok(Vector(Vector(crypto, database), Vector(auth), Vector(app)))
Ok(Vector(crypto, database, auth, app))
a cycle: Vector(crypto, auth, app)
```

There is an edge from each vertex of a `Cycle` to the next one, and from the last one to the first one. `Cycle` is an `Error`, so it also has a `message`.

## Components

`components` gives the groups of vertices that are connected, no matter in which direction the edges go. `stronglyConnected` gives those that can all reach each other:

```jez
import jez.graph.Graph

fn main(): Unit = {
  vl links = Graph.directed(List(1 -> 2, 2 -> 1, 2 -> 3, 3 -> 4, 4 -> 3, 5 -> 6))
  print(links.components)
  print(links.stronglyConnected)
}
```

```text title="Output"
Vector(Vector(1, 2, 3, 4), Vector(5, 6))
Vector(Vector(1, 2), Vector(3, 4), Vector(5), Vector(6))
```

Both are the same for an undirected graph.

## All functions

The API has everything about [`jez.graph`](/jez/api/jez.graph/).
