package jez

import scala.collection.mutable

import jez.lower.BuildMode

class GraphSuite extends ProgramChecks:

  private def program(body: String): String = s"import jez.graph.{Graph, Cycle, Path}\nfn main(): Unit = {\n$body\n}"

  private def testBody(name: String, body: String)(expected: String*)(using munit.Location): Unit =
    testProgram(name, program(body))(expected*)

  testBody(
    "directed graphs",
    """vl g = Graph.directed(List("a" -> "b", "b" -> "c", "a" -> "b", "a" -> "c", "c" -> "c"))
      |print("$g ${g.size} ${g.isDirected} ${g.vertices} ${g.edges}")
      |print("${g.neighbors("a")} ${g.predecessors("c")} ${g.neighbors("c")} ${g.predecessors("a")}")
      |print("${g.degree("a")} ${g.degree("c")} ${g.contains("b")} ${g.contains("z")}")
      |print("${g.hasEdge("a", "b")} ${g.hasEdge("b", "a")} ${g.hasEdge("a", "z")}")
      |vl more = g.addEdge("d", "a").addVertex("e").addVertex("a").addEdge("a", "b")
      |print("$more ${more.degree("e")}")
      |print(g)
      |print("${g.reversed} ${g.reversed.reversed == g} ${g.reversed == g}")
      |vl none = Graph.directed[Int](List())
      |print("$none ${none.size} ${none.isEmpty} ${none.edges} ${none.components} ${none.layers} ${none.stronglyConnected}")""".stripMargin
  )(
    "Graph(a -> b, b -> c, a -> c, c -> c) 3 true Vector(a, b, c) Vector((a, b), (b, c), (a, c), (c, c))",
    "Vector(b, c) Vector(b, a, c) Vector(c) Vector()",
    "2 4 true false",
    "true false false",
    "Graph(a -> b, b -> c, a -> c, c -> c, d -> a, e) 0",
    "Graph(a -> b, b -> c, a -> c, c -> c)",
    "Graph(b -> a, c -> b, c -> a, c -> c) true false",
    "Graph() 0 true Vector() Vector() Ok(Vector()) Vector()"
  )

  testBody(
    "undirected graphs",
    """vl g = Graph.undirected(List(1 -> 2, 2 -> 1, 2 -> 3, 3 -> 3))
      |print("$g ${g.isDirected} ${g.neighbors(2)} ${g.predecessors(2)} ${g.neighbors(3)}")
      |print("${g.degree(2)} ${g.degree(3)} ${g.hasEdge(2, 1)} ${g.reversed == g}")
      |vl same = Graph.undirected(List(3 -> 3, 3 -> 2, 2 -> 1))
      |print("${g == same} ${Set(g, same).size} ${g == Graph.directed(g.edges)} ${g == g.addVertex(4)}")""".stripMargin
  )("Graph(1 -- 2, 2 -- 3, 3 -- 3) false Vector(1, 3) Vector(1, 3) Vector(2, 3)", "2 3 true true", "true 1 false false")

  testBody(
    "parts, and use as a collection",
    """vl g = Graph.directed(List(3 -> 1, 1 -> 2, 2 -> 3, 2 -> 4))
      |for (v : g) printch("$v ")
      |print(g.map(_ * 10))
      |print("${g.subgraph(List(2, 3))} ${g.subgraph(Set(4, 3))} ${g.subgraph(List()).size}")
      |print("${g.filter(_ > 1)} ${g.partition(_ > 2)}")""".stripMargin
  )("3 1 2 4 Vector(30, 10, 20, 40)", "Graph(2 -> 3) Graph(3, 4) 0", "Graph(2 -> 3, 2 -> 4) (Graph(3, 4), Graph(1 -> 2))")

  testBody(
    "search",
    """vl g = Graph.directed(List("s" -> "a", "s" -> "b", "a" -> "c", "b" -> "d", "c" -> "e", "d" -> "e", "b" -> "e", "e" -> "s", "x" -> "s"))
      |print("${g.breadthFirst("s")} ${g.depthFirst("s")}")
      |print("${g.reachableFrom("s") == Set("s", "a", "b", "c", "d", "e")} ${g.reversed.reachableFrom("x")}")
      |print("${g.shortestPath("s", "e")} ${g.shortestPath("s", "s")} ${g.shortestPath("s", "x")} ${g.shortestPath("x", "c")}")""".stripMargin
  )(
    "Vector(s, a, b, c, d, e) Vector(s, a, c, e, b, d)",
    "true Set(x)",
    "Some(Vector(s, b, e)) Some(Vector(s)) None Some(Vector(x, s, a, c))"
  )

  testBody(
    "components",
    """vl g = Graph.directed(List(1 -> 2, 2 -> 1, 3 -> 4, 4 -> 3, 2 -> 3, 5 -> 6)).addVertex(7)
      |print("${g.stronglyConnected} ${g.components}")
      |vl u = Graph.undirected(List(1 -> 2, 3 -> 4, 4 -> 1)).addVertex(5)
      |print("${u.components} ${u.stronglyConnected == u.components}")""".stripMargin
  )(
    "Vector(Vector(1, 2), Vector(3, 4), Vector(5), Vector(6), Vector(7)) Vector(Vector(1, 2, 3, 4), Vector(5, 6), Vector(7))",
    "Vector(Vector(1, 2, 3, 4), Vector(5)) true"
  )

  testBody(
    "dependencies",
    """vl steps = Graph.directed(List("crypto" -> "auth", "auth" -> "app", "database" -> "app"))
      |print("${steps.layers} ${steps.topologicalSort}")
      |vl broken = steps.addEdge("app", "test").addEdge("test", "auth")
      |broken.topologicalSort match {
      |  case Ok(order)        => print(order)
      |  case Err(Cycle(path)) => print(path)
      |}
      |broken.layers match {
      |  case Ok(_)    => ()
      |  case Err(one) => print(one.message)
      |}
      |print(Graph.directed(List(1 -> 2, 2 -> 2)).layers)""".stripMargin
  )(
    "Ok(Vector(Vector(crypto, database), Vector(auth), Vector(app))) Ok(Vector(crypto, database, auth, app))",
    "Vector(auth, app, test)",
    "there is a cycle: auth -> app -> test -> auth",
    "Err(Cycle(Vector(2)))"
  )

  testBody(
    "costs",
    """vl g = Graph.undirected(List("a" -> "b", "b" -> "c", "a" -> "c", "d" -> "e")).addVertex("f")
      |vl costs = Map("ab" -> 2, "bc" -> 3, "ac" -> 9, "de" -> 1)
      |fn cost(x: String, y: String): Int = costs.get(x + y).getOrElse(costs.get(y + x).getOrElse(0))
      |print("${g.cheapestPath("a", "c", cost)} ${g.cheapestPath("c", "a", cost)} ${g.cheapestPath("a", "d", cost)} ${g.cheapestPath("f", "f", cost)}")
      |print("${g.cheapestPath("a", "c", (_, _) => 0.5)} ${g.cheapestPath("a", "c", (_, _) => 3000000000L)} ${g.cheapestPath("a", "c", (_, _) => 0)}")
      |print(g.spanningForest(cost))
      |g.cheapestPath("a", "c", cost) match {
      |  case Some(Path(way, sum)) => print("${way.size} $sum")
      |  case None                 => ()
      |}""".stripMargin.replace("fn cost(x: String, y: String): Int =", "vl cost = (x: String, y: String) =>")
  )(
    "Some(Path(Vector(a, b, c), 5)) Some(Path(Vector(c, b, a), 5)) None Some(Path(Vector(f), 0))",
    "Some(Path(Vector(a, c), 0.5)) Some(Path(Vector(a, c), 3000000000)) Some(Path(Vector(a, c), 0))",
    "Graph(d -- e, a -- b, b -- c, f)",
    "3 5"
  )

  test("wrong use stops the program") {
    val directed = "Graph.directed(List(1 -> 2))"
    val undirected = "Graph.undirected(List(1 -> 2))"
    val unknown = "there is no vertex '9'"
    val programs =
      List("neighbors(9)", "predecessors(9)", "degree(9)", "subgraph(List(9))", "breadthFirst(9)", "depthFirst(9)", "reachableFrom(9)", "shortestPath(1, 9)", "shortestPath(9, 1)", "cheapestPath(1, 9, (_, _) => 1)")
        .map(call => s"$directed.$call" -> unknown) ++ List(
        s"$undirected.layers" -> "'layers' needs a directed graph",
        s"$undirected.topologicalSort" -> "'topologicalSort' needs a directed graph",
        s"$directed.spanningForest((_, _) => 1)" -> "'spanningForest' needs an undirected graph",
        s"$directed.cheapestPath(1, 2, (_, _) => -1)" -> "the cost from '1' to '2' is -1, but it must be at least 0"
      )
    for (code, message) <- programs; mode <- BuildMode.values do
      val outcome = run(program(s"print($code)"), mode)
      assertEquals((outcome.status, outcome.output), (1, ""), code)
      assert(outcome.errors.startsWith("test.jez:3:") && outcome.errors.contains(message), outcome.errors)
  }

  testBody(
    "a long chain and a large cycle",
    """vl n = 200000
      |vl chain = Graph.directed((1 until n).map(i => (i - 1, i)))
      |print("${chain.depthFirst(0).size} ${chain.breadthFirst(0).last} ${chain.reversed.reachableFrom(n - 1).size}")
      |print("${chain.shortestPath(0, n - 1).map(_.size)} ${chain.cheapestPath(0, n - 1, (_, _) => 2).map(_.cost)}")
      |print("${chain.stronglyConnected.size} ${chain.components.size} ${chain.layers.map(_.size)}")
      |vl ring = chain.addEdge(n - 1, 0)
      |print("${ring.stronglyConnected.size} ${ring.components.size}")
      |ring.topologicalSort match {
      |  case Ok(_)      => ()
      |  case Err(cycle) => print("${cycle.vertices.size} ${cycle.vertices.head} ${cycle.vertices.last}")
      |}""".stripMargin
  )("200000 199999 200000", "Some(200000) Some(399998)", "200000 1 Ok(200000)", "1 1", "200000 0 199999")

  test("random graphs, compared with simple ways to find the same") {
    val random = scala.util.Random(1)
    def show(xs: Iterable[Int]): String = xs.mkString("Vector(", ", ", ")")
    def showAll(groups: Iterable[Iterable[Int]]): String = groups.map(show).mkString("Vector(", ", ", ")")
    val expected = mutable.ArrayBuffer.empty[String]
    val graphs = (1 to 150).toList.map { index =>
      val isDirected = index % 2 == 0
      val count = 2 + random.nextInt(10)
      val chosenEdges = Vector.fill(1 + random.nextInt(count * 2))((random.nextInt(count), random.nextInt(count)))
        // Many random graphs have cycles, so some only have edges to larger numbers.
        .map((a, b) => if index % 4 == 0 && a >= b then (a, a + 1) else (a, b))
      val vertices = chosenEdges.flatMap((a, b) => List(a, b)).distinct
      val edges = chosenEdges.foldLeft(Vector.empty[(Int, Int)]) { (found, edge) =>
        if found.contains(edge) || !isDirected && found.contains(edge.swap) then found else found :+ edge
      }
      def cost(a: Int, b: Int): Int = (a + b) * 7 % 10
      val next = vertices.map { v =>
        v -> edges.flatMap((a, b) => if a == v then Some(b) else if !isDirected && b == v then Some(a) else None)
      }.toMap
      def closure(step: Int => Iterable[Int])(start: Int): Set[Int] =
        Iterator.iterate(Set(start))(found => found ++ found.flatMap(step)).drop(vertices.size).next()
      val reached = vertices.map(v => v -> closure(next)(v)).toMap
      val connected = vertices.map(v => v -> closure(x => vertices.filter(y => next(x).contains(y) || next(y).contains(x)))(v)).toMap
      def groups(together: (Int, Int) => Boolean): Vector[Vector[Int]] = vertices.map(v => vertices.filter(together(v, _))).distinct
      val (start, end) = (vertices.head, vertices.last)
      val wide = mutable.LinkedHashSet(start)
      val waiting = mutable.Queue(start)
      while waiting.nonEmpty do for v <- next(waiting.dequeue()) if wide.add(v) do waiting += v
      val deep = mutable.LinkedHashSet.empty[Int]
      def visit(v: Int): Unit = if deep.add(v) then next(v).foreach(visit)
      visit(start)
      // Bellman-Ford, with one round for each vertex.
      def distance(cost: (Int, Int) => Int): Option[Int] =
        val steps = vertices.flatMap(v => next(v).map(w => (v, w)))
        vertices.foldLeft(Map(start -> 0)) { (known, _) =>
          steps.foldLeft(known) { case (known, (a, b)) =>
            known.get(a).map(_ + cost(a, b)).filter(sum => known.get(b).forall(_ > sum)).fold(known)(sum => known.updated(b, sum))
          }
        }.get(end)
      expected += show(vertices)
      expected += edges.mkString("Vector(", ", ", ")").replaceAll(",(?! )", ", ")
      expected += s"${show(wide)} ${show(deep)} ${reached(start).size}"
      expected += s"${showAll(groups((a, b) => connected(a)(b)))} ${showAll(groups((a, b) => reached(a)(b) && reached(b)(a)))}"
      expected += s"${distance((_, _) => 1)} ${distance(cost)} true"
      if isDirected then
        val isCyclic = vertices.exists(v => next(v).exists(w => reached(w)(v)))
        if isCyclic then expected += "a cycle true"
        else
          def layer(v: Int): Int = edges.collect { case (a, `v`) => layer(a) + 1 }.maxOption.getOrElse(0)
          val layers = vertices.groupBy(layer).toVector.sortBy(_._1).map(_._2)
          expected += s"${showAll(layers)} ${show(layers.flatten)}"
      else
        // Tries the edges by cost, and keeps one if its ends aren't connected yet.
        val chosen = edges.sortBy(cost).foldLeft(Vector.empty[(Int, Int)]) { case (chosen, (a, b)) =>
          def beside(v: Int) = chosen.flatMap((x, y) => if x == v then Some(y) else if y == v then Some(x) else None)
          if closure(beside)(a)(b) then chosen else chosen :+ (a, b)
        }
        expected += s"${chosen.map(cost).sum} ${chosen.size} ${vertices.size}"
      s"($isDirected, Vector(${chosenEdges.mkString(", ")}))"
    }
    val parts = graphs.grouped(25).toList
    val source =
      s"""import jez.graph.{Graph, Cycle, Path}
         |${parts.zipWithIndex.map((some, i) => s"fn part$i: Vector[(Bool, Vector[(Int, Int)])] = Vector(${some.mkString(", ")})").mkString("\n")}
         |fn cost(a: Int, b: Int): Int = (a + b) * 7 % 10
         |fn lengthOf(path: Vector[Int]): Int = path.size - 1
         |fn isPath(g: Graph[Int], path: Vector[Int]): Bool = (1 until path.size).forall(i => g.hasEdge(path[i - 1], path[i]))
         |fn check(isDirected: Bool, edges: Vector[(Int, Int)]): Unit = {
         |  vl g = if (isDirected) Graph.directed(edges) else Graph.undirected(edges)
         |  vl start = g.vertices.head
         |  vl end = g.vertices.last
         |  print(g.vertices)
         |  print(g.edges)
         |  print("$${g.breadthFirst(start)} $${g.depthFirst(start)} $${g.reachableFrom(start).size}")
         |  print("$${g.components} $${g.stronglyConnected}")
         |  vl short = g.shortestPath(start, end)
         |  vl cheap = g.cheapestPath(start, end, (a, b) => cost(a, b))
         |  vl areRight = cheap match {
         |    case Some(Path(way, sum)) => isPath(g, way) && way.head == start && way.last == end && (1 until way.size).map(i => cost(way[i - 1], way[i])).sum == sum
         |    case None                 => true
         |  }
         |  print("$${short.map(way => lengthOf(way))} $${cheap.map(_.cost)} $${areRight && short.map(way => isPath(g, way)).getOrElse(true)}")
         |  if (isDirected) g.layers match {
         |    case Ok(layers)       => print("$$layers $${g.topologicalSort.getOrElse(Vector[Int]())}")
         |    case Err(Cycle(path)) => print("a cycle $${isPath(g, path.append(path.head)) && path.toSet.size == path.size}")
         |  }
         |  else {
         |    vl forest = g.spanningForest((a, b) => cost(a, b))
         |    print("$${forest.edges.map((a, b) => cost(a, b)).sum} $${forest.edges.size} $${forest.size}")
         |  }
         |}
         |fn main(): Unit = for (part : List(${parts.indices.map(i => s"part$i").mkString(", ")})) for ((isDirected, edges) : part) check(isDirected, edges)
         |""".stripMargin
    for mode <- BuildMode.values do assertEquals(run(source, mode), Outcome(0, lines(expected.toList), ""), mode)
  }

  // A graph shares the rows of neighbors with earlier versions.
  testBody(
    "earlier versions stay the same",
    """mt g = Graph.directed[Int](List())
      |vl versions = MtVector[Graph[Int]]()
      |for (i : 0 until 60) {
      |  g = g.addEdge(i % 7, i % 11)
      |  versions.add(g)
      |}
      |vl other = versions[20].addEdge(0, 100)
      |mt isRight = other.neighbors(0).contains(100)
      |for (i : 0 until 60) {
      |  vl fresh = Graph.directed((0 to i).map(j => (j % 7, j % 11)))
      |  isRight = isRight && fresh == versions[i] && fresh.vertices == versions[i].vertices &&
      |    fresh.forall(v => fresh.neighbors(v) == versions[i].neighbors(v) && fresh.predecessors(v) == versions[i].predecessors(v))
      |}
      |print(isRight)""".stripMargin
  )("true")

  testBody(
    "an overflowing detour cannot beat a representable path",
    """vl g = Graph.directed(Vector((1, 2), (1, 3), (3, 2)))
      |print(g.cheapestPath(1, 2, (a, b) => if (a == 3) 2147483647 else if (b == 3) 1 else 2))
      |print(g.cheapestPath(1, 2, (a, b) => if (a == 3) 9223372036854775807L else if (b == 3) 1L else 2L))
      |print(g.cheapestPath[ULong](1, 2, (a, b) => if (a == 3) 18446744073709551615 else if (b == 3) 1 else 2))
      |print(g.cheapestPath(1, 2, (a, b) => if (a == 3) 1.7e308 else if (b == 3) 1.6e308 else 1.7e308).map(_.vertices))""".stripMargin
  )("Some(Path(Vector(1, 2), 2))", "Some(Path(Vector(1, 2), 2))", "Some(Path(Vector(1, 2), 2))", "Some(Vector(1, 2))")

  test("overflow and nonfinite edge costs are reported in both modes") {
    for mode <- BuildMode.values; (cost, message) <- List("2147483647" -> "cost type", "0.0 / 0.0" -> "finite cost") do
      val out = run(program(s"print(Graph.directed(List(1 -> 2, 2 -> 3)).cheapestPath(1, 3, (_, _) => $cost))"), mode)
      assertEquals(out.status, 1)
      assert(out.errors.contains(message), out.errors)
  }
