package jez

import java.nio.file.{Files, Path}

import jez.core.{Cancelling, Counting, Exits, Inlining, Loops, Program}
import jez.lower.{BuildMode, Lowering}
import jez.typed.Typer

/** Run with Test / runMain jez.OptimizerBench benchmarks/datasets.jez */
object OptimizerBench:
  def main(files: Array[String]): Unit = files.foreach { file =>
    val loaded = Loader.load(file, Files.readString(Path.of(file)), Packages.around(Path.of(file).toAbsolutePath))
    val lowered = loaded.files.flatMap(Typer.checkAll).left.map(_.toString).flatMap(Lowering.lower(_, BuildMode.Release, loaded.sources)).fold(sys.error, identity)
    val inlined = Inlining.inline(lowered)
    val loops = Loops.simplify(inlined)
    val cancelled = Cancelling.insert(loops)
    val exits = Exits.remove(cancelled)
    println(s"$file: ${inlined.functions.size} functions")
    val warmups = 15
    val runs = 21
    val allocations = java.lang.management.ManagementFactory.getThreadMXBean match
      case bean: com.sun.management.ThreadMXBean if bean.isThreadAllocatedMemorySupported && bean.isThreadAllocatedMemoryEnabled => Some(bean)
      case _ => None
    def allocated(): Long = allocations.fold(0L)(_.getCurrentThreadAllocatedBytes)

    def measure(name: String, run: => Program): Unit =
      val samples = List.tabulate(warmups + runs) { _ =>
        val before = allocated()
        val start = System.nanoTime()
        val result = run
        val elapsed = System.nanoTime() - start
        val bytes = allocated() - before
        java.lang.ref.Reference.reachabilityFence(result)
        (elapsed, bytes)
      }.drop(warmups)
      val ms = samples.map(_._1).sorted.apply(runs / 2) / 1e6
      val mb = samples.map(_._2).sorted.apply(runs / 2) / 1e6
      println(f"$name $ms%.3f ms" + allocations.fold("")(_ => f" $mb%.3f MB"))
    measure("Loops", Loops.simplify(inlined))
    measure("Exits", Exits.remove(cancelled))
    measure("Counting", Counting.insert(exits))
  }
