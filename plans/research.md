# What recent compiler and algorithms research offers Jez

26 December 2026 · Companion to the [remaining audit findings](audit.md). The measurements below cover the current checkout on one Apple Silicon machine. All proposed changes are experiments.

**First fix eager fusion and add an optimization report.** Jez knows where a collection came from, which functions can fail and when a value has its last use. LLVM sees much less of this after lowering. The most useful work is to preserve that information, check it, then measure which copies, calls and reference counts disappear.

| Order | Experiment | Evidence to collect |
| --- | --- | --- |
| 1 | Map LLVM remarks and Jez decisions to source locations | Explain one missed optimization in each of `matrix`, `pipelines` and `tables` |
| 2 | Compare upstream LLVM 23, optimization levels and cross-module inlining separately | Runtime, code size and cold and cached build times |
| 3 | Specialize small top-k queries and single-lookup map updates | Bytes allocated, probes and latency across input sizes |
| 4 | Infer and verify borrowing and effects, then introduce scoped views | Copies, reference-count operations and failure order |
| 5 | Try specialized dataset aggregation and compound sort keys | Peak memory, throughput, output order and scaling by core count |

## What changing the optimization level bought locally

I built the [three benchmarks](../benchmarks/) in release mode. The baseline uses [Clang.scala](../src/main/scala/jez/llvm/Clang.scala) unchanged. A temporary Clang wrapper appended `-O3` only to the invocation containing `program.ll`. The C runtime stayed at `-O2`. Apple Clang 21.0.0 (clang-2100.5.3.3), arm64 Darwin, one warm-up per binary, 11 timed process launches each, alternating which ran first. All captured stdout matched byte for byte within each benchmark.

| Program | Median ms at O2 (min–max) | Median ms at O3 (min–max) | Object __TEXT bytes O2 → O3 | Successful loop vectorization remarks O2 → O3 |
| ---|---:|---:|---:|---:|
| pipelines | 24.19 (23.92–25.89) | 24.22 (23.89–31.53) | 2,117 → 2,233 | 2 → 2 |
| matrix | 87.09 (85.82–88.46) | 86.44 (85.52–88.48) | 2,563 → 3,127 | 2 → 3 |
| tables | 315.86 (305.61–320.45) | 302.87 (296.69–311.77) | 9,366 → 12,201 | 0 → 0 |

The strongest signal was a 4.1% lower median in `tables` at 30.3% more object text. The ranges overlap. The extra vectorization in `matrix` coincided with less than 1% change. Keep O2 as the baseline. Inspect inlining and code layout in `tables` before attributing the difference to any pass. The table already uses explicit SIMD, which the loop vectorizer count excludes.

To reproduce the code-generation measurements, save the temporary `program.ll` before the driver deletes it. Run the following in that directory for each benchmark. This measures a standalone object, excluding the runtime and final link. Timings above include process startup and output.

```sh
for level in 2 3; do
  clang -O"$level" -ffp-contract=on -fno-math-errno -c program.ll \
    -Rpass=loop-vectorize -Rpass-missed=loop-vectorize \
    -o "program-$level.o" 2>"remarks-$level.log"
  size "program-$level.o"
done
```

## LLVM and the native runtime

[LLVM 23.1.8](https://github.com/llvm/llvm-project/releases/tag/llvmorg-23.1.8) is the latest upstream stable release I found. The local Apple version has separate numbering. No upstream 23 binary was used for the timings.

- **Make missed optimizations actionable today.** The local remarks reported `<unknown>:0:0`. Preserve source spans through specialization, inlining and fusion. Emit LLVM line tables with inlined call sites. Offer a diagnostic build that keeps IR and captures [vectorizer remarks](https://llvm.org/docs/Vectorizers.html) including `-Rpass-analysis=loop-vectorize`. Pair these with reasons from [Loops.scala](../src/main/scala/jez/core/Loops.scala) and [Chains.scala](../src/main/scala/jez/lower/Chains.scala). Distinguish an unproven bound from an alias check or a cost-model decision. Keep this optional to measure its compile-time cost.
- **Test LLVM 23 at the runtime boundary.** [LLVM 23 changes](https://releases.llvm.org/23.1.0/docs/ReleaseNotes.html) include target-feature compatibility checks even for `alwaysinline`, narrower accepted assume bundles and point-of-definition semantics for `dereferenceable`. Test baseline and specialized AVX2/FMA paths independently when enabling LTO. Verify IR on each supported toolchain. Never rely on a pointer attribute to preserve a buffer across resize or release.
- **Expose small C helpers to the optimizer.** Jez emits a whole program but links separately cached native objects. Compare ordinary linking with [ThinLTO](https://clang.llvm.org/docs/ThinLTO.html) on both sides, then try a small bitcode module of frequently called leaf helpers if full runtime import costs too much. Key caches by toolchain, target, features, flags and input content. Check actual imported functions and surviving calls. Measure the extra link time on a one-line edit.
- **Test numeric kernels under existing arithmetic rules.** [LLVM 22](https://releases.llvm.org/22.1.0/docs/ReleaseNotes.html) added initial SLP recognition of fused multiply-add patterns. SLP packs independent scalar operations. Test unrolled kernels separately from loop vectorization. Compare edge cases for rounding, signed zero, NaN and infinity. Keep reassociation and relaxed arithmetic explicit.
- **Use representative profiles.** [Clang 23](https://releases.llvm.org/23.1.0/tools/clang/docs/ReleaseNotes.html) can move atomic profiling counter updates out of loops. Verify instrumented Jez IR actually produces counters before using profiles. Train on mixed workloads and evaluate on held-out data. Check both single-threaded and parallel overhead.

## Ideas from other language implementations

### Ownership that the compiler can explain

[Lean 4.30](https://lean-lang.org/doc/reference/latest/releases/v4.30.0/) lets users preserve explicit borrow annotations through inference. Jez already infers borrowed and consumed parameters in [Counting.scala](../src/main/scala/jez/core/Counting.scala). First report where inference inserts a retain, a copy or a transition to shared ownership. Add checked internal borrow contracts for hot library helpers. Reject a contract if a value can escape through a stored closure, task or lazy result without acquiring ownership. Test recursion, weak references, finalizers and asynchronous handoff.

[Swift 6.4](https://www.swift.org/blog/swift-6.4-released/) extends borrowing through property accessors and introduces uniquely owned heap storage. Try an internal read-only slice with a lexical lifetime over immutable bytes. Start with a JSON token or a column batch. Copy only when the caller keeps the result. Prohibit suspension, owner mutation and escaping captures while the view is live. Measure allocated bytes and retained backing storage for tiny fields in large documents. [json.c](../src/main/resources/jez/json.c) already scans strings with SIMD.

### Per-function policy and richer facts

[Rust 1.101](https://blog.rust-lang.org/2026/12/24/Rust-1.101.0/) stabilized speed, size and disabled-optimization hints per function. Try size hints on cold formatting and diagnostic paths after specialization. Check whether this recovers any of the text growth above while keeping hot loops fast. LLVM size hints alone cannot turn an O2 function into an O3 pipeline.

Replace name-based native classifications with checked summaries shared by [Lowering.scala](../src/main/scala/jez/lower/Lowering.scala), fusion, ownership and [Emitter.scala](../src/main/scala/jez/llvm/Emitter.scala). Track reads, writes, escape, sharing, failure, divergence and observable cleanup separately. For eager fusion, prove that moving work across stages preserves the first failure and side effects. Keep the split expression from [audit item 1](audit.md#1-eager-fusion-changes-the-first-failure) as an oracle.

Only translate facts that meet the [LLVM IR contract](https://releases.llvm.org/23.1.0/docs/LangRef.html). For example, borrowing alone proves neither `noalias` nor `captures(none)`. A helper reading a global table needs that read represented even when its Jez result is deterministic. Start with a handful of audited runtime leaves and compare optimized IR against ThinLTO inference.

### Reuse repeated array expressions

[PLDI 2026’s RACE](https://pldi26.sigplan.org/details/pldi-2026-papers/84/Redundant-Array-Computation-Elimination) identifies related array accesses and repeated expressions across loop nests and can store results in auxiliary arrays. Begin by inspecting whether LLVM already hoists the row pointers and `a[i][k]` in [matrix.jez](../benchmarks/matrix.jez). Then test a stencil with overlapping neighboring expressions. Require proof against intervening writes and preserve zero-trip behavior and bounds failures. Charge scratch traffic against saved operations. A separate pass earns its place only if it beats LLVM on repeated real patterns.

## Algorithms and data structures

### Small selections and frequent updates

[Counter.mostCommon](../src/main/resources/jez/collections/Counter.jez) sorts all entries before taking k. Jez already has numeric radix sorting, so a heap may lose even with fewer temporary values. Compare three paths against the current output.

1. For tiny k, scan the dense count array and keep only k indices. For k = 1 use a single scan.
2. For medium k, partition indices around the cutoff as in [Rust slice selection](https://doc.rust-lang.org/std/primitive.slice.html#method.select_nth_unstable), then sort the winners. Break ties by original traversal position during selection too.
3. For large k, keep the full stable numeric path. Test negative counts, tied cutoffs, empty input, k outside the valid range and removal followed by reinsertion.

In [tables.jez](../benchmarks/tables.jez), both the count update and the membership-then-fetch pattern express two searches. Confirm probe counts after optimization. Prototype a single internal find-or-insert operation for increments, with a slot valid only until resize or mutation. Use one lookup for reads. Avoid holding a slot across a user callback. Compare integers and strings, hit-heavy and miss-heavy traffic, and deletion churn.

### Hash tables and datasets

The [current table](../src/main/resources/jez/library.jez) stores dense entries plus 16 fingerprints, overflow counters and slot indices in each 88-byte group. Test splitting the 24 bytes of metadata from the 64 bytes of indices. Misses could touch fewer cache lines while hits may incur an extra load. Measure both, along with bytes per key, probe percentiles and copy-on-write cost.

The October 2026 [braided cuckoo hashing preprint](https://arxiv.org/abs/2610.33229) gives high-probability worst-case logarithmic bounds in inverse free space for lookup, insertion and deletion. This is most interesting near saturation. Prototype only if memory pressure or long probe tails dominate. Include relocation costs, dense iteration and resize peaks in the comparison.

[Global Hash Tables Strike Back](https://www.vldb.org/pvldb/vol19/p523-marcus.pdf) revisits shared concurrent aggregation. Jez’s `_groups` can start serially and restart with partitioned work. Measure replayed rows first. Compare a specialized shared table for integer counts with partitioning and worker-local counts. Preserve first-seen group order using the minimum input ordinal. Leave order-sensitive reducers on the current path. Vary skew, cardinality, worker count and batch size. Include a single hot key to expose contention.

[DuckDB’s sort redesign](https://duckdb.org/2025/09/24/sorting-again) suggests normalizing compound keys once. Extend Jez’s existing numeric and text paths to common fixed-width tuples. Compare packed keys plus row indices against direct comparison and stable passes on individual fields. Test descending fields, null placement where applicable, equal keys, signed zero and NaN against the existing comparator. Record scratch bytes per row.

### Graph algorithms worth tracking

The [2025 directed shortest-path result](https://arxiv.org/abs/2504.17033) was improved at [ICALP 2026](https://drops.dagstuhl.de/entities/document/10.4230/LIPIcs.ICALP.2026.81) to O(m√log n + √(mn log n log log n)) for nonnegative real weights. It computes distances from one source to all vertices. [Jez’s cheapestPath](../src/main/resources/jez/graph.jez) can stop at one destination. Keep that advantage. For repeated queries, first benchmark a frozen adjacency representation with contiguous offsets, edges and distances, then a monotone radix heap for nonnegative integer costs. Compare full-source and nearby-target workloads separately. Preserve overflow and unreachable-path behavior.

## How to decide what ships

- Run differential tests with the transformation enabled and disabled in checked and release builds. Compare values, order, errors and cleanup. Add a regression for each counterexample.
- Change one variable at a time. Compare host Clang and upstream 23 at O2 first, then O3, ThinLTO and profiles independently. Repeat on arm64 and x86-64. Keep the compiler revision, target CPU, flags, input seeds and raw samples.
- Measure end-to-end programs alongside kernels. Report distribution, peak memory, allocation and reference-count traffic, binary size and build times. Investigate any repeatable regression before switching defaults. Keep workload-specific wins behind a measured dispatch rule or an opt-in profile.
