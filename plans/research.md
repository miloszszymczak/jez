# What recent compiler and algorithms research offers Jez

26 December 2026 · Companion to the [remaining audit findings](audit.md). The measurements below cover the current checkout on one Apple Silicon machine. The first measured changes are documented below.

**The optimization report is built: `jez build --report`.** Jez knows where a collection came from, which functions can fail and when a value has its last use. LLVM sees much less of this after lowering. The most useful work is to preserve that information, check it, then measure which copies, calls and reference counts disappear.

| Order | Experiment | Evidence to collect | State on 26 December 2026 |
| --- | --- | --- | --- |
| 1 | Map LLVM remarks and Jez decisions to source locations | Explain one missed optimization in each of `matrix`, `pipelines` and `tables` | **Done**, see [the report](#the-optimization-report) |
| 2 | Compare upstream LLVM 23, optimization levels and cross-module inlining separately | Runtime, code size and cold and cached build times | **Done** on arm64: O3, ThinLTO and [upstream LLVM 23](#upstream-llvm-23), none is a clear gain. **Open:** x86-64 |
| 3 | Specialize small top-k queries and single-lookup map updates | Bytes allocated, probes and latency across input sizes | **Done**, see [counts](#counts-and-updates) |
| 4 | Infer and verify borrowing and effects, then introduce scoped views | Copies, reference-count operations and failure order | Effects of natives are declared. Borrowed elements, checked contracts and views of texts are **done**, see [borrowing](#borrowing-in-loops) and [views](#views-of-texts) |
| 5 | Try specialized dataset aggregation and compound sort keys | Peak memory, throughput, output order and scaling by core count | **Done**, see [groups and sort keys](#groups-and-sort-keys-of-datasets) |

## The optimization report

`jez build --report` prints what the compiler did with loops and chains. A loop in the internal tree carries its place in the source, which has no part in comparing trees. Only with a report does the LLVM text get these places, as the location of each loop and without anything for debuggers, and clang writes a record of its loop vectorizer. Without the option, `matrix` and `pipelines` are byte for byte the same as before. `ReportSuite` tests it.

| Program | What it explains |
| --- | --- |
| `matrix` | The inner loop of `multiply` checks indexes once and works on 2 elements at once. `trace` reads `a[i][i]`: only `a[i]` can be checked before the loop, and the length of each row can't. |
| `pipelines` | All four chains share one loop. The sum of `Double` stays with one element at a time, because another order gives another result. So does `foldLeft` with `a * 31 + b`. |
| `tables` | The loops over words and counts make up to 2 and 3 new references to a text in each round. The loop over words makes none any more, see [borrowing](#borrowing-in-loops). The one over an `MtMap` still does, because its body could change the map. |

What it can't tell yet: loops in functions of the library that aren't part of a chain, copies of collections that are shared, and whether an alias or the cost kept LLVM from it, beyond LLVM's own words.

## Counts and updates

Best of 9 runs on an M4 Pro, for 300,000 values. The first number is for 1,000 different keys, the second for 100,000.

| Work | Before | After |
| --- | ---: | ---: |
| `counter.mostCommon(10)` | 4 / 581 µs | under 1 / 25 µs |
| `counter.mostCommon(100)` | 4 / 511 µs | 4 / 26 µs |
| `mostCommon` of half of them | 4 / 539 µs | 5 / 530 µs |
| `counts[key] += 1` with `Int` | 2.2 / 4.0 ms | 1.2 / 2.5 ms |
| `counts[key] += 1` with `String` | 8.0 / 10.7 ms | 6.3 / 8.8 ms |
| `Counter.from` with 300,000 different numbers | 4.8 ms | 3.7 ms |

- **`mostCommon`** keeps a heap of the best ones if it needs at most a 16th of them, and sorts everything otherwise. A count and its position are one `Long`, so equal counts come in the same order both ways. The middle path with a partition wasn't needed: the heap only touches what beats its smallest entry.
- **`counts[key] += 1`** searches once. The right side can change the map, so the position is checked again before writing, and searched again if the key has moved.
- **`Counter` and `groupBy`** calculate the hash of a new key once instead of twice.

## Borrowing in loops

A loop such as `for (word : words) counts[word] = 1` made two references to each word: one for the name `word`, and one that `counts` gave up again if it had the key already. On one thread that is cheap. But threads that share the words have to change these counts in turns. Neither half helps alone, so both are built:

- **Elements of a `Vector`, a `Set` or a `Map` are borrowed.** These collections never change, and a loop holds on to its collection until it ends. So `Lowering` marks such a read as steady, and `Counting` gives the element a name without a reference. This only happens inside a loop that began with the collection, since a name elsewhere could keep the other elements alive for too long. Whoever keeps the element, such as a field, a lambda or a task, still makes a reference of its own. An `Array`, `MtVector`, `MtSet` or `MtMap` can change meanwhile, so nothing is different for them.
- **`@_lent` is a contract for a parameter in the library.** The function has to borrow it and makes a reference only where it keeps it. `_put` and `_putBack` of a table and `_addTo` of `Counter` have it for the key. `Counting` rejects it for a function that calls itself at its end, because giving the argument up afterwards would need more and more stack.
- **`Leftovers.borrowed` checks the finished tree** in tests: no function gives up, stores, returns or hands over a parameter that it borrowed, or a part of one. This covers the parameters that `Counting` chose as well. It doesn't cover borrowed elements, for which `BorrowSuite` runs with AddressSanitizer.

100,000 texts per thread, best of 15 runs on an M4 Pro. All threads fill maps of their own from the same collection.

| Work | Before | After |
| --- | ---: | ---: |
| 8 threads, all with the same single text | 46.1 ms | 1.1 ms |
| 8 threads, 8 texts, from records | 34.9 ms | 1.4 ms |
| 8 threads, 1,000 texts, from records | 4.0 ms | 1.4 ms |
| 1 thread, 1,000 texts, from records | 0.80 ms | 0.63 ms |
| 1 thread, `Counter.from` with 300,000 texts | 3.5 ms | 3.1 ms |
| 1 thread, 100,000 new keys | 3.4 ms | 3.4 ms |

Of 31 benchmark programs, none gets clearly slower. `tables` stays the same, because its time goes into hashes and searching.

## Views of texts

`line.split(",")[1].toInt` made a text for every part of the line, only to read one number. The new step [Views](../src/main/scala/jez/core/Views.scala) turns the name of such a part into three locals: the text, and where the part starts and ends in it. The result of `split` becomes the text and one array of places. Functions that only look at a text get a copy that takes a view, such as `toInt`, `startsWith`, the search in a map, or a lambda in a chain.

**A view isn't a type of the language or a value at runtime**, so nothing has to forbid that it escapes. The step only makes one if it sees everything that happens to it. Where something keeps the part, the program copies it there, for example when a map adds a new key. The text is an ordinary local that `Counting` keeps alive, so waiting in a `Future` or a change of threads can't break anything either.

There is no view in these cases:

- The part would be copied more often than before, or is copied in any case.
- Something else uses the text up while the view is needed, such as `text + "."`. That could then no longer add to it in place.
- Outside of loops, a loop follows that has nothing to do with the part. It would keep a large text alive for a small part.
- The text is in something that can change, such as an `mt` or a field of a class.

100,000 lines with four fields, best of 11 runs on an M4 Pro:

| Work for each line | Copies | Views |
| --- | ---: | ---: |
| `l.split(",")[1].toInt` | 6.0 ms | 2.6 ms |
| count by the third field | 7.1 ms | 4.7 ms |
| sum of one field by another | 8.2 ms | 5.6 ms |
| `l.trim.size` | 1.17 ms | 0.32 ms |
| `l.take(5) == "user1"` | 0.74 ms | 0.40 ms |
| `l[4:5].toInt` | 0.60 ms | 0.55 ms |
| all words of one text as keys of a map | 19.8 ms | 14.0 ms |

A program that splits one text into a million lines and reads a number from each needs 91 MB at most instead of 150 MB.

Builds take up to 0.03 s longer (`datasets`: 3.38 → 3.41 s). No program in `benchmarks` takes texts apart, so their executables stay the same.

`ViewSuite` compares programs with and without the step on random texts, with characters of up to four bytes, and runs them with AddressSanitizer.

**Left out, because nothing measured asks for them yet:** views of JSON tokens, since the reader puts its texts into records, which keep them, and already shares the names of fields. Views of column batches, since a chain already reads the columns in place.

## Groups and sort keys of datasets

2,000,000 rows, best of 9 runs on an M4 Pro with 10 fast and 4 slow cores. With 1 worker, 500,000 rows:

| Work | Before | After | 1 worker |
| --- | ---: | ---: | ---: |
| count by 10 groups | 3.1 ms | 1.3 ms | same |
| count where 90 % of the rows have one key | 8.7 ms | 2.3 ms | same |
| count by a text, 101 groups | 21.2 ms | 3.3 ms | same |
| count by a text, 5,000 groups | 15.9 ms | 10.7 ms | same |
| count by 500,000 groups | 6.1 ms | 6.6 ms | same |
| `agg` of all rows | 10.6 ms | 1.4 ms | same |
| `sorted(shop, day)` | 108 ms | 23 ms | 133 → 11 ms |
| `sorted(shop, desc(city), id)` | 173 ms | 36 ms | 204 → 22 ms |
| `sorted(city)` | 61 ms | 20 ms | 19 → 9 ms |
| `sorted(day, some)` | 10.5 ms | 10.9 ms | 16 → 5 ms |

"Same" means within 5 %, which is as much as unchanged work differs between runs. In runs that took turns, a `sum` or `avg` of decimal numbers took 2 to 6 % longer on all cores, so up to 0.4 ms, and about 1 % longer with 1 worker.

**Groups:** each thread now finds the groups of rows that follow each other, and one thread merges them in order. So the first row still decides the order of the groups, without a number for each row. The groups from the start on one thread stay, so no row is read twice. This needs aggregates whose parts can be merged exactly: `count`, `min`, `max`, `first`, `last`, and `sum` of whole numbers in release builds. A `sum` or `avg` of decimal numbers would be rounded in another way, so it still gives each group to one thread. So does everything with many groups. That way no longer calculates the hash of a text twice.

**Sort keys:** several keys become one number of 63 bits, or two. For each key, this only takes the bits between the lowest and the highest value, and leaves out the start that all texts share. The existing radix sort then does the work. Only rows whose numbers can't tell them apart are compared. `sorted(shop, day)` needed 311 MB at most instead of 351 MB in a program of its own.

**What didn't work:** two numbers for `sorted(desc(price), id)` took 50 to 70 % longer than comparing. Several numbers of which one is large are still compared.

**Cost:** a small program takes about 0.2 s longer to build with a group, and 0.4 s with its first compound sort. Others in the same program add little.

`DatasetKeysSuite` compares both with the general ways, for 1, 2 and 8 workers and with ThreadSanitizer. This includes NaN, -0.0, the largest numbers, bytes of 0 at the end of texts, and no rows at all.

**Not tried:** a hash table that all threads share. It could help with many groups, which take as long as before, but needs atomic operations for each row.

## Upstream LLVM 23

The official build of LLVM 23.1.5 against Apple clang 21, both with `-O2`, for the same processor (`apple-m1`) and with Apple's linker. jez needs no change for it: it uses the `clang` that comes first in the `PATH`. `SDKROOT` was set to the output of `xcrun --show-sdk-path`.

| What | LLVM 23 against Apple's clang |
| --- | --- |
| `chain`, `deques`, `prefixes`, `trees` | 4 to 7 % faster, also with the order of the runs swapped |
| `words` | 3 to 4 % slower |
| The other 26 benchmarks | within about 4 % |
| `sorted(price)` of 2,000,000 rows | about 25 % slower with all cores, the same with one |
| `l[4:5].toInt` | 17 % slower |
| Executables | 0.3 % smaller in all |
| Build with the runtime in the cache | small programs the same, `datasets` 3.3 → 3.0 s, 24 operations on datasets 10.1 → 8.3 s |
| Build without a cache | 3.4 → 3.0 s |

Mixing both compilers showed where this comes from. The gains and the slower sort are in the code of the program, and the slower `toInt` is in the runtime in C. For the sort, leaving out vectorization or unrolling changed nothing. Its exact cause is not known.

**O3 with LLVM 23** is no gain either: of 12 benchmarks, `chain` and `functions` got 16 to 17 % slower, `deques` and `prefixes` 5 to 7 %, and only `tables` 5 % faster.

Six suites passed with LLVM 23: Semantics, ExactNumber, Pass, Json, Dataset and Collection. Those that need sanitizers were not run, because their libraries were left out of the download.

**Decision:** jez stays with the `clang` of the system. The differences are small and go both ways, and a compiler of its own would be a download of 870 MB.

## Linking the runtime with ThinLTO

`-flto=thin` for the program and the C runtime, with a cache of its own, against ordinary linking. Eight runs each in turns, the median of the last 20 rounds.

| Program | Ordinary | ThinLTO | Build, ordinary → ThinLTO |
| --- | ---: | ---: | ---: |
| tables | 7.47 ms | 8.31 ms | 1.04 → 1.11 s |
| words | 1.10 ms | 1.13 ms | 0.87 → 0.93 s |
| sorted | 20.41 ms | 19.82 ms | 1.39 → 1.47 s |
| trees | 5.60 ms | 5.64 ms | 0.87 → 0.91 s |
| datasets | 4.44 ms | 4.93 ms | 3.13 → 3.55 s |

Nothing gets clearly faster, two get slower, and every build takes longer. What runs most often is in the emitted text already. Linking stays as it is.

## First optimizer results

The baseline is `cc0713a`, which already includes the eager fusion fix. All builds used the same compiler options, Apple Clang 21.0.0 on arm64 and Temurin 25.0.5.1. The [regression suite](../src/test/scala/jez/OptimizerSuite.scala) covers all three changes.

### Compiler work

1. [Loops](../src/main/scala/jez/core/Loops.scala), [Exits](../src/main/scala/jez/core/Exits.scala) and [Parting](../src/main/scala/jez/core/Parting.scala) now build their function result indexes once per pass. Previously each function could rebuild an index of the whole program. Local type environments remain separate. Parting runs inside Counting.
2. [Counting](../src/main/scala/jez/core/Counting.scala) now revisits a function and its direct callers when another parameter changes from borrowed to owned. Each round visits affected functions in the original order and starts from their uncounted bodies. This handles cycles and decisions made by callers.

Each cell gives median **milliseconds / MB allocated** on the compiler thread. These are isolated pass costs. A compiler invocation also pays for startup, type checking, lowering, other passes, LLVM and linking.

| Program and pass | Baseline | Shared indexes | Plus selective ownership analysis | Plus helper analysis |
| --- | ---: | ---: | ---: | ---: |
| datasets · Loops | 21.48 / 88.73 | 1.86 / 3.52 | 1.75 / 3.55 | 1.66 / 3.31 |
| datasets · Exits | 10.42 / 31.83 | 5.97 / 10.17 | 5.93 / 10.17 | 3.95 / 7.88 |
| datasets · Counting | 98.31 / 241.26 | 79.75 / 157.56 | 52.24 / 100.10 | 40.88 / 85.60 |
| tables · Loops | 1.25 / 3.02 | 0.58 / 0.29 | 0.47 / 0.29 | 0.50 / 0.32 |
| tables · Exits | 0.24 / 0.34 | 0.24 / 0.34 | 0.24 / 0.34 | 0.22 / 0.34 |
| tables · Counting | 9.31 / 15.20 | 8.71 / 12.81 | 6.31 / 8.21 | 6.36 / 7.21 |

Run the [pass benchmark](../src/test/scala/jez/OptimizerBench.scala) from the project root. For comparisons with an earlier revision, use the same benchmark source in both builds.

```sh
sbt 'Test / runMain jez.OptimizerBench benchmarks/tables.jez benchmarks/datasets.jez'
```

Each JVM lowered both programs in that order, with 15 warm-ups and 21 samples per pass. The table takes the median of three JVM medians per version. JVM compilation and garbage collection introduce variation even in unchanged passes. For example, Counting on datasets ranged from 39.91 to 52.01 ms in the final build. Attribute the ownership improvement to the isolated comparison of 79.75 to 52.24 ms.

### Generated code

3. Loops can now check bounds once across calls to helpers whose bodies only read data and compute values. The proof follows other helpers, rejects recursion and unknown operations, and leaves each call in its original position. A failed guard takes the original checked loop.

The [moving-window benchmark](../benchmarks/loopcalls.jez) processes a varying prefix of two arrays. Build it with `jez build --release benchmarks/loopcalls.jez` on each revision. The executable prints 40 checksums and a line of per-round nanosecond timings. Alternate the order of the two executables for ten runs each, compare every checksum and take the median of the final 20 rounds per run.

| Version | Median round | Range of run medians | ARM64 instructions in update |
| --- | ---: | ---: | ---: |
| Baseline | 10.193 ms | 10.047–10.636 ms | 53 |
| Optimized | 1.623 ms | 1.615–1.684 ms | 183 |

The two compiler-only changes produced the same executable as the baseline for this case. With helper analysis, the loop ran **6.28× faster**. Disassembly showed four-lane SIMD plus a scalar fallback. The additional code is the cost of the fast path. A simpler pointwise scaling example already compiled identically with both versions.

The release executables for `matrix`, `pipelines`, `tables` and `datasets` were byte-identical across baseline and final builds. Outputs matched for all five benchmarks. Repeat on x86-64 before generalizing the ARM64 result.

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

[LLVM 23.1.8](https://github.com/llvm/llvm-project/releases/tag/llvmorg-23.1.8) is the latest upstream stable release I found. The local Apple version has separate numbering. The [comparison](#upstream-llvm-23) used 23.1.5, the newest one with a build for Macs.

- **Make missed optimizations actionable today.** *Done as `--report`, see above.* The local remarks reported `<unknown>:0:0`. The idea was: preserve source spans through specialization, inlining and fusion. Emit LLVM line tables with inlined call sites. Offer a diagnostic build that keeps IR and captures [vectorizer remarks](https://llvm.org/docs/Vectorizers.html) including `-Rpass-analysis=loop-vectorize`. Pair these with reasons from [Loops.scala](../src/main/scala/jez/core/Loops.scala) and [Chains.scala](../src/main/scala/jez/lower/Chains.scala). Distinguish an unproven bound from an alias check or a cost-model decision. Keep this optional to measure its compile-time cost.
- **Test LLVM 23 at the runtime boundary.** [LLVM 23 changes](https://releases.llvm.org/23.1.0/docs/ReleaseNotes.html) include target-feature compatibility checks even for `alwaysinline`, narrower accepted assume bundles and point-of-definition semantics for `dereferenceable`. Test baseline and specialized AVX2/FMA paths independently when enabling LTO. Verify IR on each supported toolchain. Never rely on a pointer attribute to preserve a buffer across resize or release.
- **Expose small C helpers to the optimizer.** *ThinLTO on both sides gained nothing, see above.* Jez emits a whole program but links separately cached native objects. Compare ordinary linking with [ThinLTO](https://clang.llvm.org/docs/ThinLTO.html) on both sides, then try a small bitcode module of frequently called leaf helpers if full runtime import costs too much. Key caches by toolchain, target, features, flags and input content. Check actual imported functions and surviving calls. Measure the extra link time on a one-line edit.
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

*Built, see [counts and updates](#counts-and-updates). What follows is the plan it came from.* [Counter.mostCommon](../src/main/resources/jez/collections/Counter.jez) sorted all entries before taking k. Jez already has numeric radix sorting, so a heap may lose even with fewer temporary values. Compare three paths against the current output.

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
