# Jez audit

Working tree based on `1e5651e`, after the first round of fixes. This covers the findings from the 26 December 2026 audit. A checked box is done or decided, with the result under [Results](#results). What stays open says why.

**Start with eager collection fusion.** Splitting one expression into two statements changes which error occurs. A regression test for that case will also provide the first check for a general way to compare optimized and unoptimized programs.

The six critical findings have fixes and regression tests in [SemanticsSuite](../src/test/scala/jez/SemanticsSuite.scala), [GraphSuite](../src/test/scala/jez/GraphSuite.scala) and [SqlToolSuite](../src/test/scala/jez/SqlToolSuite.scala). They covered argument evaluation, lazy captures, range counts, NaN keys, overflowing path costs and concurrent migrations. The formatter check also passed on rerun. Broader verification remains open.

| Priority | Evidence | Work |
| --- | --- | --- |
| P1 | Reproduced during the audit | Five behavior defects and two diagnostic test failures |
| P1 | Source review | HTTP, SQL, stream lifetimes, compiler rules and runtime verification |
| P2 | Experiments | Measure performance, then select optimizations |
| Design | Proposals | Package boundaries, derivation and dependency injection |

Paths below are relative to the [compiler](../src/main/scala/jez/), [library](../src/main/resources/jez/) or [test suites](../src/test/scala/jez/). The examples use the audited behavior. Run each regression in development and release modes unless a test specifically covers the compiler.

## P1 · Reproduced defects

### 1. Eager fusion changes the first failure

- [x] Preserve the evaluation order of eager operations in [Lowering.scala](../src/main/scala/jez/lower/Lowering.scala) and [Chains.scala](../src/main/scala/jez/lower/Chains.scala).

Run these bodies separately.

```scala
print(Vector(1, 0).map(x => 10 / x).map(x => Array(1)[x]).sum)
```

```scala
vl divided = Vector(1, 0).map(x => 10 / x)
print(divided.map(x => Array(1)[x]).sum)
```

The fused expression reports an invalid index of 10. The second version reports division by zero. The whole-traversal shortcut in `joined` bypasses the termination check. A callback can have no writes and still stop or diverge.

**Done when** both versions report division by zero at the first map, including the correct source location. Add competing failures, short-circuiting, observable writes and an explicit lazy control to `ChainSuite`. Keep proven-safe chains fused and check the loop count and `benchmarks/pipelines.jez`.

### 2. Sequence pattern coverage rejects an exhaustive match

- [x] Teach [Coverage.scala](../src/main/scala/jez/typed/Coverage.scala) to reason about overlapping lengths.

```scala
fn count(v: Vector[Int]): Int = v match {
  case Vector() => 0
  case Vector(x, rest*) => 1
}
```

The compiler claims `Vector(_)` is missing. The second case covers every nonempty vector. Model exact lengths and lower bounds from rest patterns, then check the element constraints on their intersections.

**Done when** this example compiles, genuinely incomplete matches report an uncovered example, and guards do not make a partial match appear exhaustive. Test arrays, lists, vectors, nested tuples, alternatives and unreachable prefixes.

### 3. Counter subtraction overflows before computing the difference

- [x] Fix subtraction in [Counter.jez](../src/main/resources/jez/collections/Counter.jez).

```scala
import jez.collections.Counter
fn main(): Unit = {
  vl x = Counter[Int]().add(1, -2147483648)
  print(x - x)
}
```

Development stops while negating the minimum Int. Release prints `Counter()`. Compute the difference directly or widen first and check the final result.

**Done when** equal minima cancel in both modes, zero entries disappear and genuine overflow follows the documented numeric policy. Include a missing key and a small negative minuend.

### 4. Duration rejects representable conversions

- [x] Replace the whole-second cutoffs in [time/lengths.jez](../src/main/resources/jez/time/lengths.jez) with exact bounds for seconds and fractional remainders.

```scala
import jez.time.*
fn main(): Unit = print(9223372036L.seconds.toNanoseconds)
```

The result should be `9223372036000000000`. It fits in Long. The microsecond conversion has the same boundary problem by inspection.

**Done when** both units accept the maximum and minimum representable results, reject one unit beyond each end and handle normalized negative fractional durations correctly.

### 5. Public JSON values can produce invalid wire output

- [x] Validate public number tokens in [json/json.jez](../src/main/resources/jez/json/json.jez) before they reach the raw writer in `json.c`.

```scala
import jez.json.*
fn main(): Unit = {
  print(Json.Number("01").toJson)
  print(Json.Number("abc").toJson)
}
```

Both strings are emitted verbatim. Neither is a valid [JSON number](https://www.rfc-editor.org/rfc/rfc8259#section-6). Prefer a fallible public constructor and an internal path for already validated parser tokens. Preserve exact digits and avoid revalidating parsed numbers on every write.

**Done when** text, byte and streaming writers produce parseable JSON or an explicit error. Cover leading zeros, incomplete exponents, arbitrary precision and nonfinite numbers originating in YAML. Specify how structural equality differs from JSON Patch comparisons of numbers and object fields.

## P1 · Test failures and verification

- [x] **NumberSuite.scala** — The Avro diagnostic changed from `'Avro' has no 'write'` to `Avro has no member 'write'`. Pick the intended wording and align the assertion. Keep the location check.
- [x] **LoopPatternSuite.scala** — An invalid tuple pattern in a map now also triggers an unused-result error. Suppress the secondary error when typing already failed. Test discarded results separately on valid code.
- [x] **Full run** — Run `sbt test` after the fixes in the normal and `JEZ_THREADS=several` configurations. The post-fix run covered 578 tests in 14 suites after reruns. The two diagnostic suites above were outside that selection.
- [x] **Timeout diagnosis** — The one-worker DatasetWorkersSuite sanitizer test passed in isolation. Several SQL and formatter checks also passed on rerun. Collect last progress, worker stacks and load before killing a timed-out process. Separate resource-heavy sanitizer jobs if contention is confirmed.
- [x] **Extend the critical regression tests** — Compare generated ranges against a BigInt oracle. Exercise lazy captures returned through Shared and sent through channels. Test NaN keys in grouping and joins. Interrupt a real nontransactional migration after execution and before recording success, then verify recovery and pool reuse. The existing test simulates the pending ledger entry.

## P1 · Service behavior to verify

These findings come from source inspection. Add tests that demonstrate each failure before changing the implementation.

### HTTP redirects

- [x] Replace path concatenation in [http/client.jez](../src/main/resources/jez/http/client.jez) with structured reference resolution shared by base URL joining and redirects. Check `Request.path` in `http/messages.jez` too.

For a base ending in `/a/b?x=1`, `../c` should resolve to `/c`. Both an empty reference and `#section` should preserve the original path and query in the request target. Run the [RFC 3986 resolution examples](https://www.rfc-editor.org/rfc/rfc3986.html#section-5.4), including query-only, scheme-relative and encoded-dot cases. Test method and body handling separately for 301, 302, 303, 307 and 308.

### SQL transactions

- [x] **Unknown commit outcome** — In [sql/sql.jez](../src/main/resources/jez/sql/sql.jez) and [sql/postgres.jez](../packages/postgres/src/postgres.jez), distinguish confirmed commit, confirmed rollback and lost acknowledgement. Correct the documentation promising rollback on every error or cancellation. Test a disconnect after COMMIT reaches the server. Require a known retryable outcome or an idempotency strategy for automatic retries.
- [x] **Nested options** — Savepoint creation ignores isolation and read-only options. Specify inheritance or reject incompatible requests. Test both.
- [x] **Lease lifetime** — Check whether an escaped child handle can query after its savepoint ends and whether overlapping sibling scopes can interfere. Test failed savepoint cleanup and a cancelled cursor followed by immediate lease reuse. Dispose of connections with uncertain protocol state.

### Streams and topics

- [x] In [streams.jez](../src/main/resources/jez/streams.jez), give subscriptions an idempotent cleanup path on completion, early take, timeout, failure and cancellation. An open idle Topic can keep an abandoned reader until later sends fill its queue or the topic closes.
- [x] Repeatedly subscribe, take one item and stop. Leave the topic open and idle. Check reader count, retained bytes and send latency. Preserve slow-reader errors. Document that a send can still contend for locks.
- [x] Test timed `grouped` with mutable and immutable elements. It starts a producer Future, but the explicit stream transfer list in `Lowering.scala` omits this method. Determine whether the internal channel checks already cover it.

## P1 · Compiler and runtime foundations

| Work | Where to start | Completion criterion |
| --- | --- | --- |
| [x] Define observable evaluation rules | `lower/Lowering.scala`, `lower/Chains.scala` | Specify argument order, eager and lazy callbacks, short-circuiting, failures, cancellation and observable lifetimes. Compare optimized runs with selected passes disabled. |
| [x] Replace name-based assumptions | `lower/Lowering.scala`, `lower/Sharing.scala` | Native declarations describe ownership, reads, writes, determinism, stopping, suspension and transfers between threads. Unknown calls block unsafe rewrites. A new combinator cannot silently omit a transfer check. |
| [x] Separate arithmetic policy from library origin | `lower/Lowering.scala`, `typed/Types.scala` | Make wrapping, checked and saturating operations explicit. Document promotions, narrowing, shifts, signed division and sizes. Compare scalar, generic and library arithmetic in both modes. Clarify binary floating versus exact Decimal terminology. |
| [x] Verify compiler passes | `Compiler.scala`, `core/Checker.scala`, `Main.scala` | Check Core after inlining and loop rewriting. Verify ownership, exits and reuse separately. Compile representative exported generic instantiations in packages without a main. Explain what each check command covers. |
| [x] Improve diagnostics and maintainability | `typed/Bodies.scala`, `lower/Lowering.scala`, `library.jez` | Separate numeric rules, intrinsic declarations and collection planning. Share diagnostic IDs and spans with the editor. Define intentional discard and ignored Result behavior. Express generic requirements for ordering, hash keys, serialization and shareability. |
| [x] Clarify the lexical grammar | `syntax/Lexer.scala` | Decide whether repeated digit separators are valid. Test Unicode digits, combining marks, identifiers and formatter round trips. |
| [x] Strengthen lifetime and scheduling tests | `core/Counting.scala`, `futures.c`, `llvm/Threads.scala` | Diagnose retention cycles and abandoned callbacks. Test scoped child cancellation and joining. Explicitly vary worker counts. Add macOS arm64 coverage alongside Linux and compare scalar and SIMD math. |

## P2 · Performance experiments

Treat these as hypotheses. Check outputs, failure order and resource lifetimes before accepting a speedup.

### Measurement

- [x] Separate cold startup, steady-state execution and cold versus warm builds. The existing harness times all Jez rounds including startup and only the warmed half of Java rounds. Move printing outside kernel timing and validate every repetition.
- [x] Interleave implementations, retain raw samples, report medians and variation, and record CPU, worker count and toolchain. Compare a hand loop, unfused eager chain, fused chain and lazy chain. Add matched C++ or Rust reference kernels.
- [x] Measure the costs omitted by the first six release benchmarks, especially aliased array snapshots, migration locking, compiler latency, code size and idle memory.

### Compiler and runtime

| Experiment | Measurements |
| --- | --- |
| [x] Replace repeated whole-program ownership passes with a caller work queue and strongly connected components | Pass count, functions revisited, compile time and generated reference operations |
| [x] Instrument borrowing, reuse and copy-on-write. Try chunked persistent storage for retained versions | Allocation bytes, atomic operations, reuse hits, bytes copied and peak RSS |
| [x] Trim idle allocator chunks and cached fiber stacks after bursts | Virtual space versus resident memory, page faults and second-burst p99 latency. Each worker can cache 64 stacks of 8 MiB each. |
| [x] Separate optimization level from checked arithmetic and time each build stage | Front end, specialization, Core, LLVM, C cache and linking. Compare checked optimized builds with fast development builds. |
| [x] Limit specialization of cold functions and compare dispatch strategies | Native text size, emitted IR, compile time and instruction-cache misses at 1, 4 and 32 targets |
| [x] Split the combined C runtime into dependency-aware cached objects | Cold, warm and single-component rebuilds. Compare ordinary linking, LTO and [profile-guided optimization](https://clang.llvm.org/docs/UsersManual.html#profile-guided-optimization) on held-out workloads. |

### Standard library

| Experiment | Measurements and constraints |
| --- | --- |
| [x] Compare lists and ordered trees directly instead of materializing arrays | Equal inputs, early mismatch, different lengths, allocations and callback order |
| [x] Use bounded selection for small `Counter.mostCommon(k)` and project OrderedMap keys and values directly | Skew, sparse maps, tie order, copied bytes and k from zero to half the input |
| [x] Try sparse sampling for small samples and 32-bit rejection sampling for large integer ranges | Distribution, draws per output, temporary memory and reproducible seeded sequences |
| [x] Separate file replacement, append and scoped buffered writing | Small writes, close failures, retry behavior and throughput |
| [x] Use UTF-8 cursors, optional sparse offsets and a linear-time fallback for repetitive substring searches | ASCII and multibyte workloads. Document scalar values versus graphemes and separate full case folding from simple case conversion. |
| [x] Make dataset compaction depend on selection density and retained bytes. Evaluate memory-budgeted joins when the right side exceeds RAM. | Compare with the fixed 1,024-row threshold. Track skew, spill bytes, row order and RSS. Try factorized aggregates only where regrouping preserves semantics. |
| [x] Compare pairwise and compensated floating-point reductions | Numerical error, reproducibility, worker count and architecture, especially for Half inputs |
| [x] Share byte readers, source locations and field metadata across formats | Compare whole documents with every small chunk boundary. Cover duplicate fields, null versus absent, schema evolution and exact decimals. |
| [x] Test sketches and persistent indexes against exact reference models | Error distributions across seeds, merges, retained versions and touching intervals |
| [x] Measure service behavior under load before changing synchronization | Fixed concurrency, p50 and p99 latency, slow consumers, retained readers and occupied database connections |

Relevant research includes [Perceus](https://www.microsoft.com/en-us/research/publication/perceus-garbage-free-reference-counting-with-reuse/), [Data Chunk Compaction](https://duckdb.org/library/data-chunk-compaction/), [Saving Private Hash Join](https://duckdb.org/library/saving-private-hash-join-vldb/) and [Adaptive Factorization](https://duckdb.org/library/factorization/).

## Design · Packages and dependency injection

- [ ] Pilot extraction with graph algorithms. Preserve convenient imports through a bundled distribution. Verify private library access, dependency declarations and package tests.
- [ ] Separate HTTP transport from generated bindings. Measure cache invalidation when a single package changes.
- [x] Separate PostgreSQL protocol code from generated bindings, and define a versioned native interface, see [the plan](packages.md).
- [ ] Share typed metadata for record and enum fields, defaults, aliases, recursive references, annotations and source locations. Keep format-specific conversions in packages. Extract JSON after defining the shared data model used by the other formats and HTTP.

Before implementing [the services plan](services.md), settle the following questions.

- [x] **Identity** — Distinguish global objects, per-injection services and caller-owned inputs. Test two roots with independent settings.
- [x] **Lifetime** — Define shutdown, reverse-order cleanup, partial construction and cancellation. Preserve caller ownership of supplied resources.
- [x] **Discovery** — Make ordering explicit where it affects routing or middleware. Detect duplicate routes across controllers. Define how provider discovery responds to renamed files and unreachable broken bodies.
- [x] **Binding** — Specify aliases, generic arguments, variance, optional defaults and list replacement. Reject indirect aliases to mutable Shared state.
- [x] **Inspection** — Show selected providers, rejected candidates, cycles and construction order. Compare generated wiring with hand-written constructors for startup allocations, binary size and route dispatch.

Keep the existing LLVM backend, reference counting and contiguous collection defaults while these experiments run. Revisit larger replacements only if measurements identify a specific bottleneck.

## Results

### Defects and services

- The five defects are fixed, with tests. `Json.Number(digits)` is now `Json.number(text)`, which refuses what isn't a number in JSON.
- **HTTP:** one function resolves addresses for the base of a client and for redirects. The examples of RFC 3986 are tests. A body that is sent in parts isn't sent again after a 307 or 308, and the program gets the redirect.
- **SQL:** a commit whose answer got lost gives `SqlProblem.Unknown`. Nested transactions inherit the options and refuse others. A handle whose block has ended no longer works, and a connection in an unknown state is closed.
- **Streams:** a topic forgets readers that stopped, also without a new message. `grouped(size)` works without a `Future`, and with a time it is `groupedWithin(size, limit)`.
- **Full run:** all 94 suites, with one worker thread and with several. It found a crash: a program built for several threads that waited for a topic before any `Future` had started ended with a segmentation fault instead of "the program is stuck". That is fixed. The other two failures were an old expectation about `NaN` in records and a sample with a branch that can't be reached. These and the suites near the fix passed afterwards; the full run wasn't repeated.
- **Timeouts of tests** now show the output so far, the processor time, the load and the stacks. Contention wasn't confirmed, so the sanitizer jobs stay where they are.

### Compiler and runtime foundations

- **Rules:** the page "Order of evaluation" has them. `JEZ_WITHOUT` leaves out steps of the compiler, and `PassSuite` compares programs with and without each one.
- **Natives** say what they do in `_native(...)`, and no list of names is left. Channels and `Future`s check what goes into them where they are made, so a new function on top of them can't miss it.
- **Arithmetic:** `jez.math` has `wrapping…`, `checked…` and `saturating…`.
- **Checks:** Core is checked after each step. `jez check` also looks at the machine code of packages without a program. Functions with type parameters are tried with `Int`, or left out if that doesn't fit.
- **Lifetimes:** `jez run --memory` shows what is never freed. The workflow has a job for Macs, only when it is started by hand, because those computers cost more.
- **Diagnostics:** a changed copy or a `Future` that nobody uses is an error. A `Result` that nobody looks at is allowed, and `vl _ = f()` shows the intention, which [the page about errors](../docs/src/content/docs/language/errors.md) says now. Whether it should be an error is open, because that breaks programs. Errors have a place and a text, which the editor shares. They get no IDs: the texts are what people search for, and nothing needs to turn an error off. `library.jez` isn't split, because all of it is one unit for the compiler either way.

### Measurements

On an M4 Pro with 14 cores, with `benchmarks/run.py`, which now times each round without printing, takes turns, keeps the samples and compares all results.

| Loop over a million numbers | Median |
| --- | --- |
| C | 0.10 ms |
| By hand in jez | 0.10 ms |
| Chain of steps | 0.11 ms |
| Chain without fusion | 1.23 ms |
| Lazy chain | 0.11 ms |

| Changed because of a measurement | Before | After |
| --- | --- | --- |
| Finding `"aaa…b"` in 200,000 times `a` | 64 ms | 0.2 ms |
| 10 random elements of a million | 49 µs | under 1 µs |
| A million random numbers from a range with more than 2^31 | 10.4 ms | 5.0 ms |
| Two sorted maps with 200,000 entries that differ at the start | 385 µs | under 1 µs |
| Adding to a file from an earlier run | not possible | `File.append` |

`RandomSuite` checks that a small sample is still the start of the same shuffle. Numbers from ranges with more than 2^31 values differ from before for the same seed.

| Measured and left as it is | Why |
| --- | --- |
| Sorting freed objects earlier | `shapes` gets slower after its first rounds, from 5 to 22 ms, because its objects end up in a random order. With a limit of 2,048 instead of 32,768 it takes 6.5 ms, but `chain` goes from 10.8 to 18.0 ms and `functions` from 5.5 to 9.0 ms. The best next target for the allocator. |
| Level of optimization for development builds | `-O1` saves 0.45 of 2.9 s for a program with datasets and nothing for small ones. `-O0` saves half, but programs take twice as long. |
| Passes for ownership, a cache for each C file | clang takes 1.7 of 2.9 s for datasets. The runtime is compiled once and kept, so splitting it helps only those who change it. |
| `Counter.mostCommon(10)` of 100,000 values | 0.28 ms, the same as for half of them |
| Keys of an `OrderedMap` with 100,000 entries | 1.4 ms, for a new set that needs its table anyway |
| Memory after 15,000 `Future`s | 32 MB stay resident, and 98 MB at the most |
| Many small writes | 18 µs each, because each one opens the file. That is what makes `Ok` mean that the text is stored. The page says to join small parts. |
| Compensated sums | A million times `0.1` gives 100000.00000133. The order is part of the result of `sum`, so it stays. |

Not measured, because no program needs it yet: chunked storage for old versions, limits for specialization, profiles for clang, joins larger than the memory, and services under load. They wait for a real case.

### Packages

`graph.jez` was tried as a package of its own. It uses about 30 private functions of the library, `_get` alone in 76 places. Outside of the library none of them exist, on purpose: they skip the checks that keep programs safe. So `jez.graph` stays with the compiler. Later, `postgres` and `avro` became [native packages](packages.md), which may use such functions through an interface with a version. Nothing that is planned depends on the open boxes. The five questions are answered in [the services plan](services.md).
