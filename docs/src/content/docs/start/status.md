---
title: What works today
description: Which parts of jez the compiler handles, and which are decided but not built yet.
---

For most of the syntax that isn't built yet, the compiler says that it "can't be compiled yet". Parts of the standard library that are missing are reported as not defined.

| Part | Works today | Decided, doesn't run yet |
| --- | --- | --- |
| [Basics](/jez/language/basics/) | Numbers, also [small ones](/jez/language/basics/#small-numbers) such as `Byte` and `Half`, `ULong`, `Bool`, `vl`, `mt`, values outside functions, blocks, `if`, tuples | |
| [Functions](/jez/language/functions/) | Defaults, named arguments, lambdas, partly applied functions, functions inside functions, `xs: Int*`, `body: => T`, `main` with arguments or a `Result`, types inside functions, parameters that are taken apart | |
| [Records and enums](/jez/language/records-and-enums/) | `copy`, also with paths, values in the body, annotations for names in files, `==`, methods, companions, shared fields of an enum, `match`, also for collections, `Color.values` | |
| [Classes and traits](/jez/language/classes-and-traits/) | Fields, methods, `override`, `super`, extensions, also with traits for types of the library, single objects | |
| [Services](/jez/language/services/) | `@service` before classes, objects and functions, `inject`, lists of services, `Shared` ones | |
| [Generics](/jez/language/generics/) | Type parameters, requirements, `Ordered`, `in` and `out`, type aliases | |
| [Loops](/jez/language/loops/) | `for`, `while`, ranges, `yield` | |
| [Errors and missing values](/jez/language/errors/) | `User+`, `Result`, `?`, loops over them, their methods, `Error` | |
| [Files and packages](/jez/language/files-and-packages/) | Imports of definitions, whole packages and what is in types | |
| [Projects](/jez/start/projects/) | `project.jp`, `jez new`, `run`, `build`, `check`, `test` and `doc`, `jez check --services`, reports on loops with `jez build --report` | |
| [Packages of others](/jez/start/packages/) | From Git and folders, with a lock file, and from an index | The index at [`jez-lang/index`](https://github.com/jez-lang/index) has no packages yet |
| [Tests](/jez/start/tests/) | `@test`, `check`, `given`, `when`, `then` | |
| [Editors](/jez/start/editors/) | `jez lsp` with extensions for VS Code and Zed, `jez format` | The extensions aren't in the stores of the editors yet |
| [Memory](/jez/language/memory/) | Reference counting, changes in place, `weak` fields | |
| [Arrays](/jez/library/arrays/) | All of it | |
| [Exact numbers](/jez/library/decimal/) | `Decimal` with 38 digits, `Rounding`, in JSON, YAML, HOCON, CSV and Datasets | |
| [Strings and characters](/jez/library/strings/) | Joining, comparing, slices, methods, `Bytes`, `input` | |
| [Collections](/jez/library/collections/) | `List`, `Vector`, `Map`, `Set`, their `Mt` versions, `SortedMap`, `SortedSet`, methods, slices, chains of steps as one loop, `xs.lazy` | |
| [More collections](/jez/library/more-collections/) | `Counter`, `MultiMap`, `BiMap`, `OrderedMap`, `OrderedSet`, `MtDeque`, `MtKeyedQueue`, `MtLruCache`, `MtDisjointSet`, `Span`, `RangeSet`, `RangeMap`, `IntervalIndex`, `BitSet`, `PrefixMap` | |
| [Graphs](/jez/library/graphs/) | `jez.graph` | |
| [Datasets](/jez/library/datasets/) | Filters, groups, joins, sorting, windows, CSV and JSON files, also larger than memory, work on all processor cores | |
| [Sketches](/jez/library/sketches/) | `HyperLogLog`, `Quantiles`, `HeavyHitters`, `BloomFilter`, `Sample`, estimates in a `Dataset` | |
| [Files](/jez/library/files/) | `File` with `read`, `write`, `readBytes`, `writeBytes` and `close` | |
| [JSON](/jez/library/json/) | `toJson`, `Json.read`, `Json.parse`, all mistakes at once, bytes, reaching in with dots, changes, schemas, JSON Pointer, JSONPath, patches, reading and writing piece by piece | |
| [YAML](/jez/library/yaml/) | `Yaml.read`, `Yaml.parse`, several documents, `toYaml`, `YamlDocument`, which keeps comments and layout | |
| [HOCON](/jez/library/hocon/) | `Hocon.load`, `Hocon.read`, `Hocon.parse`, includes, references, `toHocon`, `HoconDocument`, which keeps comments and layout | |
| [Avro](/jez/library/avro/) | The package `avro`: schemas from types, `Dataset.readAvro`, `writeAvro`, changed schemas, `toAvro`, messages with a fingerprint | The schema registry and remote calls |
| [Concurrency](/jez/library/concurrency/) | `Future`, `await`, time limits, cancelling, `sleep`, `Shared`, `Channel`, `xs.parallel` | |
| [Streams](/jez/library/streams/) | `jez.stream`: `Stream` with steps, several things at once, errors, time limits, and `Topic` for many readers | |
| [Network](/jez/library/network/) | `jez.net`: connections over TCP, listeners, time limits, TLS | |
| [HTTP](/jez/library/http/) | `jez.http`: `Server` with functions for paths and controllers with annotations, `Client`, JSON, limits, HTTP/1.1 and HTTP/2, https, steps, files, forms, cookies, gzip, bodies as streams, server-sent events, WebSockets, a clean end, OpenAPI | |
| [SQL](/jez/library/sql/) | `jez.sql` and the packages `postgres`, `sqlite` and `mysql`: safe values in queries, queries from code on fields, rows as records, `COPY`, messages, transactions, results as streams, TLS, migrations, `jez sql check` | |
| [Dates and time](/jez/library/time/) | `jez.time` | |
| [Random numbers and math](/jez/library/random-math/) | `jez.math`, `jez.math.precise`, `jez.math.vector`, `jez.random` | |
