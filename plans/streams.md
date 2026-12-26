# Plan: streams and WebSockets

Values that arrive over time, with steps on them, as WebFlux's `Flux` has. Then bodies of `jez.http` as streams, and WebSockets on top. Written on 2026-12-25. All stages are done.

## Decisions

- **`Stream[T]` is a package, `jez.stream`.** It needs `jez.time`, and most programs need neither.
- **The reader pulls.** Each step asks the one before it for the next element, so nothing is read before someone wants it, and memory stays small. A stream does nothing until something reads it, and reading it again starts again.
- **Errors end a stream.** So whatever reads one gives back a `Result`: `stream.foreach(x => …)?`. Steps can fail with `tryMap`, try again with `retry`, and go on with something else with `recover`.
- **No `for (x : stream)`,** because the error would have no place.
- **Steps that do several things at once are written out:** `mapParallel(8, f)`, `merge`, `ahead(100)`. All others run in the reader's `Future`. What nobody reads any more is cancelled.
- **Functions in steps can't use changeable data from outside,** as in a `Future`. `foreach` and `foldLeft` can, because they run where they are called.
- **No `Mono` and no general `Monad`.** A `Future` and a `Result` with `?` do that already.

## Stages

| Stage | Content | Done when |
| --- | --- | --- |
| 0, done | `jez.stream`: sources, steps, `Topic` for many readers | Nothing leaks or races when a reader stops early |
| 1, done | Bodies of requests and answers as streams, for servers and clients | A body larger than the memory limit goes through a server |
| 2, done | WebSockets for servers and clients | Browsers' rules hold, also for damaged frames |

## Streams in HTTP

- **A parameter `body: Stream[Bytes]`** makes a route get its body in parts. The steps around it, such as a sign-in, run before anything of the body is read. `Stream[Order]` reads a value of JSON from each line.
- **`Stream[Order]` as a result** sends a value on each line, and `Response.ofStream(bytes, kind)` any bytes.
- **The client** has `client.stream(request)`, whose answer has its body as `response.stream`, and `Request.ofStream` for a body that it sends.
- **`bodySize` doesn't count for streams.** Each part has to arrive within `idle`.
- **If a stream fails in the middle of an answer,** the connection breaks off, so that nobody takes the rest for all of it.

## WebSockets

- **`server.socket("/chat/{room}") { socket => … }`** answers the handshake, and the connection lives as long as the function.
- **`socket.messages` is a stream,** and `socket.send(text)` waits until the message is out.
- **Pages of strangers are refused** by comparing `Origin` with `Host`, unless the route allows them, because browsers send cookies with these requests too.
- **HTTP/1.1 only at first.** Browsers fall back to it by themselves.
- **No compression at first.** It is optional, and has a history of memory problems.
- **The answer to a goodbye waits until all messages before it are read,** for a second at most. A client that sends a question and closes at once still gets its answer.
- **Up to 64 KB of messages wait on each side.** With only one, 200,000 small messages took seven times as long.

## Checked

On 2026-12-25, only on the Mac:

- **Streams and WebSockets** neither leak nor race, with 1 and 4 workers, with and without TLS.
- **A body of 300 MB** went through a server that took 10 MB of memory, with HTTP/1.1 and HTTP/2.
- **WebSockets** understand Java's client and Node.js. `SocketRulesSuite` has wrong frames and handshakes for both sides.
- **Speed on one connection, with both sides in the same program:** 20,000 questions and answers per second one after the other, 465,000 messages per second at once, and 2,700 MB per second with messages of 1 MB.
- **2,000 open connections** took about 50 KB each.
