---
title: HTTP
description: Servers with functions for paths or controllers, files, events, OpenAPI, and clients.
---

`jez.http` has servers and clients. The routes of a server are functions for paths, or classes with annotations. Both speak HTTP/1.1 and [HTTP/2](#http2), also as [https](#https).

```jez
import jez.http.*
import jez.json.*

record User(id: Int, name: String)
record NewUser(name: String)

class Store {
  mt users = Map(1 -> User(1, "Anna"))
}

@path("/users")
class Users(store: Shared[Store]) extends Controller {
  @get("/{id}")
  fn find(id: Int): User+ = store.use { s => s.users.get(id) }

  @get
  fn search(name: String+, limit: Int = 20): Vector[User] =
    store.use { s => s.users.values.toVector }.filter(u => name.isEmpty || name == Some(u.name)).take(limit)

  @post
  fn create(user: NewUser): Created[User] = {
    vl made = store.use { s =>
      vl one = User(s.users.size + 1, user.name)
      s.users = s.users.updated(one.id, one)
      one
    }
    Created(made, Some("/users/${made.id}"))
  }
}

fn main(): Result[Unit, Error] = {
  vl server = Server(port = 0)
  server.add(Users(Shared(Store())))
  server.get("/health") { () => "ok" }
  server.get("/twice/{n}") { (n: Int) => n * 2 }
  vl address = server.open()?
  vl running = Future { server.run() }

  vl api = Client("http://$address")
  print(api.get("/twice/21")?.text)
  print(api.post("/users", NewUser("Bo")).json[User]())
  print(api.get("/users", Vector("name" -> "Bo")).json[Vector[User]]())
  print(api.get("/users/3"))
  server.stop()
  running.await()?
  Ok(())
}
```

```text title="Output"
Ok(42)
Ok(User(2, Bo))
Ok(Vector(User(2, Bo)))
Err(HttpError(404, GET /users/3: 404 Not Found))
```

A program that is only a server needs neither `open` nor a `Future`: `server.run()` goes on until something calls `stop`.

## Servers

`Server(port = 8080, host = "127.0.0.1", limits = HttpLimits(), connections = 10000, certificate = None)` only takes connections from the same computer. `host = "0.0.0.0"` takes them from everywhere. With port 0, the system chooses a free one.

| | |
| --- | --- |
| `server.get(path) { … }` | Answers `GET` for this path with a function, and `HEAD` too. There are also `post`, `put`, `patch` and `delete` |
| `server.route(method, path) { … }` | The same for any method |
| `server.add(controller, under = "")` | Adds all routes of a [controller](#controllers). With `under = "/api"`, their paths start with that. It also takes a `List` of controllers |
| `server.open()` | Takes the port and gives back the address. `run` does this too |
| `server.around(step, under = "")` | Puts a [step](#steps-around-requests) around the routes, for example to sign in |
| `server.files(path, folder)` | Answers with the [files](#files) of a folder |
| `server.openApi(title)` | Answers with a [description](#openapi) of all routes |
| `server.run(grace = None)` | Answers requests until `stop`. It is an error if the port isn't free |
| `server.renew(certificate)` | Uses another certificate for [https](#https) from now on |
| `server.stop(grace = Duration.zero)` | Ends `run` and all connections, after [this time](#a-clean-end) for requests that aren't answered yet |
| `server.answer(request)` | What the server would answer, without a connection. This is useful for tests |

A path can have names for its parts:

| Path | Fits |
| --- | --- |
| `/users/me` | Only this |
| `/users/{id}` | Any one part that isn't empty. `%20` and the like are already read |
| `/files/{path*}` | All parts that are left, also none |

If several fit, a written part goes before `{id}`, and that before `{path*}`. The order of the routes doesn't matter. Two routes for the same requests stop the program, unless the compiler already sees them in one controller, and so does a route that comes after the start. `/users` and `/users/` are different paths.

The server answers these itself, with JSON such as `{"title":"Not Found","status":404,"detail":"…"}` (RFC 9457):

| Status | When |
| --- | --- |
| 400 | The path has a wrong `%`, a control character, or `.` or `..` as a part |
| 404 | No route has this path |
| 405 | Routes have this path, but not with this method. `Allow` has those that are there, as for `OPTIONS` |

Over the limit of `connections`, a new one gets 503 and ends.

Many requests run at the same time, so a route can only use what can't change, and `Shared`. That is the rule of a [`Future`](/jez/library/concurrency/). A stop of the program in a route, for example for a wrong index, ends the whole server. Return a `Result` for errors that you expect.

### Parameters

The compiler sees the names and types of a function's parameters, and makes the code that reads them. The function can be written in the call, or be one with a name, as in `server.get("/users/{id}", find)`. A parameter gets its value from the first of these that fits:

| Parameter | Value |
| --- | --- |
| Has `@header("X-Reason")` or `@cookie("session")` before it | That header or cookie |
| Is a `Request` | All of the request. A function that has only this one can leave out its type: `r => …` |
| Has the name of a part of the path | That part |
| Is a number, `Bool`, text, date, or an enum whose cases have no fields | From the query, as in `?limit=5` |
| Is `Bytes` | The body as it is |
| Is anything else | The body, from JSON |

An optional one can be missing, and one with a default too. `@name("page-size")` before a parameter gives it another name in the query or the path. Annotations are only possible in functions with a name.

If values are missing or wrong, the client gets the status 400 with all of these mistakes at once. A body without `Content-Type: application/json` gives 415. A page of a stranger can make a browser send a body, but not with this type.

It is an error of the program, which the compiler reports, if a part of the path has no parameter, if two parameters would be the body, or if a type can't be read. For this, the path has to be written in the call.

### Results

| Result | Answer |
| --- | --- |
| `String`, `Bytes` | 200 with the text or the bytes |
| `T+` | 404 for `None` |
| `Unit` | 204 without a body |
| `Created[T]` | 201 with the value as JSON. `Created(user, Some("/users/7"))` also sends the address as `Location` |
| `Result[T, E]` | The answer for the value, or for the error |
| `Stream[T]` | A value as JSON on each line, while they come. `Stream[Bytes]` sends the bytes, and `Stream[Event]` server-sent events |
| `Response` | Exactly this |
| Anything else | 200 with JSON |

An error needs `fn status: Int`, or it is an `HttpError`. If it has a `message`, the client gets that, so it should say nothing secret:

```jez
import jez.http.*

enum ShopError extends Error {
  case Closed, SoldOut
  fn status: Int = this match { case Closed => 503; case SoldOut => 409 }
  fn message: String = this match { case Closed => "we open at 9"; case SoldOut => "nothing is left" }
}

fn buy(item: String, count: Int = 1): Result[String, ShopError] =
  if (count > 5) Err(ShopError.SoldOut) else Ok("$count x $item")

fn main(): Unit = {
  vl server = Server()
  server.post("/buy/{item}", buy)
  for (target : Vector("/buy/tea", "/buy/tea?count=9", "/buy/tea?count=many")) {
    vl answer = server.answer(Request("POST", target))
    print("${answer.status} ${answer.text.getOrElse("")}")
  }
}
```

```text title="Output"
200 1 x tea
409 {"title":"Conflict","status":409,"detail":"nothing is left"}
400 {"title":"Bad Request","status":400,"detail":"count: expected a whole number, found \"many\""}
```

### Controllers

A controller is a class that extends `Controller`, and only a class can be one. Its routes are the methods with one of the annotations `@get`, `@post`, `@put`, `@patch` and `@delete`. They have a path, or answer at the path of the class. `@path("/users")` before the class is what all of its paths start with.

What the class needs are its arguments, as in `Users(store)`, so `main` shows how the parts of a program belong together. With [`@service`](/jez/language/services/) before the classes, the compiler does this, and `server.add` can take all controllers of the project at once. One object answers all requests, also at the same time. So it can't have fields that change, only `Shared`, and the compiler checks that.

`Controller` is also a type like others, so a function can choose one, and a list can hold several:

```jez
import jez.http.*

class Health extends Controller {
  @get("/health")
  fn health(): String = "fine"
}

@path("/teas")
class Teas(names: Vector[String]) extends Controller {
  @get("/{id}")
  fn find(id: Int): String+ = if (id < names.size) Some(names[id]) else None
}

fn controllers(names: Vector[String]): List[Controller] = List(Health(), Teas(names))

fn main(): Unit = {
  vl server = Server()
  server.add(controllers(Vector("Mint", "Rooibos")), under = "/api")
  print(server.answer(Request("GET", "/api/health")).text)
  print(server.answer(Request("GET", "/api/teas/1")).text)
}
```

```text title="Output"
Ok(fine)
Ok(Rooibos)
```

## Steps around requests

`server.around(step, under = "")` puts a function around all routes, or those whose path starts with `under`. It gets the request and a function for the rest of the way. So it can answer itself, change the request or change the answer. The first step is around all others.

```jez
import jez.http.*
import jez.json.*

record Order(id: Int, tea: String, count: Int = 1)

fn main(): Unit = {
  vl server = Server()
  server.around(logRequests(line => print("log: ${line.split(" ").drop(2).take(3).join(" ")}")))
  server.around(bearerAuth(token => if (sameSecret(token, "t-123")) Some("anna") else None), under = "/orders")
  server.around((request, next) => next(request).withHeader("X-Shop", "tea"))
  server.get("/orders/{id}") { (id: Int, request: Request) => Order(id, "for ${request.note("user")}") }
  server.openApi("Tea shop")

  print(server.answer(Request("GET", "/orders/7")).status)
  vl answer = server.answer(Request("GET", "/orders/7", Headers("Authorization" -> "Bearer t-123")))
  print(answer.headers.get("X-Shop"))
  print(answer.json[Order]())
  vl api = server.answer(Request("GET", "/openapi.json")).json[Json]().getOrElse(Json.Null)
  print(api.components.schemas.Order.required)
}
```

```text title="Output"
log: GET /orders/7 401
401
log: GET /orders/7 200
Some(tea)
Ok(Order(7, for Some(anna), 1))
log: GET /openapi.json 200
["id","tea"]
```

| Step | What it does |
| --- | --- |
| `logRequests(write = print)` | Gives `write` a line with the time, the client, the method, the path, the status and how long it took. The query isn't in it, because it can have secrets |
| `basicAuth((name, password) => …, realm = "jez")` | Asks for a name and a password. Without a right one, the answer is 401. `request.note("user")` is the name |
| `bearerAuth(token => …)` | The same for a token. The function gives back whose it is, or `None` |
| `cors(origins, methods, headers, exposed, credentials = false, maxAge = 10.minutes)` | Lets pages of other origins, such as `https://app.example.com`, use the server. `"*"` stands for all |
| `onlyOwnPages(trusted = Vector())` | Answers 403 if a page of another site has made a browser send a request that changes something. A server that knows its users by a cookie needs this |
| `compress(least = 1000)` | Sends texts from this size on with gzip, to those who can read it |

`sameSecret(a, b)` compares two texts in a time that doesn't say how much of them is the same. `request.withNote(name, text)` leaves a note for the steps and routes behind, and `request.note(name)` reads it. `request.remote` is the address of the client.

`under` compares the parts of a path as the routes do, so `/%6frders/7` can't get around a step. Steps are used by many requests at once, so the compiler checks them like routes.

## Files

`server.files("/static", "public", maxAge = 1.hours)` answers with the files in the folder `public`. For a folder in it, that is its `index.html`.

- **Browsers ask each time** whether a file has changed, and get 304 if not. With `maxAge`, they don't ask for that long.
- **Parts:** a client can go on with a download, or jump in a video.
- **Large files** go out in parts and need no memory for the whole.
- **Hidden files** such as `.env` aren't there for clients, except in `.well-known`. No path leads out of the folder. But a link in the folder can, if someone has put it there.

`Response.ofFile(path, request, kind = "")` answers with one file. Without `request`, it can't answer with 304 or a part. The `Content-Type` comes from the name, or is `kind`.

## Bodies as streams

A parameter `Stream[Bytes]` gets the body while the client sends it, and a result can be a [stream](/jez/library/streams/) too. So bodies of any size go through a server that needs little memory:

```jez
import jez.http.*
import jez.stream.*

record Order(id: Int, item: String)

fn main(): Result[Unit, Error] = {
  vl server = Server(port = 0)
  server.post("/size") { (body: Stream[Bytes]) =>
    body.foldLeft(0L, (n, part) => n + part.size.toLong).map(n => "$n bytes").mapErr(e => HttpError(400, e.message))
  }
  server.post("/orders") { (orders: Stream[Order]) => orders.filter(o => o.item != "tea") }
  vl address = server.open()?
  vl running = Future { server.run() }

  vl client = Client("http://$address")
  vl parts = Stream.iterate("some text\n".toBytes, b => b).take(100000)
  print(client.send(Request.ofStream("POST", "/size", parts))?.text?)
  vl orders = Stream(Order(1, "tea"), Order(2, "milk"))
  vl answer = client.stream(Request.ofJsonStream("POST", "/orders", orders))?
  answer.jsonStream[Order]().foreach(o => print(o))?
  server.stop()
  running.await()?
  Ok(())
}
```

```text title="Output"
1000000 bytes
Order(2, milk)
```

- **`Stream[Order]` as a parameter** reads a value of JSON from each line. The client has to send `application/jsonl`.
- **[Steps](#steps-around-requests) run before the body is read,** so a sign-in can refuse a request without it. They see an empty `body`.
- **`bodySize` doesn't count here.** Each part has to arrive within `idle`. To limit the size, count it as above.
- **A body in parts can be read once.** If nobody reads all of it, an HTTP/1.1 connection ends after the answer.
- **If the stream of an answer ends with an error,** the connection breaks off, because the status is out already. So the client knows that something is missing. `recover` can send something else instead.
- **`Response.ofStream(stream, kind, status)`, `Response.ofJsonStream` and `Response.ofEvents`** make such answers with more headers or another status.

For clients:

| | |
| --- | --- |
| `Request.ofStream(method, path, stream, kind)` | Sends a body in parts, with `client.send` or `client.stream` |
| `Request.ofJsonStream(method, path, stream)` | Sends a value as JSON on each line |
| `client.stream(request)` | The answer as soon as its headers are there. `response.stream` has the body, `response.jsonStream[T]()` its lines and `response.events` server-sent events |

`client.stream` takes a connection for itself, which ends with the stream. Its `timeout` is for the headers and then for each part. Both use HTTP/1.1.

## Answers in parts

`Response.inParts(kind) { out => … }` sends what the function gives to `out.send(text)`, `out.sendBytes(bytes)` or `out.sendJson(value)`, at once. These give back false when the client is gone. `out.sendJson` puts each value on a line of its own, so `Response.inParts("application/jsonl")` can send any number of them. For values that are already there, `Response.ofJsonLines(values)` is simpler, and `jsonLines[T]()` reads such a body.

`Response.events { out => … }` is for server-sent events, which a page gets with `EventSource`:

```jez
import jez.http.*
import jez.time.*

fn main(): Result[Unit, Error] = {
  vl server = Server(port = 0)
  server.get("/clock") { (from: Int) => Response.events { out =>
    mt n = from
    while (out.send(Event("$n", "tick", id = "$n"))) {
      n += 1
      sleep(10.milliseconds)
    }
  } }
  vl address = server.open()?
  vl running = Future { server.run() }

  vl api = Client("http://$address")
  api.events(Request("GET", "/clock?from=5"), event => {
    print("${event.name} ${event.data}")
    event.data != "7"
  })?
  server.stop(1.seconds)
  running.await()?
  Ok(())
}
```

```text title="Output"
tick 5
tick 6
tick 7
```

`Event(data, name = "message", id = "", retry = None)` is one message. After a lost connection, a browser asks again and sends the last `id` in the header `Last-Event-ID`. `out.keepAlive()` sends something that clients ignore, so that others in between don't close the connection in a long silence.

A `Client` reads events with `client.events(request, use)`, and any body in parts with `client.receive(request, use)`, until `use` gives back false. Its `timeout` is then for each part.

## WebSockets

On a WebSocket, both sides can send messages at any time. `server.socket` has a function for each connection, which lasts as long as the function runs. This is a chat with a [topic](/jez/library/streams/#one-sender-many-readers) for each message that somebody sends:

```jez
import jez.http.*
import jez.stream.*
import jez.time.*

fn main(): Result[Unit, Error] = {
  vl server = Server(port = 0)
  vl room = Topic[String]()
  server.socket("/chat/{name}") { socket =>
    vl name = socket.request.params["name"]
    vl news = Future { room.stream.foreach(text => { socket.send(text); () }) }
    socket.texts.foreach(text => room.send("$name: $text"))
    news.cancel()
  }
  vl address = server.open()?
  vl running = Future { server.run() }

  vl client = Client("ws://$address")
  vl anna = client.socket("/chat/anna")?
  vl ben = client.socket("/chat/ben")?
  while (room.readers < 2) sleep(1.milliseconds)
  anna.send("hello")
  print(ben.texts.headOption())
  ben.send("hi")
  print(anna.texts.take(2).toVector())
  anna.close()
  ben.close()
  server.stop()
  running.await()?
  Ok(())
}
```

```text title="Output"
Ok(Some(anna: hello))
Ok(Vector(anna: hello, ben: hi))
```

Both sides have the same `WebSocket`, and several `Future`s can use it at once:

| | |
| --- | --- |
| `socket.texts` | A stream of the texts that arrive |
| `socket.jsonMessages[T]()` | The same, with each one read from JSON |
| `socket.messages` | Texts and bytes, as `Message.Text(text)` and `Message.Binary(bytes)` |
| `socket.send(text)`, `sendBytes`, `sendJson` | Send a message, and give back whether the connection is still open |
| `socket.close(code = 1000, reason = "")` | Says goodbye, and waits up to 2 seconds for the answer |
| `socket.closing` | The `code` and `reason` of the other side, after it has closed |
| `socket.request` | The request that began this, with `params`, headers and what steps have noted |

- **The streams end when the connection closes.** They end with an error if it broke off, or if the other side broke the rules.
- **Nothing piles up.** If this side doesn't read, the other one has to wait, and `send` waits if the other side is slower.
- **[Steps](#steps-around-requests) run before a connection opens,** so a sign-in works as for all other routes.
- **Only pages of the same host can connect.** Browsers send cookies with these requests too, so the page of a stranger could otherwise act for the user. `server.socket(path, chat, origins = Vector("https://example.com"))` allows others, and `"*"` all of them. Programs that aren't browsers can always connect.
- **`protocols = Vector("chat.v2", "chat.v1")`** names what the messages can mean. The connection gets the first one that the client knows, as `socket.protocol`.
- **A message can have up to `bodySize`,** which is 10 MB if the server's `limits` don't say otherwise.
- **After a silence as long as `idle`,** each side asks whether the other one still lives. If no answer comes in the same time, the connection ends.
- **When a server stops,** it says goodbye with the code 1001.

A client also knows the addresses `wss://…`, `http://…` and `https://…`. In a browser, it is `new WebSocket("wss://example.com/chat/anna")`. WebSockets use HTTP/1.1, which browsers choose by themselves, and messages aren't compressed.

## Cookies and forms

`response.withCookie(Cookie("session", token, Some(8.hours)))` sends a cookie, and `response.withoutCookie("session")` makes a browser forget it. `Cookie(name, value, maxAge = None, path = "/", domain = None, isSecure = true, isHidden = true, sameSite = "Lax")` has safe rules by default: it only comes back over https, scripts can't read it, and forms of other sites don't send it. `request.cookie("session")` reads it.

| | |
| --- | --- |
| `request.form` | The fields of a form, as pairs of texts |
| `request.formParts` | All parts of a form with files. A `FormPart` has `name`, `body`, `fileName` and `kind`. `fileName` is what the client says, so it isn't safe as a path |
| `Request.ofForm(path, "name" -> "Anna")` | A request with a form, for `client.send` |
| `Request.ofParts(path, FormPart("photo", bytes, Some("a.png"), "image/png"))` | The same with files |

## A clean end

`server.stop()` ends everything at once. `server.stop(10.seconds)` takes no new requests, and gives those that have started this time to finish. `run` gives back when all of them are over.

`server.run(Some(10.seconds))` does the same when the system ends the program (SIGTERM), or for Ctrl-C. So a new version of a server can take over without losing a request. A second Ctrl-C ends the program at once.

## OpenAPI

`server.openApi("Tea shop", version = "1.0.0", path = "/openapi.json")` answers with a description of all routes in OpenAPI 3.1. Other programs make documentation or clients of it. The compiler knows the parameters, bodies and results of the routes, so nothing has to be written twice. Annotations such as `@name` count too.

- **A route that gives back a `Response`** has an unknown answer there.
- **Files** and the description itself aren't in it.
- **The names** of functions and methods are the `operationId`, and the class of a controller is the tag.

## Clients

`Client(base, timeout = 30.seconds, headers = Headers(), limits = HttpLimits(), redirects = 10, trust = None)` puts `base` before each path, so with `https://a.example/v1` the path `/users` is `https://a.example/v1/users`. A path can also be a complete address, and without a `base` it has to be.

| | |
| --- | --- |
| `client.get(path, query, headers)` | `query = Vector("name" -> "Anna")` is written behind the path. `delete` is the same |
| `client.post(path, body, headers)` | Sends the body as JSON. There are also `put` and `patch` |
| `.json[User]()` | Reads the answer from JSON, directly on the result of these |
| `client.send(request)` | Sends any `Request` |

All but `send` give an `HttpError` for a status from 400 on. Its `response` is what the server answered. `send` gives back every answer, and only has an error if there is none.

- **Connections stay open** for up to 30 seconds and are used again. Several `Future`s can share a client.
- **Answers with gzip** are asked for and unpacked, up to the limit `bodySize`.
- **`timeout` is for all of a request,** with connecting, redirects and the whole answer.
- **Redirects** are followed, up to 10. After 303, and for a `POST` after 301 or 302, the client goes on with `GET` and without a body. After 307 and 308, it sends the same request again. It can't do that with a body in parts, so then it gives back the answer with the redirect.
- **`headers` only go to the server of `base`,** so a key for it is safe there. After a redirect to another server, `Authorization` and `Cookie` aren't sent either.
- **If a connection that was open already ends without an answer,** the client tries once more with a new one. It doesn't do that for `POST` and `PATCH`, because the server could have done the work.

`Url.encode(text)` makes a text safe for a part of a path, and `Url.query("name" -> "Anna", …)` makes a query.

## https

A `Client` only needs an address with `https://`. For a server, `Certificate.read` of [`jez.net`](/jez/library/network/#tls) reads its certificate and key:

```jez
import jez.http.*
import jez.net.*

fn main(): Unit = Certificate.read("cert.pem", "key.pem") match {
  case Err(e) => print(e.message)
  case Ok(certificate) =>
    vl server = Server(port = 8443, certificate = Some(certificate))
    server.get("/hello") { () => "Hello" }
    server.run()
}
```

```text title="Output"
can't read cert.pem: No such file or directory
```

- **A client checks who the server is.** Its certificate has to be for this name, not too old, and signed by someone the system trusts. `Client(base, trust = Some(Trust.read("company.pem")?))` also trusts the certificates in a file. The check can't be switched off.
- **A redirect from https to http** isn't followed. The client gives back the answer with the redirect.
- **A new certificate** doesn't need a new start of the server: read it and call `server.renew(certificate)`. Requests on open connections go on.
- **A server speaks either https or http.** For both, run two of them.

https needs OpenSSL 3, as [Network](/jez/library/network/#tls) explains.

## HTTP/2

Programs don't have to do anything for it:

- **With https,** both sides agree on it while they greet each other. Browsers, `curl` and the `Client` of jez all use HTTP/2 then.
- **Without https,** a server also understands clients that start with HTTP/2, as with `curl --http2-prior-knowledge`. That is for proxies in front of it. A `Client` uses HTTP/1.1 for `http://`.

Many requests share a connection, and answers come in any order. A server works on up to 100 requests of one connection at the same time, each in its own `Future`. If a client gives up a request, its `Future` is cancelled. The order of the work on a connection isn't fixed, unlike with HTTP/1.1.

Handlers see the same `Request`, with a `Host`. `client.stream`, `client.receive`, `client.events`, bodies in parts from a client and `HttpConnection` stay with HTTP/1.1.

## Messages

| | |
| --- | --- |
| `Request(method, target, headers, body)` | `target` is the address without the host, such as `/users?name=Anna` |
| `request.path`, `request.queryText` | The two parts of `target`, still with `%` for special characters |
| `request.query("name")` | The first value with this name in the query, or `None`. `queries` has all pairs |
| `request.params["id"]` | A part of the path, in a server with routes |
| `request.cookie("session")` | The first cookie with this name |
| `request.json[NewUser]()` | The body from JSON. The error is 400 with all mistakes, or 415 without `Content-Type: application/json` |
| `Response(status, headers, body)` | `isSuccess` is true from 200 to 299 |
| `Response.ofText(text, status = 200)` | An answer with text in UTF-8 |
| `Response.ofJson(value, status = 200)` | An answer with JSON |
| `response.json[User]()` | The body from JSON, with the error 502 if it is wrong |
| `text` | The body of either as text, or an error if it isn't UTF-8 |

`response.withHeader(name, value)` gives back the answer with another header.

Headers and body can be left out. The body of a request is always there as a whole, as `Bytes`.

`Headers` keep their order. Small and capital letters are the same in names, and a name can be there several times:

```jez
import jez.http.*

fn main(): Unit = {
  vl headers = Headers("Accept" -> "text/html", "accept" -> "text/plain")
  print(headers.get("ACCEPT"))
  print(headers.all("Accept"))
  print(headers.updated("Accept", "*/*").add("X-Id", "7"))
}
```

```text title="Output"
Some(text/html)
Vector(text/html, text/plain)
Headers(Accept: */*, X-Id: 7)
```

Line ends in a value become spaces, so nobody can add a header with them. A wrong name stops the program.

`HttpConnection` writes `Content-Length`, `Transfer-Encoding` and `Connection` itself. It leaves out your own, except that `"Connection" -> "close"` ends the connection after the message. It also adds `Date` or `Host` if you don't.

## One connection

Below servers and clients is `HttpConnection`, for one [`Connection`](/jez/library/network/). It is useful for something that `Server` can't do, such as an answer in parts:

```jez
import jez.http.*
import jez.net.*

fn answer(connection: Connection): Unit = {
  vl http = HttpConnection(connection)
  mt goesOn = true
  while (goesOn) http.readRequest() match {
    case Ok(Some(request)) =>
      vl response = request.path match {
        case "/hello" => Response.ofText("Hello, ${request.queryText}!")
        case _        => Response(404)
      }
      goesOn = http.write(response).isOk && http.isOpen
    case Ok(None) => goesOn = false
    case Err(e) =>
      http.reject(e)
      goesOn = false
  }
  http.close()
}

fn main(): Result[Unit, Error] = {
  vl listener = Listener.open(0)?
  vl server = Future { listener.serve(answer) }

  vl http = HttpConnection(Connection.open("localhost", listener.address.port)?)
  http.send(Request("GET", "/hello?Anna"))?
  vl response = http.readResponse()?
  print("${response.status} ${response.text}")
  http.send(Request("GET", "/other"))?
  print(http.readResponse()?.status)
  Ok(())
}
```

```text title="Output"
200 Ok(Hello, Anna!)
404
```

As a server:

| | |
| --- | --- |
| `http.readRequest()` | Waits for the next request. `None` if the client has finished, or has sent nothing for a while |
| `http.write(response)` | Answers the last request |
| `http.startParts(response)`, `http.writePart(bytes)`, `http.endParts()` | Answers in parts, if the size isn't known before |
| `http.reject(error)` | Tells the client what was wrong with its request, and ends the connection |
| `http.isOpen` | Whether another message can follow |
| `http.close()` | Ends the connection so that the last answer still arrives. This can wait for the client for up to 2 seconds |

Answers to `HEAD` and those with the status 204 or 304 go out without their body.

As a client, `http.send(request)` and `http.readResponse()` belong together. If `http.isOpen` is still true after that, the same connection can take the next request.

## Limits

`HttpLimits(bodySize = 1000000L)` changes one of these. `Server`, `Client` and `HttpConnection` take it as `limits`:

| Limit | Default | What a client gets that goes over it |
| --- | --- | --- |
| `headSize` | 32,768 bytes for the first line and the headers | 431, or 414 if the address is too long |
| `headerCount` | 100 | 431 |
| `bodySize` | 10 MB | 413 |
| `idle` | 60 seconds without a new request | The connection ends |
| `headTime` | 10 seconds for all of the headers | 408 |
| `bodyTime` | 5 minutes for all of the body | 408 |

With HTTP/2, these also hold for each request, and headers that are much too large end the connection. Unfinished bodies on one connection share `bodySize`: over that, only the oldest one goes on.

The times are for the whole, so sending one byte now and then doesn't help. All limits except `idle` are also for the answers that a client reads. A `Client` has its `timeout` instead of the times. An `HttpConnection` waits for the start of an answer for the `timeout` of the connection.

## Errors

An `HttpError` has a `message`, a `status`, and for a `Client` the `response` of the server if there was one:

| Status | Meaning |
| --- | --- |
| 400 and others from 400 on | The request is wrong. `reject` answers with this status |
| 408, 504 | The client or the server took too long |
| 502 | The server's answer is wrong |
| 0 | The connection has failed, or the address is wrong |

If two servers in a row understand a request differently, someone can hide a second request in it. So everything that isn't clear is an error, even if other servers allow it: lines that end without CR LF, headers that go on in the next line, a space before the colon, two lengths, a length together with chunks, a missing or second `Host`, or a length after the body.

## All functions

The API has everything about [`jez.http`](/jez/api/jez.http/).
