---
title: Services
description: How @service and inject create the parts of a program and pass them to each other.
---

A larger program has parts that need each other: a controller needs a store and a mailer, and the mailer needs settings. With `@service` before a class, `inject` creates it and passes it to the others. What a class needs are its parameters, as always.

```jez
record Settings(shop: String)

trait Mailer { fn send(to: String): String }

@service
class ShopMailer(settings: Settings) extends Mailer {
  fn send(to: String): String = "${settings.shop} writes to $to"
}

@service
class App(mailer: Mailer) {
  fn run(): Unit = print(mailer.send("Ann"))
}

fn main(): Unit = inject[App](Settings("Tea shop")).run()
```

```text title="Output"
Tea shop writes to Ann
```

The compiler decides what goes where, and writes the same code that you would write by hand: `App(ShopMailer(Settings("Tea shop")))`. A part that is missing is an error of the compiler, and nothing looks for parts while the program runs.

`@service` and `inject` need no import. A function of the program with the name `inject` counts first.

## What a parameter gets

| Parameter | Gets |
| --- | --- |
| `Mailer`, `ShopMailer` | The one that fits. Several are an error |
| `Mailer+` | The one that fits, or `None` |
| `List[Mailer]`, `Vector[Mailer]` | All that fit, in the order of their files and lines |
| `Shared[Store]` | The service `Store` in a [`Shared`](/jez/library/concurrency/), the same for all that ask for it |

It comes from the first of these that has something:

1. The values in the call of `inject`, by their types. For a list, they replace all services.
2. The services
3. The default value of the parameter

Each service exists once for each call of `inject`, and only if something needs it. Two calls share nothing but the values that both get.

If two fit, ask for the class itself, or pass one to `inject`:

```jez
trait Mailer

@service
class Post extends Mailer

@service
class Pigeon extends Mailer

@service
class App(mailer: Mailer)

fn main(): Unit = {
  inject[App]()
}
```

```text title="Compiler error"
test.jez:13:3: 'mailer' of App (test.jez:9:1) needs one Mailer, but 2 services fit: Post (test.jez:3:1) and Pigeon (test.jez:6:1). Ask for one of these types, or pass one to 'inject'
  inject[App]()
  ^
```

It is also an error if services need each other in a circle, or if nothing needs a value that you pass.

## A web shop

This shop has a file for each part. The settings and what sends mails:

```jez title="shop/mail.jez"
record Settings(name: String, sender: String)

trait Mailer { fn send(to: String, text: String): Unit }

@service
private class ShopMailer(settings: Settings) extends Mailer {
  fn send(to: String, text: String): Unit = print("${settings.sender} to $to: $text")
}
```

Other files only see the trait, because the class is `private`. The stock changes, and requests come at the same time, so the controllers ask for a `Shared[Stock]`:

```jez title="shop/stock.jez"
@service
class Stock {
  private mt left = Map("mint" -> 3, "rooibos" -> 5)

  fn of(tea: String): Int+ = left.get(tea)

  fn take(tea: String, count: Int): Bool = {
    vl now = left.get(tea).getOrElse(0)
    if (now < count) false
    else {
      left = left.updated(tea, now - count)
      true
    }
  }
}
```

Two [controllers](/jez/library/http/#controllers) use the same stock:

```jez title="shop/teas.jez"
import jez.http.*

@service @path("/teas")
class Teas(stock: Shared[Stock]) extends Controller {
  @get("/{name}")
  fn left(name: String): Int+ = stock.use(s => s.of(name))
}
```

```jez title="shop/orders.jez"
import jez.http.*

record SoldOut(tea: String) extends Error {
  fn status: Int = 409
  fn message: String = "there isn't enough $tea"
}

@service @path("/orders")
class Orders(stock: Shared[Stock], mailer: Mailer) extends Controller {
  @post("/{tea}")
  fn create(tea: String, count: Int, email: String): Result[String, SoldOut] =
    if (stock.use(s => s.take(tea, count))) {
      mailer.send(email, "$count x $tea")
      Ok("thank you")
    }
    else Err(SoldOut(tea))
}
```

`main` names none of them. The `App` asks for all controllers, so a new one only needs its own file:

```jez
import jez.http.*
import shop.Settings

@service
class App(controllers: List[Controller]) {
  fn server(): Server = {
    vl server = Server(port = 8080)
    server.add(controllers)
    server
  }
}

fn main(): Unit = {
  vl server = inject[App](Settings("Tea shop", "shop@example.com")).server()
  vl order = Request("POST", "/orders/mint?count=2&email=ann@example.com")
  for (request : Vector(order, order, Request("GET", "/teas/mint"))) {
    vl answer = server.answer(request)
    print("${answer.status} ${answer.text.getOrElse("")}")
  }
}
```

```text title="Output"
shop@example.com to ann@example.com: 2 x mint
200 thank you
409 {"title":"Conflict","status":409,"detail":"there isn't enough mint"}
200 1
```

```text title="jez check --services"
main.jez:14:15: inject[App]
  1. Stock (shop/stock.jez:1:1)
  2. ShopMailer (shop/mail.jez:5:1)
       settings: Settings = the passed Settings
  3. Orders (shop/orders.jez:8:1)
       stock: Shared[Stock] = Stock in a Shared
       mailer: Mailer = ShopMailer
  4. Teas (shop/teas.jez:3:1)
       stock: Shared[Stock] = Stock in a Shared
  5. App (main.jez:4:1)
       controllers: List[Controller] = Orders, Teas
```

`jez check --services` shows what each call of `inject` creates, in this order, and why each parameter gets what it gets.

A real shop ends with `server.run()`. This one answers a few requests without a network, to show what happens.

## What can fail

Creating a service can't fail, so a call of `inject` always gives what you ask for. A database that has to be opened, or settings from a file, are created in `main`, which handles the error and passes them on:

```jez
import jez.hocon.*

record Settings(name: String, port: Int = 8080)

@service
class App(settings: Settings) {
  fn start(): Unit = print("${settings.name} at port ${settings.port}")
}

fn main(): Result[Unit, Error] = {
  vl settings = Hocon.read[Settings]("name = Tea shop")?
  inject[App](settings).start()
  Ok(())
}
```

```text title="Output"
Tea shop at port 8080
```

## Functions as services

A class of the library or of a package can't get an `@service`. A function does it instead, and gives what its result type says:

```jez
import jez.http.*

record Settings(address: String)

@service
fn api(settings: Settings): Client = Client(settings.address)

@service
class Weather(client: Client) {
  fn name: String = "weather"
}

fn main(): Unit = print(inject[Weather](Settings("https://example.com")).name)
```

```text title="Output"
weather
```

## Tests

A test passes a part of its own, and the rest stays as in the program. Without `inject`, `Orders(...)` is still a class that a test can create.

```jez
trait Mailer { fn send(to: String): Bool }

@service
class RealMailer extends Mailer { fn send(to: String): Bool = false }

@service
class Welcome(mailer: Mailer) {
  fn greet(name: String): String = if (mailer.send(name)) "sent" else "failed"
}

class FakeMailer extends Mailer { fn send(to: String): Bool = true }

@test
fn greets(): Unit = check(inject[Welcome](FakeMailer()).greet("Ann") == "sent")
```

```text title="jez test"
ok      greets

1 passed, 0 failed
```

## Where services come from

- **In a [project](/jez/start/projects/),** from all files of its source folder, also those that nothing imports. A file in the test folder can't have services.
- **In a file without a project,** from its folder and those below it. If two programs there have a service for the same trait, both fit, so give each a folder of its own.
- **Not from packages of others.** A function with `@service` can take from them what the program needs.

A mistake in a service that nothing needs doesn't stop `jez run`, only `jez check`.

A service can be a class, an [`object`](/jez/language/classes-and-traits/) or a function, without type parameters.

In an [editor](/jez/start/editors/), **Go to Implementations** on a parameter leads to the service that it gets.
