# Services

Planned on 2026-12-26. All five stages are built.

A program names its parts with `@service`, and the compiler writes the code that creates them and passes them to each other. Nothing happens by name or by looking types up while the program runs: a part that is missing is an error of the compiler, and the finished program is the same as one wired by hand.

```jez
// src/mail/mailer.jez
trait Mailer { fn send(to: String, text: String): Unit }

@service
class SmtpMailer(settings: Settings) extends Mailer { … }

// src/users/users.jez
@service @path("/users")
class Users(db: Database, mailer: Mailer) extends Controller {
  @get("/{id}")
  fn find(id: Int): User+ = …
}

// src/main.jez
@service
class App(settings: Settings, controllers: List[Controller]) {
  fn start(): Unit = {
    vl server = Server(port = settings.port)
    server.add(controllers)
    server.run()
  }
}

fn run(): Result[Unit, Error] = {
  vl settings = Hocon.load[Settings]("app.conf")?
  vl db = Postgres.open(settings.database)?
  inject[App](settings, db).start()
  Ok(())
}
```

## Decisions

| Question | Decision |
| --- | --- |
| When | The compiler decides everything. No register, and nothing looks at types while the program runs. |
| Where parts go in | Parameters of the class. Fields can't be filled in from outside, so an object is never half finished, and a test can call `Users(db, FakeMailer())` as before. |
| What can fail | `main` creates it, handles the error and passes it to `inject`. So `inject[App](…)` always gives an `App`. |
| Two that fit one parameter | Always an error that names both. The parameter can ask for the class itself, or `inject` gets one. |
| Controllers | `server.add` also takes a `Controller` whose class it doesn't know, and a `List[Controller]`. |

## Rules

**What a service is**

- `@service` stands before a class, an `object`, or a function outside of types. A function is for what others wrote: `@service fn client(settings: Settings): Client = …`. It provides its result type.
- A service can't have type parameters, and a function can't give a `Result` or an optional. The error says to create the value in `main`.
- A private class can be a service. So a package can show only its trait, and the program still gets the class behind it.

**What a parameter gets**

| Parameter | Gets |
| --- | --- |
| `Mailer`, `SmtpMailer`, `Repo[User]` | The one value that fits. Several are an error. |
| `Mailer+` | The one that fits, or `None`. Several are an error. |
| `List[Mailer]`, `Vector[Mailer]` | All that fit, also none, in the order of their files and lines |
| `Shared[Store]` | The service `Store` in a `Shared`, which is the same for all that ask for it |

In this order:

1. What was passed to `inject`. If any of that fits, services aren't looked at, so a test replaces a part by passing another one. For a list, the passed ones then stand alone.
2. Services.
3. The default value of the parameter.
4. Otherwise, it is an error. For a `String` or a number, it says to put the value into a record of settings.

**How they are created**

- Each service exists once for each call of `inject`, and only if something needs it. What others need comes first.
- A circle is an error that shows the way: `Users needs Mailer (SmtpMailer), which needs Users`.
- Nobody can ask for a `Store` alone if others ask for it as `Shared[Store]`, because it would be shared without a lock.
- Data that can change stays safe as it is now: the compiler refuses it in a `Future` and in a route, also behind a trait.
- Nothing has to be closed by hand. A service goes when nothing uses it any more, as every object.

**Where services come from**

- In a project: all files of its source folder. In a single file without a project: the folder of the file and those below it. Only a program that calls `inject` looks there.
- Files in the test folder can't have services, because tests would find two of everything. They pass their own parts to `inject`.
- Packages of others don't add services by themselves. The program passes what it takes from them, or has a function with `@service` for it.

## Questions of the audit

Settled on 2026-12-26, before the first stage.

**Identity**

- An `object` is one for the whole program. A service is one for each call of `inject`, so two calls give two sets that share nothing, also with different settings. What was passed to `inject` belongs to the caller, who can pass the same value to both.
- An `object` with `@service` is only a way to pass the object along, so it is the same in all calls.
- Test of stage 2: two calls with other settings, and a counter in a service that both change.

**Lifetime**

- Creating a service can't fail, so there is never a half finished set. If a constructor stops the program, everything ends with it. In a `Future` that is canceled or stopped, what exists already is released as any other variable.
- `inject` keeps nothing itself. What it created goes with the last use, and a service goes before what it needs, since it holds that. Two services that don't need each other have no promised order.
- What needs an end that can be waited for, such as a server or a pool, is created in `main` and passed. Its `close()` is called there. `inject` never closes what it was given.

**Discovery**

- The order of a list is that of the paths of the files, compared as text with `/`, and then of the lines. So a renamed file can change it. Routes don't depend on it: the most exact path wins, and the same one twice is an error, also across controllers (`server.jez`). For steps such as `around`, the order matters, so the program calls them itself and no list of services is used for them.
- `check` and `test` report mistakes in all files. `run` and `build` also read files with `@service`, but only their names, types and constructors count. A mistake inside a service that nothing needs doesn't stop them.

**Binding**

- Another name for a type is that type. `Repo[User]` and `Repo[Order]` are different, and a class for all `T` can't be a service.
- What fits is what could be assigned: a `Source[Cat]` also fits `Source[Animal]` if `T` is `out`. If that gives two, it is an error as always.
- Passed values stand before services, and services before a default. For a list, passed values replace all services. They are never mixed.
- The rule for `Shared` looks through everything: if a service has a field, or a field of a field, with the same `Store` that others get as `Shared[Store]`, it is refused with the way to it. The check is on the types, as in `Sharing.scala`.

**Inspection**

- `jez check --services` shows for each `inject` what is created, in this order, with the place of each and what it gets. For every parameter it also names what would have fit but wasn't taken, and why.
- The errors for two that fit, none that fits and circles show the same information.
- What `inject` makes is the code that somebody would write by hand, so the tests of stage 2 compare the Core of both. Then size, allocations and speed are the same, without measuring. Stage 1 changes how routes are called, and has to be measured.

## How it fits the compiler

- **`Loader.scala`** takes only files with names that the program mentions. With a call of `inject`, it also takes those with `@service`. A file that has none stays out, even if it has mistakes. `jez check` and `jez test` already load everything.
- **`Annotations.scala`** learns `service`, before a class, an object and a function.
- **A new `Services.scala`** gets all services of the loaded files, finds the ones that are needed, and makes a block that defines one variable for each. `Routes.scala` does the same for `server.add`.
- **`inject`** is only a word of the language if nothing in the program has this name, as `check` in tests.
- **`server.add`** makes the code of the routes where it is called, so it has to know the class. Each controller gets this code as a hidden method instead, which `Controller` asks for. Then the class doesn't matter.

## Stages

| Stage | What | Done when |
| --- | --- | --- |
| 1 | `server.add` with any `Controller` and with a list | The examples in `http.md` still work, a list gives the same answers and the same OpenAPI text, and the benchmark of the server is as fast as before |
| 2 | `@service` before classes and objects, and `inject` with what it gets: one, optional, lists, defaults, passed values, circles. `jez check --services` | Each row and each error above has a test, two calls share nothing, and the Core is that of code written by hand |
| 3 | Finding services in the whole project | A service that nothing mentions is found, and one in a broken file that nobody needs doesn't matter |
| 4 | Functions with `@service`, and `Shared` | A service with changing data works in two controllers |
| 5 | Documentation with a small web shop, and the editors: going from a parameter to its service, and completion of `@service` | The samples run as tests |

Stage 1 is useful without the others.

### Stage 1, on 2026-12-26

- **A hidden method** in each class that extends `Controller` adds its routes. Its code is only made when a program uses it, and once for each type that a type parameter stands for, because a `String` is answered as text and other values as JSON.
- **Speed:** three runs with 64 connections gave 124,000 to 144,000 requests per second before and 131,000 to 143,000 after. A million calls of `server.answer` took 0.62 seconds before and after. The programs have the same size. Checked only on the Mac.
- **New errors:** a class without routes is reported where it is defined, also if nothing adds it. Only a class can extend `Controller`, apart from traits.
- **Other places in messages:** a route that exists twice, or uses data that can change, is now reported at the route and not at `server.add`. In a list, that call wouldn't say which controller it is.

### Stage 2, on 2026-12-26

- **`Services.scala`** picks and creates the services, and `ServicesSuite` has a test for each row and each error above. The Core of a call of `inject` is equal to that of the same code written by hand, in both kinds of build.
- **Settled while building:**
  - A passed value that nothing needs is an error. Otherwise, a wrong type would go unnoticed where a service or a default value fits.
  - A `List` or `Vector` is one of services only if its elements are a trait, a class or an object. A `Vector[String]` without a value is an error and not empty.
  - A passed `List[Mailer]` goes to a parameter with this type as a whole, and an empty one too.
  - Classes with `@service` in functions are errors, and those in packages of others are ignored.
- **Errors** stand at the call of `inject` and name the place of the service, because the same class can get everything in one call and not in another.

### Stage 3, on 2026-12-26

- **`Loader.scala`** first takes the files that the program mentions. If one of them has `inject[...]`, it also takes all others with `@service`, and what those mention.
- **Mistakes** in such a file only count if `inject` takes one of its services, or if another file that counts needs it. This is decided after the types are known, so nothing is read twice.
- **A syntax error** doesn't hide a service: the rest of the file is read as in the editor. If the error is in the service itself, so that its name or type can't be read, it always counts. Otherwise a `List` would miss a service without a word.
- **Folders without a project:** hidden folders, other projects, links, and folders whose names can't be packages are left out. All programs in such a folder share their services, so two programs with a `Mailer` each need folders of their own, or a project.
- **The test folder** can't have services. Tests find those of the project, and pass others to `inject`.
- Checked with a small project on the command line: `run`, `check`, `check --services` and `test` find the same services.

### Stage 4, on 2026-12-26

- **Functions** give what their result type says, so a function for a `Mailer` doesn't fit a parameter for the class behind it. They can be private, and have defaults. Not allowed: type parameters, parameters with `=>`, `Unit`, an optional or a `Result`.
- **`Shared[Store]`** gets the service `Store` with one lock for all. It also works with a trait, but then all have to ask for the same type, because one `Store` can't have two locks.
- **What only the `Store` uses** is created inside of the `Shared`, so it can change too. If something else uses it as well and it can change, the compiler refuses it as in code written by hand. This also covers the fields of fields: a service gets its parts only from its parameters, so whoever holds the same `Store` has asked for it.
- **A `Store` that was passed without a `Shared`** is an error where a `Shared[Store]` is needed. Otherwise, there would be two of them.
- Two controllers that change one `Store` give the right counts with 50 requests at once, and ThreadSanitizer finds no races.

### Stage 5, on 2026-12-26

- **The page** [Services](../docs/src/content/docs/language/services.md) has a web shop with a file for each part. `DocsSuite` runs it, and also compares what `jez check --services` shows.
- **Go to implementations** leads from a parameter to all that any `inject` gives it: first the services, then the values that were passed, such as a fake one in a test. If two services fit, it leads to both. From a trait, it leads to the types that extend it.
- **Completion** behind `@` offers the annotations that can stand there, and all of them if nothing comes behind yet. It isn't offered in texts and comments. `inject` is among the names.

## Left out for now

- **A name for a service, or a main one,** as `@Primary` and `@Qualifier` in Spring. A type of its own says the same.
- **Services for one request.** A controller gets the request as a parameter.
- **Different services for each environment.** `main` can decide by the settings, and pass the right one.
- **Creating a service only when it is first used.**
