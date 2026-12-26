# Projects, packages and tests

Decided on 2026-12-26. Comes after [the language gaps](language.md).

## Decisions

| Question | Decision |
| --- | --- |
| File | `project.jp` in the top folder, written in HOCON. The lock file is `project.lock`. |
| Sources of packages | Git addresses with version tags, folders, and an index: a public Git repository that maps short names to addresses |
| Versions | The newest that fits all, held in place by the lock file. Different major versions can exist side by side. |
| Tests | Functions with `@test`, with optional `given`, `when` and `then` |

```hocon
name = shop
version = 1.2.0
main = src/main.jez

dependencies {
  money = "2.1"                 # from the index
  charts { git = "https://github.com/ann/charts", version = "0.4" }
  tools { folder = ../tools }
}

folders { source = src, test = test }
```

```jez
@test
fn discountForLargeOrders(): Unit = {
  given("an order over the limit") {
    vl order = Order(1, 250.0)
  }
  when {
    vl price = order.discounted
  }
  then {
    price == 225.0
    price < order.total
  }
}
```

## Stages

| Stage | What |
| --- | --- |
| 1, done | `project.jp`, and `jez new`, `run`, `build` and `check` without a file. A single file keeps working as today. |
| 2, done | `@test`, `check`, `given`/`when`/`then`, `jez test` |
| 3, done | Dependencies from folders and Git, `project.lock`, `jez add`, `remove`, `update` |
| 4, done | The index, with its layout, checks and `jez add money` |

## Rules worked out from the decisions

**Projects**

- The commands look for `project.jp` in the current folder and those above it.
- The compiler reads the file itself, in Scala, with the part of HOCON that a project needs: objects, lists, strings, comments and references inside the file. No includes and no environment, so a build doesn't depend on the computer.
- An unknown key is an error with its place.
- `jez run` takes the arguments of the program after a `--`, because a name could be that of a file. `jez run file.jez` in a project uses its packages.
- `jez build` writes to `build/name`, and `jez check` also looks at files that the program doesn't use.
- The files in the test folder belong to the packages of the same names, so they can use what is private there. They are left out of `run` and `build`.

**Packages**

- The name in `dependencies` is the first part of the path of an import: `import money.Amount`. It can't be `jez` or a folder of the project.
- Each package only sees its own dependencies, so two versions of one package don't get in each other's way.
- `"2.1"` means at least 2.1 and below 3. Below 1.0, the second number counts as the major one: `"0.4"` stays below 0.5. `"=2.1.3"` is exact.
- Versions are tags such as `v2.1.0` or `2.1.0`. The lock file has the commit and a SHA-256 of the files. If either doesn't fit, the build stops.
- Building never runs code of a package, and packages can only contain jez code, no C, apart from [native ones](packages.md).
- Copies are kept in the folder that `JEZ_CACHE` names. `--offline` uses only them.
- The compiler calls the `git` of the system, so private repositories work with the keys that are already set up.

**The index** is a repository with one HOCON file for each name. Its content and the check for new entries come from the folder `index`, and are on GitHub as `jez-lang/index`. `JEZ_INDEX` names another one.

- `jez index folder` checks the entries of an index. The content of the repository is in `index/`.
- A version before a release, such as `1.3.0-rc.1`, needs `=`. A package from Git can't depend on a folder.
- `--locked` stops if the lock file would have to change.
- The checksum covers `project.jp` and the source files. It is checked at each build.

**Tests**

- `given`, `when`, `then` and `check` need no import in a function with `@test`, and have no meaning elsewhere. A definition of the program with the same name counts first.
- What `given` and `when` define can be used in all later sections.
- In `then`, each line that is a `Bool` is a check. Elsewhere, `check(…)` is one.
- A failed check shows the code and the values of both sides, and the test goes on, so that one run shows all of them. A test that returns an `Err` or stops the program has failed.
- Sections are optional, can have a text and can repeat.
- Each test runs in a process of its own group, so that one that stops the program doesn't end the others. `jez test name` runs only those that fit.
- Tests can use what is private in their package.
- `@test` can have a text, as in `@test("large orders get a discount")`. A comparison shows both values, and other conditions only their code.
- Several tests run at the same time unless `--sequential` is given, and one that takes longer than a minute has failed. `jez test file.jez` works without a project.
