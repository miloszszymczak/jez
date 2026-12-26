---
title: Packages of others
description: Dependencies from the index, Git and folders, and the lock file.
---

A [project](/jez/start/projects/) can use the code of other projects:

```sh
jez add money
```

This adds the newest version to `project.jp`:

```hocon
name = shop

dependencies {
  money = "2.1"
}
```

After that, the name is the first part of an import, as in `import money.Amount`. The packages in the `src` folder of `money` follow behind it, as in `import money.tax.Rate`.

## Where they come from

| In `project.jp` | Command | Source |
| --- | --- | --- |
| `money = "2.1"` | `jez add money` | The index, which knows the addresses of packages |
| `charts { git = "https://github.com/ann/charts", version = "0.4" }` | `jez add https://github.com/ann/charts` | A Git repository |
| `tools { folder = "../tools" }` | `jez add ../tools` | A folder on this computer |

For Git, jez calls the `git` that is installed. So private repositories work with the keys that are already set up.

`jez add money@1.4` chooses a version, and `jez remove money` removes the entry.

## Versions

| Written | Meaning |
| --- | --- |
| `"2.1"` | At least 2.1.0 and below 3 |
| `"2.1.3"` | At least 2.1.3 and below 3 |
| `"0.4"` | At least 0.4.0 and below 0.5. Before 1.0, the second number counts like the first one. |
| `"=2.1.3"` | Only this one |

jez takes the newest version that fits everything in the project and in the packages that it uses. If one package needs `money` 1 and another one needs `money` 2, the program has both. Their types are different then, even if they have the same names.

A version such as `1.3.0-rc.1` is only used if `=` asks for it.

## The lock file

jez writes the versions that it has chosen to `project.lock`, together with the commit and a checksum of the files. As long as they fit `project.jp`, they stay the same, for everyone who has this file. So keep it in Git.

`jez update` gets the newest versions that fit, and `jez update money` only that of `money`.

If the files of a version aren't those that the lock file names, the build stops.

| Option | Meaning |
| --- | --- |
| `--locked` | Stops if `project.lock` would have to change. This is for tests on a server. |
| `--offline` | Only uses the copies on this computer. They are in the folder with the [compiled C code](/jez/start/first-program/). |

## What a package can use

A project can only import what its own `project.jp` names, not what its packages use themselves. What is `private` in a package can't be used outside of it.

Building never runs code of a package. A package can only have code in jez, apart from native ones.

## Native packages

Some parts of jez follow something outside of it, such as a database, so they are packages with versions of their own: `postgres`, `sqlite`, `mysql` and `avro`. They contain C, and use functions of the library that nobody else can, because those skip checks that keep programs safe. `native = 2` in `project.jp` allows both. The number is the version of what the compiler offers them, and a compiler without that version says so.

- jez only takes them from a folder on this computer and from `github.com/jez-lang`.
- A program can have only one version of each.
- They have no `main` and no `dependencies`.
- The checksum in `project.lock` covers the C files too.

## Publish a package

A package is a project in a Git repository. A tag such as `v1.2.0` makes a version:

```sh
git tag v1.2.0
git push --tags
```

It needs no `main`. [`jez doc`](/jez/start/projects/#pages-about-the-code) writes pages for those who use it. To give it a short name, add a file to the [index](https://github.com/jez-lang/index), for example `packages/money.conf`:

```hocon
git = "https://github.com/ann/money"
description = "Amounts of money and currencies"
```

`JEZ_INDEX` can name the Git address of another index, such as one inside a company.
