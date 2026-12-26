---
title: Editors
description: Errors, completion and fixes while you type, in VS Code, Zed and other editors, and jez format.
---

The `jez` command has a language server, which tells an editor what the compiler knows. There are extensions for VS Code and Zed. Both need the [`jez` command](https://github.com/jez-lang/jez#build).

## VS Code

Build the extension in the folder `editors/vscode` of the [repository](https://github.com/jez-lang/jez), which needs Python and npm:

```bash
python3 package.py
```

Then choose **Extensions: Install from VSIX…** in the command palette, and pick `jez.vsix`. If VS Code doesn't find the `jez` command, write its path into the setting `jez.path`.

## Zed

Choose **zed: install dev extension** in the command palette, and pick the folder `editors/zed` of the repository. This needs [Rust](https://rustup.rs/). If Zed doesn't find the `jez` command, name it in the settings:

```json
{ "lsp": { "jez": { "binary": { "path": "/Users/ann/.local/bin/jez", "arguments": ["lsp"] } } } }
```

## Other editors

Every editor that knows the Language Server Protocol can start `jez lsp`, which reads from its input and writes to its output.

## A new version

The language server is a part of the `jez` command. After you have [built](https://github.com/jez-lang/jez#build) a new version, choose **jez: Restart the language server** in the command palette of VS Code. In other editors, restart the language server or the editor.

## What the editor can do

| | |
| --- | --- |
| Errors | In all files of the [project](/jez/start/projects/) while you type, also in those that no program uses yet. A file outside of a project is checked together with the files next to it. |
| Types | Of the name under the pointer, with the comment above its definition. On an annotation, what it does, and on `inject`, what it creates |
| Go to definition | Also into the library |
| Go to implementations | From a trait to what extends it, from a method to those that replace it, and from a parameter of a [service](/jez/language/services/) to what `inject` gives it |
| References | In all files of the project |
| Symbols | The definitions in a file, or all in the project by a part of their name |
| Completion | Names, members, cases, packages, and annotations behind `@` |
| Arguments | The parameters of a call while you write it |
| Rename | Everywhere, with the methods that replace each other. It refuses names that would then mean something else. |
| Hints | The types of values and parameters that don't have one written, and `copy` where a value [is copied](/jez/language/generics/) to use it as a more general type |
| Fixes | A missing import, missing cases of a `match`, missing methods of a trait, `override`, and the name of an enum in front of a case |
| Format | The file, also when you save it |

After a mistake in the syntax, the rest of the file still has its types and completion.

## Formatting

`jez format` writes all files of the project in one style, which has no settings. `jez format main.jez` does this for one file.

```jez
fn describe(numbers: List[Int]): String = {
  vl total = numbers.sum  // of all
  vl most = numbers.max   // the largest
  total match {
    case 0          => "nothing"
    case n if n < 0 => "less than nothing"
    case _          => "$total, at most $most"
  }
}
```

It decides about spaces, indentation and blank lines, and puts the arrows of short cases and the comments at the ends of lines below each other. Line breaks stay where you put them.

`jez format --check` changes nothing. It lists the files that aren't formatted, and fails if there is one, so it can run in CI.
