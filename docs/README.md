# The jez documentation

A [Starlight](https://starlight.astro.build/) site. The pages are the Markdown files in `src/content/docs`, and `astro.config.mjs` holds the menu. You need Node.js 22.23.4 or newer.

```
sbt "Test/runMain jez.ApiSite"   # in the folder above: writes the pages of the API
npm ci
npm run dev     # shows the site while you edit it
npm run build   # writes it to `dist` and checks the links between pages
```

Links between pages start with `/jez/`, as in `/jez/language/basics/`, because GitHub Pages serves the site from there. Every change to `main` that passes the tests is published at https://jez-lang.github.io/jez/.

`../editors/vscode/syntaxes/jez.tmLanguage.json` is the grammar that colors jez code. The extension for VS Code uses it too.

## The API

The pages in `src/content/docs/api` are made from the comments in the library and in `packages`, and aren't in Git. A comment belongs to the declaration directly below it. If a blank line follows, it is a note for those who change the code, and doesn't get to the pages.

`api/compiler.jez` has what the compiler makes itself, such as `print` and the steps of a `Dataset`, and the text at the top of each package. `sbt "testOnly jez.ApiSuite"` checks that everything public has a comment.

## Code samples

`sbt "testOnly jez.DocsSuite"` checks every `jez` block. Samples without a `fn main` are put inside one. The titles, which readers see too, say what must happen:

| Block | What is checked |
| --- | --- |
| `jez`, then `text title="Output"` | The program prints exactly this, in both kinds of build |
| `jez`, then `text title="The program stops"` | The program prints this and ends with status 1 |
| The same, then `text title="jez check --services"` | `jez check --services` shows this for the program |
| `jez` with `@test`, then `text title="jez test"` | `jez test` shows this |
| `jez`, then `text title="Compiler error"` | The compiler reports exactly this |
| `jez` alone | The program runs and prints nothing |
| `jez title="shop/orders/Order.jez"` | The next sample can import this file. The title needs a folder. |
| `jez title="Doesn't run yet"` | The compiler rejects the sample. Add `not-parsed` if the parser does too. |

When a new part of jez makes a "Doesn't run yet" sample work, the check fails. Remove the title, add the output, and update `start/status.md`.

Samples can import the packages in `packages`, as if the project had them as dependencies. Samples with the address `postgres://me:secret@localhost/shop` run with a PostgreSQL in Docker. Without Docker, they are skipped.
