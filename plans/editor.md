# Language server

Decided on 2026-12-26. The last part, so that it is built once for the final syntax.

## Decisions

| Question | Decision |
| --- | --- |
| Features | Errors while typing, types on hover, go to definition, completion, references, rename, formatter, inlay hints, exact colors, quick fixes |
| Formatter | One fixed style without settings, as `jez format` and on saving. Comments stay, and line breaks where they are allowed. |
| Editors | VS Code and Zed |

## Stages

| Stage | What |
| --- | --- |
| 1 (done) | A parser that goes on after a mistake, and a tree of types with places that keeps what is known when there are errors |
| 2 (done) | `jez lsp`: errors, hover, go to definition, symbols |
| 3 (done) | Completion, help with parameters |
| 4 (done) | References, rename, inlay hints, exact colors |
| 5 (done) | The formatter and `jez format`, with `--check` for CI |
| 6 (done) | Quick fixes: a missing import, missing cases, methods of a trait |
| 7 (done) | The extensions for VS Code and Zed |
| 8 (done) | Go to implementations, symbols of the project, completion of annotations, and what an annotation or `inject` does |

## Rules worked out from the decisions

- The server is part of the compiler, so both always agree. It speaks the protocol itself, without a library.
- It checks the files of the project with the texts in the editor, also those that no program uses yet. It checks again after a short pause, and stops a check that is out of date.
- The goal is less than 200 ms from a key to the errors in a project of 10,000 lines. If checking everything is too slow, only files that a change can concern are checked again.
- Rename refuses names of the library and of dependencies, and names that would then mean something else.
- Inlay hints also show where `out` makes a copy.
- **How the formatter is tested:** all jez code of the library, tests and docs has the same tree before and after, and formatting twice changes nothing.
- The extensions are built here. Publishing them needs accounts, so that is left to the user.
- Measured on a project of 10,500 lines: about 0.1 s for a whole check, so everything is checked each time.
- Files outside of `source` and `test` of a project are checked on their own, with the files next to them.
- An unsaved `project.jp` only shows its own mistakes. The packages change once it is saved, because they can come from the network.
- After a mistake in the syntax, type errors in the definition around it aren't shown, and none at all if a definition could be missing.
- A rename needs a program without errors. It checks the program with the new name before it answers, so nothing changes its meaning.
- Another name in an import (`as`) stays when the definition gets a new one.
- Definitions of the library open as read-only copies in the cache folder.
- The formatter decides about spaces, indentation, blank lines and the alignment of `=>` in cases of one line and of comments at the ends of lines. It never adds or removes a line break, except for blank lines, and never sorts imports.
- Code in strings stays as it is. A text of several lines moves along with its first line, which doesn't change its content.
- `jez format` checks its own result, and refuses to write a file whose tree would change.
- The library and the benchmarks are written in this style, and a test checks that.
- A quick fix adds cases and methods with `()` in the place of their code, so the editor shows an error until something of the right type is there. Two more fixes were easy: `override`, and the name of the enum in front of a case.
- The extension for VS Code has `vscode-languageclient` inside, without a bundler. It only starts the server in folders that the user trusts, and formats on saving unless the settings say otherwise.
- Both extensions were tried in their real editors on 2026-12-26, before stage 8.
- `editors/zed/extension.toml` names a commit of the grammar, which Zed can only download once it has been pushed.
