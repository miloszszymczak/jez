---
title: Files
description: Reading and writing files.
---

`File` is in `jez.io`. Reading and writing can fail, so both give a [`Result`](/jez/language/errors/) with an `Error`.

```jez
import jez.io.File

fn copyNotes(): Result[Unit, Error] = {
  vl text = File("notes.txt").read()?
  File("copy.txt").write(text)?
  Ok(())
}

fn main(): Unit = {
  File("notes.txt").write("Buy milk")
  copyNotes() match {
    case Ok(_)      => print("Copied")
    case Err(error) => print(error.message)
  }
  print(File("copy.txt").read())
  print(File("missing.txt").read().mapErr(_.message))
}
```

```text title="Output"
Copied
Ok(Buy milk)
Err(can't read 'missing.txt': No such file or directory)
```

`File("notes.txt")` only names a file, so it never fails. A path that doesn't start with `/` counts from the folder in which the program is started. `path` gives it back.

## Reading

`read()` gives the whole text. The file has to be in UTF-8. To read or write a table, use [`Dataset.readCsv` and `writeCsv`](/jez/library/datasets/#csv-files).

`readBytes()` accepts any file, such as an image, and gives its [`Bytes`](/jez/library/strings/#bytes).

## Writing

The first `write` creates the file, or replaces what is in it. Further ones on the same `File` add to it. After `close()`, the next `write` starts over:

```jez
import jez.io.File

fn save(): Result[String, Error] = {
  vl log = File("log.txt")
  for (i : 1 to 3) log.write("line $i\n")?
  print(log.read()?.trim)
  log.close()
  log.write("new")?
  log.read()
}

fn main(): Unit = print(save())
```

```text title="Output"
line 1
line 2
line 3
Ok(new)
```

`writeBytes` does the same with `Bytes`:

```jez
import jez.io.File

fn main(): Unit = {
  File("data.bin").writeBytes(Bytes(1, 2, 0xFF))
  print(File("data.bin").readBytes())
}
```

```text title="Output"
Ok(Vector(1, 2, 255))
```

`append` and `appendBytes` keep what is already in the file, also from an earlier run of the program:

```jez
import jez.io.File

fn main(): Unit = {
  File("visits.txt").write("Ann\n")
  File("visits.txt").append("Bob\n")
  print(File("visits.txt").read())
}
```

```text title="Output"
Ok(Ann
Bob
)
```

You don't have to call `close()`. A file is never left open: once `write` gives `Ok`, the system has the text, even if the program stops right after it. That takes some microseconds for each call. For many small parts, first make one text with `join`.

## All functions

The API has everything about [`jez.io`](/jez/api/jez.io/).
