# Avro for jez

Files, values and messages of Apache Avro 1.12. The compiler makes the schema from a type.

```sh
jez add avro
```

```jez
import avro.*

record User(id: Int, name: String)

fn main(): Result[Unit, Error] = {
  List(User(1, "Ann"), User(2, "Bob")).toDataset.writeAvro("users.avro")?
  print(Dataset.readAvro[User]("users.avro")?.filter(id > 1))
  print(Avro.schemaIn("users.avro")?)
  Ok(())
}
```

[Avro](https://jez-lang.github.io/jez/library/avro/) describes types, codecs, changed schemas and messages.

## Changes

The source is in [`packages/avro`](https://github.com/jez-lang/jez/tree/main/packages/avro) of jez, together with its tests. This repository has the published versions, so please open issues and pull requests there.

This is a [native package](https://jez-lang.github.io/jez/start/packages/#native-packages). `native = 1` in `project.jp` is the version of the interface to the compiler that it needs.

## License

[Mozilla Public License 2.0](LICENSE). The [additional permission](https://github.com/jez-lang/jez/blob/main/RUNTIME-EXCEPTION.md) of jez for compiled programs also holds for this package.
