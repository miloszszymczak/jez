package jez.llvm

import java.nio.charset.StandardCharsets.UTF_8

import jez.typed.NativePackage

/** The files in C of native packages. */
object NativeCode:
  private val headers = List("jez.h", "jez-json.h", "jez-sql.h")

  /** The files by name, for `Clang.link`. Each package has a folder of its own, which also has the headers of the runtime. */
  def of(packages: List[NativePackage]): Map[String, Array[Byte]] =
    packages.flatMap { one =>
      val units = one.code.keys.toList.filter(file => !file.contains('/') && file.endsWith(".c"))
      if units.isEmpty then Nil
      else
        headers.map(name => s"${one.name}/$name" -> Clang.read(s"native/$name"))
          ++ one.code.map((file, text) => s"${one.name}/$file" -> text.getBytes(UTF_8))
          ++ units.map(file => s"${one.name}-$file" -> s"#include \"${one.name}/$file\"\n".getBytes(UTF_8))
    }.toMap
