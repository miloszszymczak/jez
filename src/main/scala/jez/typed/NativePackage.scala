package jez.typed

import java.nio.file.{Files, Path}

import scala.jdk.CollectionConverters.*
import scala.util.Using

/** A part of the library that doesn't come with the compiler, such as the driver for PostgreSQL. It can use what is
  * private in the library, and C. `sources` are its jez files by their paths, and `code` those in C, as the package
  * names them. The files in a folder of the package are only for others to include.
  */
final case class NativePackage(name: String, sources: List[(String, String)], code: Map[String, String])

object NativePackage:
  /** The versions of the native interface that this compiler has: the headers in `native/`, and the private names of the
    * library that `packages/interface-1.txt` lists. Version 2 only adds to version 1.
    */
  val versions: Set[Int] = Set(1, 2)

  /** Reads the files in a folder. An editor can have newer texts of them. */
  def in(name: String, folder: Path, read: Path => String): NativePackage =
    val (code, others) = files(folder).partition(isCode)
    val sources = others.map(file => file.toAbsolutePath.normalize.toString -> read(file))
    NativePackage(name, sources, code.map(file => folder.relativize(file).iterator.asScala.mkString("/") -> read(file)).toMap)

  /** The files of a native package in C. */
  def codeIn(folder: Path): List[Path] = files(folder).filter(isCode)

  private def isCode(file: Path) = file.toString.endsWith(".c") || file.toString.endsWith(".h")

  private def files(folder: Path): List[Path] =
    if !Files.isDirectory(folder) then Nil
    else
      Using.resource(Files.walk(folder))(_.iterator.asScala.toList)
        .filter(file => Files.isRegularFile(file) && (isCode(file) || file.toString.endsWith(".jez"))).sorted

/** Says what is wrong in the code of a native package. */
final class BrokenPackage(message: String) extends RuntimeException(message, null, false, false)
