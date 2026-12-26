package jez

import java.nio.file.{Files, Path}

import jez.typed.Library

/** Finds the declarations of the library that the packages in `packages` use, although they are private. */
object NativeInterface:
  private val library = Path.of("src/main/resources/jez")
  private val word = "_[A-Za-z][A-Za-z0-9_]*".r
  private val declared = "^\\s*(?:private )?(?:override )?(?:fn|vl|mt|class|record|trait|enum|object) (_[A-Za-z][A-Za-z0-9_]*)".r

  private def withoutComments(text: String) = text.linesIterator.map(_.replaceAll("^\\s*//.*", "")).toList

  /** What each line declares, without its code. A list of parameters can have several lines. */
  private def declarations(text: String): List[(String, String)] =
    val lines = withoutComments(text).toVector
    lines.indices.toList.flatMap { index =>
      declared.findFirstMatchIn(lines(index)).map(_.group(1)).map { name =>
        val whole = LazyList.from(index + 1).map(end => lines.slice(index, end).map(_.trim).mkString(" "))
          .find(part => part.count(_ == '(') <= part.count(_ == ')')).get
        // A default value belongs to the parameters, and what comes after them doesn't.
        val hasParameters = whole.contains('(') && !whole.takeWhile(_ != '(').contains(" = ")
        val end = if !hasParameters then 0 else whole.indices.find(at => whole(at) == ')' && whole.take(at + 1).count(_ == '(') == whole.take(at + 1).count(_ == ')')).fold(0)(_ + 1)
        val cases = if !whole.contains("enum ") then Nil else lines.drop(index + 1).map(_.trim).takeWhile(_.startsWith("case ")).map(line => s" { $line }")
        name -> (whole.take(end) + whole.drop(end).replaceAll(" = .*| =$| \\{.*|,$", "")).replaceAll("\\( ", "(").replaceAll(" \\)", ")").concat(cases.mkString)
      }
    }

  /** The functions and types in the headers. */
  private def inHeader(name: String): List[String] =
    val text = withoutComments(Files.readString(library.resolve(s"native/$name"))).map(_.replaceAll(" *// .*", "")).mkString("\n")
    // The fields of a type and the names of an enum belong to the declaration, but not the code of a function.
    val types = "(?m)^(?:typedef (?:struct|enum)|enum) \\{[^}]*\\}[^\\n]*".r
    val others = types.replaceAllIn(text, "").linesIterator.filter(line => line.matches("[A-Za-z_#].*") && !line.matches("#(if|endif|else|elif|include|pragma).*"))
    types.findAllIn(text).map(_.replaceAll("\\s+", " ")).toList ++ others.map(_.replaceAll(" \\{.*", ""))

  /** All that a package could use, as in `show`, whether one does or not. */
  def all: Set[String] =
    val packages = Files.readString(library.resolve("packages.txt")).linesIterator.map(_.trim.split(" +")).map(line => line(0) -> line(1)).toList
    val declared = (("jez", "library.jez") :: packages).flatMap((path, file) => declarations(Files.readString(library.resolve(file))).map((_, line) => s"$path: $line"))
    val headers = List("jez.h", "jez-json.h", "jez-sql.h").flatMap(name => inHeader(name).map(line => s"$name: $line"))
    (declared ++ headers).toSet

  def show(): String =
    val packages = Files.readString(library.resolve("packages.txt")).linesIterator.map(_.trim.split(" +")).map(line => line(0) -> line(1)).toList
    val all = (("jez", "library.jez") :: packages).map((path, file) => path -> declarations(Files.readString(library.resolve(file))))
    val used = NativePackages.names.map { name =>
      val texts = Library.nativesIn(List(NativePackages.paths(name))).flatMap(_.sources.map(_._2))
      val own = texts.flatMap(declarations).filter((_, line) => !line.startsWith("fn _") || !all.exists(_._2.exists(_._2 == line))).map(_._1).toSet
      texts.flatMap(withoutComments).flatMap(word.findAllIn(_)).toSet -- own
    }.reduce(_ ++ _)
    // Of all packages with such a name, only those count that the native ones import.
    val imported = Library.nativesIn(NativePackages.paths.values.toList).flatMap(_.sources).flatMap((_, text) => "(?m)^import (jez\\.[a-z]+)".r.findAllMatchIn(text).map(_.group(1))).toSet + "jez"
    val compiler = Files.readString(Path.of("src/main/scala/jez/typed/Bodies.scala"))
    val builtin = used.filter(name => compiler.contains(s"\"$name\"")).toList.sorted.map(name => s"compiler: $name")
    val jez = builtin ++ all.filter((path, _) => imported(path)).groupMap(_._1)(_._2).toList.sortBy(_._1).flatMap((path, files) => files.flatten.filter((name, _) => used(name)).map((_, line) => s"$path: $line").distinct.sorted)
    val headers = List("jez.h", "jez-json.h", "jez-sql.h").flatMap(name => inHeader(name).map(line => s"$name: $line"))
    (("# Version 2 of the native interface. `NativePackageSuite` compares it with the library." :: jez) ++ ("" :: headers)).mkString("", "\n", "\n")
