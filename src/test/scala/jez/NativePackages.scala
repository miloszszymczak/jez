package jez

import java.nio.file.Path

import jez.typed.{Library, NativePackage}

/** The native packages in this repository. */
object NativePackages:
  val names: List[String] = List("avro", "mysql", "postgres", "sqlite")

  def folder(name: String): Path = Path.of("packages", name, "src")

  lazy val paths: Map[String, List[String]] = names.map(name => name -> Library.add(NativePackage.in(name, folder(name), Packages.read))).toMap

  /** For programs without a project that import them. */
  val all: Packages = new Packages:
    def files(path: List[String]): List[(String, String)] = Nil
    override def pathFor(from: List[String], path: List[String]): List[String] = paths.get(path.head).fold(path)(_ ++ path.tail)
