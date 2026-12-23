package org.bruchez.olivier.xblast.packer

import java.nio.file.{Files, Path, Paths}

import scala.jdk.CollectionConverters.*

import org.bruchez.olivier.xblast.media.Pack

/** Writes packs for the browser client: `PackMain OUT DIRECTORY [OUT DIRECTORY ...]`. Each pack
  * holds all the files of a directory, named by their path from this directory.
  */
object PackMain:

  def main(args: Array[String]): Unit =
    require(args.length >= 2 && args.length % 2 == 0, "usage: PackMain OUT DIRECTORY ...")
    for Array(out, dir) <- args.grouped(2) do
      val root = Paths.get(dir)
      val stream = Files.walk(root)
      val paths: Vector[Path] =
        try stream.iterator.asScala.filter(Files.isRegularFile(_)).toVector
        finally stream.close()
      val files = paths
        .map(p => root.relativize(p).toString.replace('\\', '/') -> Files.readAllBytes(p))
        .filterNot(_._1.split('/').last.startsWith("."))
        .sortBy(_._1)
      val target = Paths.get(out)
      Files.createDirectories(target.getParent)
      Files.write(target, Pack.write(files))
      println(s"$out: ${files.length} files, ${Files.size(target) / 1024} K")
