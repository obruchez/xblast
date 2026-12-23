import sbt._

/** Writes a few image files of the original, and what the oracle says about them, as Scala code:
  * the tests of `media` also run in JavaScript, where they cannot read files.
  */
object MediaTestData {

  private val picked = Seq(
    ("ppm", "image/block", "iron_floor"),
    ("ppm", "image/block", "unknown-file"),
    ("ppm", "image/score", "led_on"),
    ("pbm", "image/block", "unknown-file"),
    ("pbm", "image/explosion", "bomb_0"),
    ("pbm", "image/sprite", "normal_B"),
    ("epm", "image/sprite", "normal_D_S"),
    ("epm", "image/sprite", "normal_B"),
    ("epm", "image/sprite", "tall_DL"),
    ("epm", "image/score", "player_sick")
  )

  private def q(text: String): String = "\"" + text + "\""

  def generate(outDir: File, assets: File, sums: File): Seq[File] = {
    val lines = IO.readLines(sums)
    val sb = new StringBuilder
    sb.append(
      "// Written by project/MediaTestData.scala from assets/image and oracle/media.sums.\n"
    )
    sb.append("package org.bruchez.olivier.xblast.media\n\n")
    sb.append("final case class MediaFile(\n")
    sb.append("    kind: String,\n    dir: String,\n    name: String,\n    hex: String,\n")
    sb.append("    expected: String\n)\n\n")
    sb.append("object MediaReference {\n")
    picked.zipWithIndex.foreach { case ((kind, dir, name), i) =>
      val bytes = IO.readBytes(assets / dir / s"$name.$kind")
      val hex = bytes.map(b => f"${b & 0xff}%02x").mkString
      // a string of a class file holds 65535 bytes at most
      val pieces = hex.grouped(30000).map(q).mkString("Vector(", ", ", ").mkString")
      val expected = lines
        .find(_.startsWith(s"$kind $dir $name "))
        .getOrElse(sys.error(s"$sums: no line for $kind $dir $name"))
      sb.append(
        s"  private def file$i = MediaFile(${q(kind)}, ${q(dir)}, ${q(name)}, $pieces, ${q(expected)})\n"
      )
    }
    sb.append(
      picked.indices
        .map(i => s"file$i")
        .mkString("  def files: Vector[MediaFile] = Vector(", ", ", ")\n")
    )
    sb.append("}\n")
    val out = outDir / "MediaReference.scala"
    IO.write(out, sb.toString)
    Seq(out)
  }
}
