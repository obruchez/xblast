// From ini_file.c and str_util.c of XBlast TNT 2.10.4, (C) by Oliver Vogel and the XBlast TNT
// team. GPL-2.0-or-later.
package org.bruchez.olivier.xblast.sim

import scala.collection.mutable

/** One section of a level file: names and values, as the original reads them. */
final class IniSection(val name: String):

  private val entries = mutable.LinkedHashMap.empty[String, String]

  private[sim] def set(key: String, value: String): Unit = entries(key) = value

  def keys: Iterable[String] = entries.keys

  /** DB_GetEntryString */
  def string(key: String): Option[String] = entries.get(key)

  /** DB_GetEntryInt: sscanf "%d" */
  def int(key: String): Option[Int] =
    entries.get(key).flatMap(value => IniFile.scanInt(value, 0).map(_._1))

  /** DB_GetEntryPos: sscanf "%hd%hd" */
  def pos(key: String): Option[(Int, Int)] =
    for
      value <- entries.get(key)
      (x, next) <- IniFile.scanInt(value, 0)
      (y, _) <- IniFile.scanInt(value, next)
    yield (x.toShort.toInt, y.toShort.toInt)

  /** DB_GetEntryFloat: sscanf "%lf" */
  def float(key: String): Option[Double] = entries.get(key).flatMap(IniFile.scanDouble)

  /** DB_ConvertEntryInt and DB_ConvertEntryData. */
  def convert(key: String, table: ConvTable): Conversion =
    entries.get(key) match
      case None        => Conversion.NoSuchEntry
      case Some(value) => table.lookup(value)

  /** DB_ConvertEntryFlags: the values of all the words, combined with "or". */
  def flags(key: String, table: ConvTable): Conversion =
    entries.get(key) match
      case None        => Conversion.NoSuchEntry
      case Some(value) =>
        var result = 0
        val words = IniFile.split(value)
        var w = 0
        while w < words.length do
          table.lookup(words(w)) match
            case Conversion.Okay(v) => result |= v
            case Conversion.Failure =>
              // a word that sorts before a name of the table stops everything;
              // a word that sorts after all the names is ignored
              if table.stopsBefore(words(w)) then return Conversion.Failure
            case Conversion.NoSuchEntry => ()
          w += 1
        Conversion.Okay(result)

enum Conversion:
  case NoSuchEntry
  case Failure
  case Okay(value: Int)

  /** The value, or the default of the original when the entry is missing or unknown. */
  def getOrElse(default: Int): Int = this match
    case Okay(value) => value
    case _           => default

/** A table from names to numbers.
  *
  * The original walks the table from the top and gives up at the first name that sorts after the
  * word. Some tables are not sorted, so some names can never be found: this is kept.
  */
final class ConvTable(entries: (String, Int)*):

  private val names = entries.map(_._1).toArray
  private val values = entries.map(_._2).toArray

  def lookup(word: String): Conversion =
    var i = 0
    while i < names.length do
      val cmp = names(i).compareTo(word)
      if cmp == 0 then return Conversion.Okay(values(i))
      if cmp > 0 then return Conversion.Failure
      i += 1
    Conversion.Failure

  /** True when the walk stops at a name that sorts after the word. */
  private[sim] def stopsBefore(word: String): Boolean =
    var i = 0
    while i < names.length do
      val cmp = names(i).compareTo(word)
      if cmp == 0 then return false
      if cmp > 0 then return true
      i += 1
    false

  /** The names of the table, in its order. */
  def words: Vector[String] = names.toVector

  /** The position of the first name with this value, or -1. */
  def indexOfValue(value: Int): Int = values.indexOf(value)

/** A level file (.xal): sections in brackets, then lines "name=value". */
final class IniFile private (sections: mutable.LinkedHashMap[String, IniSection]):

  /** DB_GetSection */
  def section(name: String): Option[IniSection] = sections.get(name)

  def sectionNames: Iterable[String] = sections.keys

object IniFile:

  /** isspace of C, in the "C" locale */
  private[sim] def isSpace(ch: Char): Boolean =
    ch == ' ' || (ch >= '\t' && ch <= '\r')

  /** Reads a level file.
    *
    * @param text
    *   the bytes of the file, one character per byte (ISO-8859-1)
    */
  def parse(text: String): IniFile =
    val sections = mutable.LinkedHashMap.empty[String, IniSection]
    var section: IniSection = null
    var start = 0
    while start < text.length do
      // fgets with a buffer of 256: at most 255 characters, the end of line included
      var end = start
      val limit = math.min(text.length, start + 255)
      while end < limit && text.charAt(end) != '\n' do end += 1
      if end < limit then end += 1
      val line = text.substring(start, end)
      start = end
      parseSection(line) match
        case Some(name) =>
          section = sections.getOrElseUpdate(name, new IniSection(name))
        case None =>
          if section != null then
            val eq = line.indexOf('=')
            // the name is everything before "=", spaces included
            if eq >= 0 then section.set(line.substring(0, eq), parseValue(line, eq))
    new IniFile(sections)

  /** ParseSection */
  private def parseSection(line: String): Option[String] =
    var left = 0
    while left < line.length && isSpace(line.charAt(left)) do left += 1
    if left >= line.length || line.charAt(left) != '[' then None
    else
      val right = line.indexOf(']', left + 1)
      if right < 0 then None else Some(line.substring(left + 1, right))

  /** ParseEntryValue */
  private def parseValue(line: String, eq: Int): String =
    var src = eq + 1
    while src < line.length && isSpace(line.charAt(src)) do src += 1
    var end = src
    while end < line.length && line.charAt(end) != '\n' && line.charAt(end) != '\r' do end += 1
    while end > src && isSpace(line.charAt(end - 1)) do end -= 1
    line.substring(src, end)

  /** SplitString: the words between spaces. */
  private[sim] def split(value: String): Array[String] =
    val words = mutable.ArrayBuffer.empty[String]
    var i = 0
    while i < value.length do
      while i < value.length && isSpace(value.charAt(i)) do i += 1
      val start = i
      while i < value.length && !isSpace(value.charAt(i)) do i += 1
      if i > start then words += value.substring(start, i)
    words.toArray

  /** "%d" of sscanf, from a position: the number and the position after it. */
  private[sim] def scanInt(value: String, from: Int): Option[(Int, Int)] =
    var i = from
    while i < value.length && isSpace(value.charAt(i)) do i += 1
    var negative = false
    if i < value.length && (value.charAt(i) == '-' || value.charAt(i) == '+') then
      negative = value.charAt(i) == '-'
      i += 1
    val digits = i
    var n = 0L
    while i < value.length && value.charAt(i) >= '0' && value.charAt(i) <= '9' do
      // strtol stops at the limits of long; no level comes close
      if n < 100000000000L then n = n * 10 + (value.charAt(i) - '0')
      i += 1
    if i == digits then None
    else Some(((if negative then -n else n).toInt, i))

  /** "%lf" of sscanf: the longest decimal number at the start. */
  private[sim] def scanDouble(value: String): Option[Double] =
    var i = 0
    while i < value.length && isSpace(value.charAt(i)) do i += 1
    val start = i
    def digit(k: Int) = k < value.length && value.charAt(k) >= '0' && value.charAt(k) <= '9'
    if i < value.length && (value.charAt(i) == '-' || value.charAt(i) == '+') then i += 1
    var mantissa = 0
    while digit(i) do
      i += 1
      mantissa += 1
    if i < value.length && value.charAt(i) == '.' then
      i += 1
      while digit(i) do
        i += 1
        mantissa += 1
    if mantissa == 0 then None
    else
      if i < value.length && (value.charAt(i) == 'e' || value.charAt(i) == 'E') then
        var k = i + 1
        if k < value.length && (value.charAt(k) == '-' || value.charAt(k) == '+') then k += 1
        if digit(k) then
          while digit(k) do k += 1
          i = k
      Some(java.lang.Double.parseDouble(value.substring(start, i)))
