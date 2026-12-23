package org.bruchez.olivier.xblast.sim

import Geom.{MaxPlayer, MazeH, MazeW}

/** Changes to the text of a level file, for the level editor, and what is wrong with a level that
  * somebody made.
  *
  * The text of the file stays the truth: the lines that the editor does not know are kept as they
  * are.
  */
object LevelEdit:

  /** a level file is small: the largest of the original has about 4000 bytes */
  val MaxBytes = 16384

  /** the game reads lines of 254 characters at most */
  val MaxLine = 254

  /** The lines of a text, each with its end of line. */
  private def lines(text: String): Vector[String] =
    val out = Vector.newBuilder[String]
    var start = 0
    while start < text.length do
      val newline = text.indexOf('\n', start)
      val end = if newline < 0 then text.length else newline + 1
      out += text.substring(start, end)
      start = end
    out.result()

  /** The name of the section, if the line starts one. */
  private def sectionOf(line: String): Option[String] =
    val trimmed = line.dropWhile(IniFile.isSpace)
    if !trimmed.startsWith("[") then None
    else
      val right = trimmed.indexOf(']', 1)
      if right < 0 then None else Some(trimmed.substring(1, right))

  /** The value of a line "key=value" of a section, as the game reads it. */
  def value(text: String, section: String, key: String): Option[String] =
    IniFile.parse(text).section(section).flatMap(_.string(key))

  /** The text with this value: its line is changed, or added at the end of its section; a section
    * that is not there is added at the end.
    */
  def set(text: String, section: String, key: String, value: String): String =
    val all = lines(text)
    val eol = if text.contains("\r\n") then "\r\n" else "\n"
    // one line: a tab between two words becomes a space, the other control characters go away
    val clean = value.map(c => if c == '\t' then ' ' else c).filter(c => c >= ' ' && c != 0x7f).trim
    val entry = s"$key=$clean$eol"
    var inside = false
    var occurrence = 0
    // the last line with this key, and the last line with text in the first part of the section
    var found = -1
    var after = -1
    for (line, i) <- all.zipWithIndex do
      sectionOf(line) match
        case Some(name) =>
          inside = name == section
          if inside then
            occurrence += 1
            if occurrence == 1 then after = i
        case None =>
          if inside then
            val eq = line.indexOf('=')
            if eq >= 0 && line.substring(0, eq) == key then found = i
            if occurrence == 1 && line.exists(c => !IniFile.isSpace(c)) then after = i
    if found >= 0 then all.updated(found, entry).mkString
    else if after >= 0 then
      val before = all(after)
      val ended = if before.endsWith("\n") then before else before + eol
      (all.take(after) ++ Vector(ended, entry) ++ all.drop(after + 1)).mkString
    else
      val gap = if text.isEmpty || text.endsWith("\n") then "" else eol
      s"$text$gap$eol[$section]$eol$entry"

  private def rowKey(y: Int): String = "row" + (if y < 10 then "0" else "") + y

  /** A row of the map: 15 squares, free where the file says nothing. */
  def row(text: String, y: Int): String =
    value(text, "map", rowKey(y)).getOrElse("").padTo(MazeW, '_').take(MazeW)

  /** The text with this square of the map. */
  def setTile(text: String, x: Int, y: Int, tile: Char): String =
    if x < 0 || x >= MazeW || y < 0 || y >= MazeH || !LevelConfig.tileOfChar.contains(tile) then
      text
    else set(text, "map", rowKey(y), row(text, y).updated(x, tile))

  /** The text with the start of a player, counted from 0. */
  def setStart(text: String, player: Int, x: Int, y: Int): String =
    if player < 0 || player >= MaxPlayer || x < 0 || x >= MazeW || y < 0 || y >= MazeH
    then text
    else set(text, "player", s"pos${player + 1}", s"$x $y")

  /** The text with all the values of one section of another level file: with [graphics], the level
    * gets the look of the other one.
    */
  def copySection(text: String, from: String, section: String): String =
    IniFile.parse(from).section(section).fold(text) { source =>
      source.keys.toVector.sorted.foldLeft(text) { (level, key) =>
        source.string(key).fold(level)(set(level, section, key, _))
      }
    }

  /** The text of a level for 2 to this number of players ([info] gameMode). The kinds of game of
    * the level stay as they are.
    */
  def setPlayers(text: String, players: Int): String =
    val now = value(text, "info", "gameMode").getOrElse("")
    def kept(letter: Char): Char = if now.isEmpty || now.contains(letter) then letter else '-'
    val counts = "23456".map(c => if c - '0' <= math.max(players, 2) then c else '-')
    set(text, "info", "gameMode", s"${kept('R')}$counts${"STDL".map(kept)}")

  /** The numbers of a level file, with what a level of somebody can say there. The limits are wide:
    * a level of the original gives 100 bombs, another one a range of 200. They are there so that a
    * level cannot make the game count for ever.
    */
  val Numbers: Vector[(String, String, Int, Int)] = Vector(
    ("player", "bombs", 0, 255),
    ("player", "range", 0, 255),
    ("player", "specialBombs", 0, 255),
    ("player", "reclives", 0, 9),
    ("bombs", "nastyRange", 0, 255),
    ("bombs", "nastyGentle", 0, 100),
    ("bombs", "nastyCeil", 0, 255),
    ("bombs", "nextNasty", 0, 1000),
    ("map", "probBomb", -200, 200),
    ("map", "probRange", -200, 200),
    ("map", "probVirus", -200, 200),
    ("map", "probSpecial", -200, 200),
    ("map", "probHidden", -200, 200),
    ("map", "slowMotionBurst", 0, 1000),
    ("scrambleDraw", "numBlocks", 0, MazeW * MazeH),
    ("scrambleDel", "numBlocks", 0, MazeW * MazeH)
  )

  /** What is wrong with a level that somebody made: nothing, for a level that can be played.
    *
    * The rules are stricter than the game itself. A level of the original passes all of them.
    */
  def problems(text: String): Vector[String] =
    if text.length > MaxBytes then Vector("the file is too large for a level")
    else if text.exists(c => c > 0xff || (c < ' ' && c != '\n' && c != '\r' && c != '\t')) then
      Vector("the file has characters that a level cannot have")
    else if lines(text).exists(_.length > MaxLine) then Vector("a line is too long")
    else
      LevelConfig.parse(text) match
        case Left(why)    => Vector(why)
        case Right(level) =>
          val out = Vector.newBuilder[String]
          val starts = level.startPositions
          if starts.length < level.playersAllowed then
            out += s"the level is for ${level.playersAllowed} players, but has only " +
              s"${starts.length} start positions"
          // a start in a block is fine: the original has levels whose players start inside a
          // wall and walk out of it
          for ((x, y), player) <- starts.take(level.playersAllowed).zipWithIndex do
            if x >= MazeW || y >= MazeH then out += s"player ${player + 1} starts outside the map"
          val file = IniFile.parse(text)
          for
            (section, key, low, high) <- Numbers
            number <- file.section(section).flatMap(_.int(key))
            if number < low || number > high
          do out += s"[$section] $key must be between $low and $high"
          // the original stops on these: see docs/plan.md
          val bombs = Vector(
            "default" -> level.defaultBomb,
            "special" -> level.specialBomb,
            "hidden" -> level.evilBomb
          )
          // "default" is not a kind of bomb: the original then reads outside its tables
          for (name, bomb) <- bombs if bomb < 0 do out += s"the $name bomb must be a kind of bomb"
          for (name, bomb) <- bombs if bomb == BombType.Snipe do
            out += s"the $name bomb cannot be a snipe bomb"
          if level.evilBomb == BombType.Row || level.evilBomb == BombType.Column then
            out += "the hidden bomb cannot be a row or a column bomb: it has no owner"
          out.result()

  /** A level to start from: walls around an empty map, and six players. */
  val Empty: String =
    """; XBlast TNT level
      |
      |[info]
      |name=New level
      |author=
      |hint=
      |gameMode=R23456STDL
      |
      |[shrink]
      |type=spiral
      |
      |[func]
      |extra=void
      |
      |[player]
      |bombs=1
      |range=2
      |pos1=1 1
      |pos2=13 11
      |pos3=13 1
      |pos4=1 11
      |pos5=7 1
      |pos6=7 11
      |
      |[bombs]
      |
      |[graphics]
      |block00=karo_light		#000000 #FFD700 #FF8C00
      |block01=karo_light		#000000 #FFD700 #FF8C00
      |block02=pyramid		#000000 #3CB371 #3CB371
      |block03=pyramid_R		#000000 #3CB371 #3CB371
      |block04=extra		#000000 #FFD700 #1E90FF
      |block05=extra_O		#000000 #FFD700 #1E90FF
      |block06=bomb
      |block07=range
      |block08=trap
      |block09=bomb
      |block10=score_floor		#4169E1 #4169E1 #4169E1
      |
      |[map]
      |probBomb=24
      |probRange=24
      |probVirus=8
      |probSpecial=0
      |probHidden=0
      |extraDistribution=none
      |row00=BBBBBBBBBBBBBBB
      |row01=B_____________B
      |row02=B_____________B
      |row03=B_____________B
      |row04=B_____________B
      |row05=B_____________B
      |row06=B_____________B
      |row07=B_____________B
      |row08=B_____________B
      |row09=B_____________B
      |row10=B_____________B
      |row11=B_____________B
      |row12=BBBBBBBBBBBBBBB
      |""".stripMargin
