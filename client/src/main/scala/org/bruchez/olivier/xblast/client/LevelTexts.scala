package org.bruchez.olivier.xblast.client

import org.bruchez.olivier.xblast.sim.{LevelConfig, LevelInfo}

/** What the screen says about a level before it starts. */
object LevelTexts:

  /** The lines over the map: the name of the level, its author, its hint. */
  def banner(level: LevelConfig): Vector[String] =
    // a level of the editor can have no author
    val author = if level.author.trim.isEmpty then "" else s"created by ${level.author}"
    Vector(level.name, author, level.hint).filter(_.trim.nonEmpty)

  /** The three boxes of the original: what the players start with, how the level behaves, and its
    * extras.
    */
  def boxes(level: LevelConfig): Vector[(String, Vector[String])] =
    val info = LevelInfo(level)
    Vector("Player Info" -> info.player, "Level Info" -> info.level, "Extra Info" -> info.extra)
