// From shrink.c of XBlast TNT 2.10.4, (C) by Oliver Vogel and the XBlast TNT team.
// GPL-2.0-or-later.
package org.bruchez.olivier.xblast.sim

import scala.collection.mutable

/** One step of the shrink: at this frame, this square becomes this tile. */
final case class ShrinkStep(time: Int, block: Int, x: Int, y: Int)

/** Builds the list of shrink steps of a level. */
object Shrink:

  import Geom.GameTime
  import ShrinkData.*

  /** The frames before a shrink step when the warning sound plays. */
  val WarnOffset = 55

  /** The last step of every list: it never happens. */
  private val End = ShrinkStep(2 * GameTime, 0, 0, 0)

  // the sound that CreateGenericShrink chose last, while a table is built
  private var chosenSound = -1

  /** The sound that the original keeps after it built the table of this shrink, or -1: only
    * CreateGenericShrink chooses one.
    */
  def sound(shrinkType: Int): Int = synchronized {
    chosenSound = -1
    table(shrinkType)
    chosenSound
  }

  /** ConfigLevelShrink: the steps in the order of their time. The last one is the end mark. */
  def table(shrinkType: Int): Array[ShrinkStep] = synchronized {
    buildTable(shrinkType)
  }

  private def buildTable(shrinkType: Int): Array[ShrinkStep] =
    import ShrinkType.*
    shrinkType match
      case Spiral         => spiral(1, 2, GameTime / 2, 4, styleRise2)
      case SpeedSpiral    => spiral(1, 2, GameTime / 2, 2, styleRise2)
      case SpiralPlus     => spiral(0, 2, GameTime / 2, 4, styleRise2Plus)
      case Spiral3        => spiral(1, 3, GameTime / 2, 4, styleRise2)
      case Spiral23       => spiral(2, 3, GameTime / 2, 2, styleRise2Plus)
      case SpiralLego     => spiral(3, 3, 3 * GameTime / 4, 4, styleRise2Plus)
      case EarlySpiral    => spiral(1, 2, 3 * GameTime / 8, 4, styleRise2)
      case Compound       => compound(1, 5, GameTime / 6, GameTime / 6, styleCompound)
      case CompoundF      => fancyCompound(1, 5, GameTime / 6, GameTime / 6, styleCompound)
      case Compound2F     => fancyCompound(1, 2, GameTime / 2, GameTime / 6, styleCompound)
      case LazyCompoundF  => fancyCompound(1, 3, GameTime / 3, GameTime / 3, styleCompoundSolid)
      case CompoundSolid  => compound(1, 5, GameTime / 6, GameTime / 6, styleCompoundSolid)
      case SavageCompound =>
        compound(2, 5, GameTime / 6, GameTime / 3, styleSavageCompound)
      case CompoundExtra => compound(2, 5, GameTime / 6, GameTime / 6, styleCompoundExtra)
      case Down          =>
        generic(
          verticalShriData,
          verticalXoff,
          1,
          11,
          1,
          GameTime / 11,
          GameTime / 11,
          0,
          false,
          styleCompound
        )
      case DownF =>
        generic(
          verticalShriData,
          verticalXoff,
          1,
          11,
          1,
          GameTime / 11,
          GameTime / 11,
          1,
          false,
          styleCompound
        )
      case Quad =>
        generic(quadShriData, quadXoff, 1, 3, 1, GameTime / 2, 0, 16, true, styleRise2)
      case ConstrictWave =>
        generic(quadShriData, quadXoff, 1, 3, 1, GameTime / 2, 5, 5, false, styleRise2Plus)
      case OutwardSpiral =>
        generic(spiralShriData, spiralXoff, 2, 5, 1, 3 * GameTime / 8, -100, -3, false, styleRise2)
      case Horiz =>
        generic(horizShriData, horizXoff, 1, 5, 1, GameTime / 8, 0, 20, true, styleRise2)
      case Circle =>
        generic(circleData, circleXoff, 0, 4, 1, GameTime / 8, 0, 20, true, styleRise2)
      case Move =>
        generic(moveData, moveXoff, 0, 119, 1, 1, 0, 34, true, styleMove)
      case IstySpiral3    => spiral(1, 3, GameTime / 12, 5, styleRise2)
      case IstyCompound2F => fancyCompound(2, 5, GameTime / 2, GameTime / 4, styleCompound)
      case Diag           =>
        generic(diagShriData, diagXoff, 1, 23, 1, GameTime / 23, GameTime / 23, 0, true, styleRise2)
      case OutwardExtra =>
        compound(1, 3, GameTime / 2, -GameTime / 6, styleOutwardCompoundExtra)
      case Spiral5 => spiral(1, 5, GameTime / 4, 5, styleRise2)
      case _       => Array(End)

  /** CreateSpiralShrink */
  private def spiral(start: Int, end: Int, time: Int, speed: Int, style: Array[Int]) =
    generic(spiralShriData, spiralXoff, start, end, 1, time, 0, speed, true, style)

  /** CreateCompoundShrink */
  private def compound(start: Int, end: Int, time: Int, speed: Int, style: Array[Int]) =
    generic(spiralShriData, spiralXoff, start, end, 1, time, speed, 0, false, style)

  /** CreateFancyCompoundShrink */
  private def fancyCompound(start: Int, end: Int, time: Int, speed: Int, style: Array[Int]) =
    generic(quadShriData, spiralXoff, start, end, 1, time, speed, 2, false, style)

  /** CreateGenericShrink.
    *
    * @param data
    *   squares: x, y, offset, level
    * @param style
    *   what happens on each square: time offset, level offset, tile
    */
  private def generic(
      data: Array[Int],
      xoffData: Array[Int],
      startLevel: Int,
      endLevel: Int,
      incLevel: Int,
      startTime: Int,
      levelIncTime: Int,
      offsetIncTime: Int,
      flags: Boolean,
      style: Array[Int]
  ): Array[ShrinkStep] =
    val steps = mutable.ArrayBuffer.empty[ShrinkStep]
    val bigXoff = if flags then xoffData(startLevel) else 0
    var st = 0
    while st < style.length do
      val stOffset = style(st)
      val stLevel = style(st + 1)
      val block = style(st + 2)
      var i = 0
      while i < data.length do
        val offset = data(i + 2)
        val realLevel = data(i + 3) - stLevel
        if (incLevel > 0 && realLevel >= startLevel && realLevel <= endLevel) ||
          (incLevel < 0 && realLevel <= startLevel && realLevel >= endLevel)
        then
          var delLevel = realLevel - startLevel
          if delLevel < 0 && incLevel < 0 then delLevel = -delLevel
          if delLevel >= 0 && incLevel >= 0 && delLevel % incLevel == 0 then
            val levelStep = delLevel / incLevel
            val xoff = if flags then xoffData(realLevel) else 0
            chosenSound = if flags then Sound.Spiral else Sound.Compound
            steps += ShrinkStep(
              startTime + levelStep * levelIncTime + (offset + xoff - bigXoff) * offsetIncTime +
                stOffset,
              block,
              data(i),
              data(i + 1)
            )
        i += 4
      st += 3
    steps += End
    // qsort of the C library of Linux keeps the order of steps with the same time
    steps.sortBy(_.time).toArray
