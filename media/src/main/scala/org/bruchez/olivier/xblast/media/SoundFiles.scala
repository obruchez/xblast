package org.bruchez.olivier.xblast.media

/** A sound of the original (the table of xbsndsrv.c): 8 bits per sample, 128 for silence, 22050
  * samples per second.
  *
  * @param repeat
  *   played again and again, until the game stops it
  * @param mono
  *   one channel, that the game places between left and right. If not: two channels, the samples of
  *   left and right in turn
  */
final case class SoundFile(name: String, repeat: Boolean, mono: Boolean)

object SoundFiles:

  val SampleRate = 22050

  private def one(name: String) = SoundFile(name, repeat = false, mono = true)
  private def two(name: String) = SoundFile(name, repeat = false, mono = false)
  private def loop(name: String) = SoundFile(name, repeat = true, mono = false)

  /** The file of each sound, by its number (`Sound` in `sim`). The six songs at the end are not in
    * the package of the sounds.
    */
  val table: Vector[SoundFile] = Vector(
    two("xb_bad"),
    one("xb_drop"),
    one("xbnbmb"),
    one("xbnkick"),
    one("xbnpmp"),
    one("xbnrc"),
    one("xbfire"),
    two("xb_dead"),
    one("xb_expl"),
    one("xb_kick"),
    one("xb_pump"),
    two("xb_ouch"),
    two("xb_intro"),
    two("xb_appl"),
    two("xb_app2"),
    one("xb_butt"),
    two("xb_shoot"),
    two("xb_nvis"),
    two("xb_nvnc"),
    one("xbntel"),
    one("xbtele"),
    two("xbinj"),
    one("xbmbmb"),
    two("xb_won"),
    two("xb_haunt"),
    one("xb_spir"),
    one("xb_spbmb"),
    one("xbslide"),
    two("xbfin"),
    two("xb_warn"),
    two("xb_stun"),
    loop("xb_whrl"),
    two("xb_cmpnd"),
    one("xbtele1"),
    one("xbtele2"),
    two("xbholy"),
    one("xbcloak"),
    one("xbdcloak"),
    one("xbfast"),
    one("xbslow"),
    one("xbslay"),
    one("xblife"),
    one("xbcloakx"),
    one("xb_bombmorph"),
    one("xbstep1"),
    one("xbstep2"),
    one("xbstep3"),
    one("xbstep4"),
    one("xbstep5"),
    one("xbstep6"),
    loop("xbsng1"),
    loop("xbsng2"),
    loop("xbsng3"),
    loop("xbsng4"),
    loop("xbsng5"),
    loop("xbsng6")
  )

  /** How loud a mono sound is on the left and on the right, for its position from 0 (left) to 15
    * (right): the sound server of the original multiplies the samples by these numbers. The left
    * one is negative: the original turns the wave upside down there.
    */
  def gains(position: Int): (Double, Double) =
    ((position - 15 + 1) / 16.0, (position + 1) / 16.0)
