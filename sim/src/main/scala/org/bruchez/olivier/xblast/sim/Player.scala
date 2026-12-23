// From player.h and player.c of XBlast TNT 2.10.4, (C) by Oliver Vogel and the XBlast TNT team.
// GPL-2.0-or-later.
package org.bruchez.olivier.xblast.sim

/** One player (BMPlayer). Flags and counters are numbers, like in the original. */
final class Player(val index: Int):
  var y = 0
  var x = 0
  var id = 0
  var team = 0
  var disp = 0
  var dSoll = 0
  var dIst = 0
  var dLook = 0
  var invincible = 0
  var dying = 0
  var stunned = 0
  var health = 0
  var illness = 0
  var speed = 0
  var illtime = 0
  var junkie = 0
  var lives = 0
  var stop = 0
  var evilill = 0
  var score = 0
  var range = 0
  var choiceBombType = 0
  var bombs = 0
  var suckButton = 0
  var iniextraFlags = 0
  var revextraFlags = 0
  var specialBombs = 0
  var remoteControl = 0
  var kick = 0
  var airButton = 0
  var victories = 0
  var teleport = 0
  var cloaking = 0
  var numExtras = 0
  var abort = 0
  var morphed = 0
  var numMorph = 0
  var inActive = 0
  var jumpButton = 0
  var revive = 0
  var frogger = 0
  var laola = 0
  var looser = 0
  var ghost = 0
  var numSnipe = 0
  var sniping = 0
  var daleif = 0
  var daleifing = 0
  var farted = 0
  var farter = 0
  var bfarter = 0
  var smelly = 0
  var electrify = 0
  var throughCount = 0
  var through = 0
  var phantom = 0

  /** which player's colours the sprite shows (the "swapcolor" extra changes it); display only, so
    * it is not part of the state of the oracle
    */
  var color: Int = index

  /** The state, as the oracle writes it. */
  private[sim] def dump(out: StateBuffer): Unit =
    out.put(y)
    out.put(x)
    out.put(id)
    out.put(team)
    out.put(disp)
    out.put(dSoll)
    out.put(dIst)
    out.put(dLook)
    out.put(invincible)
    out.put(dying)
    out.put(stunned)
    out.put(health)
    out.put(illness)
    out.put(speed)
    out.put(illtime)
    out.put(junkie)
    out.put(lives)
    out.put(stop)
    out.put(evilill)
    out.put(score)
    out.put(range)
    out.put(choiceBombType)
    out.put(bombs)
    out.put(suckButton)
    out.put(iniextraFlags)
    out.put(revextraFlags)
    out.put(specialBombs)
    out.put(remoteControl)
    out.put(kick)
    out.put(airButton)
    out.put(victories)
    out.put(teleport)
    out.put(cloaking)
    out.put(numExtras)
    out.put(abort)
    out.put(morphed)
    out.put(numMorph)
    out.put(inActive)
    out.put(jumpButton)
    out.put(revive)
    out.put(frogger)
    out.put(laola)
    out.put(looser)
    out.put(ghost)
    out.put(numSnipe)
    out.put(sniping)
    out.put(daleif)
    out.put(daleifing)
    out.put(farted)
    out.put(farter)
    out.put(bfarter)
    out.put(smelly)
    out.put(electrify)
    out.put(throughCount)
    out.put(through)
    out.put(phantom)
