// From func.c of XBlast TNT 2.10.4, (C) by Oliver Vogel and the XBlast TNT team.
// GPL-2.0-or-later.
package org.bruchez.olivier.xblast.sim

import PlayerConst.*

/** The special extra of a level and its special key. */
final class Specials(game: Game):

  private val level = game.level
  private def logic = game.logic
  private def bombs = game.bombs
  private def rng = game.rng
  private def play(sound: Int, ps: Player): Unit =
    game.display.play(sound, Sound.position(ps.x))

  /** The same function, with a sound first. */
  private def withSound(sound: Int)(f: Player => Unit): Player => Unit = ps =>
    play(sound, ps)
    f(ps)

  /** specialExtraFunc: what happens when a player picks up the special extra. */
  val extra: Player => Unit = LevelConfig.extraNames(level.specialExtra) match
    case "air"            => extraAir
    case "bfarter"        => ps => ps.bfarter = 1
    case "choicebombtype" => extraChoice
    case "cloak"          => extraCloak
    case "daleif"         => ps => ps.daleif = 0
    case "electrify"      => ps => ps.electrify = ExtraElectrifyCount
    case "evilgrail"      => ps => ps.evilill = IllDeathTime
    case "farter"         => ps => ps.farter = 1
    case "frogger"        => ps => ps.frogger += 1
    case "ghost"          => withSound(Sound.NewPump)(ps => ps.ghost = ExtraGhostTime)
    case "holyGrail"      => extraHolyGrail
    case "igniteAll"      => withSound(Sound.Butt)(_ => bombs.igniteAllBombs())
    case "invincible"     => extraInvincible
    case "jump"           => withSound(Sound.NewPump)(ps => ps.jumpButton += 1)
    case "junkie"         => withSound(Sound.Inj)(ps => ps.junkie = 384 + rng.number(31))
    case "kick"           => withSound(Sound.NewKick)(ps => ps.kick = 1)
    case "life"           => extraLife
    case "longStunned"    => extraLongStunned
    case "mayhem"         => extraMayhem
    case "morph"          => ps => ps.numMorph += 1
    case "multiple"       => extraMultiple
    case "phantom"        => extraPhantom
    case "poison"         => extraPoison
    case "rc"             => withSound(Sound.NewRc)(ps => ps.remoteControl = 1)
    case "revive"         => ps => ps.revive += 1
    case "slow"           => extraSlow
    case "snipe"          => ps => ps.numSnipe += 1
    case "specialBomb"    => withSound(Sound.SpBomb)(ps => ps.specialBombs += 3)
    case "speed"          => extraSpeed
    case "speed2"         => extraSpeed2
    case "steal"          => extraSteal
    case "stop"           => ps => ps.stop = 1
    case "stunOthers"     => ps => logic.stunOtherPlayers(ps.team, StunTime * 4)
    case "sucker"         => withSound(Sound.NewPump)(ps => ps.suckButton = 1)
    case "swapcolor"      => ps => logic.swapColorOtherPlayers(ps.team)
    case "swapposition"   => ps => logic.swapPositionOtherPlayers(ps.team)
    case "teleport" => withSound(Sound.NewTele)(ps => if ps.teleport == 0 then ps.teleport = 1)
    case "through"  => ps => ps.throughCount += 1
    case _          => _ => ()

  /** specialKeyFunc: what the special key does. */
  val key: Player => Unit = LevelConfig.keyNames(level.specialKey) match
    case "air"            => keyAir
    case "bfarter"        => keyBfarter
    case "choicebombtype" => keyChoice
    case "cloak"          => keyCloak
    case "electrify"      => keyElectrify
    case "farter"      => ps => if ps.lives > 0 && ps.farter != 0 then logic.fartOnOtherPlayers(ps)
    case "frogger"     => keyFrogger
    case "jump"        => keyJump
    case "morph"       => keyMorph
    case "rc"          => keyRc
    case "snipe"       => keySnipe
    case "specialBomb" => ps => logic.dropBomb(ps, BombType.Special)
    case "stop"        => ps => if ps.stop > 0 then bombs.stopPlayersBombs(ps)
    case "sucker"      => keySuck
    case "teleport"    => ps => if ps.teleport == 1 then ps.teleport = TeleportTime
    case "through"     => keyThrough
    case _             => _ => ()

  private def keyAir(ps: Player): Unit =
    if ps.airButton > 0 && ps.lives > 0 then
      play(Sound.Pump, ps)
      bombs.doAir(ps)

  private def keySuck(ps: Player): Unit =
    if ps.suckButton > 0 && ps.lives > 0 then
      play(Sound.Pump, ps)
      bombs.doSuck(ps)

  private def keyJump(ps: Player): Unit =
    if ps.jumpButton > 0 && ps.lives > 0 then
      play(Sound.Pump, ps)
      bombs.doJump(ps)

  private def keyRc(ps: Player): Unit =
    if ps.remoteControl > 0 && bombs.ignitePlayersBombs(ps) != 0 then play(Sound.Shoot, ps)

  private def keyCloak(ps: Player): Unit =
    ps.cloaking *= -1
    if ps.cloaking > 0 then play(Sound.DeCloak, ps)
    else if ps.cloaking < 0 then play(Sound.EnCloak, ps)

  private def extraInvincible(ps: Player): Unit =
    play(Sound.Invinc, ps)
    ps.illtime = 0
    ps.illness = ps.health
    ps.invincible += ExtraInvincible

  private def extraAir(ps: Player): Unit =
    play(Sound.NewPump, ps)
    ps.airButton = 1

  private def extraChoice(ps: Player): Unit =
    if ps.choiceBombType == BombType.Count then
      ps.choiceBombType = logic.choiceBombFrom(level.defaultBomb)
      logic.showChoice(ps)

  private def keyChoice(ps: Player): Unit =
    if ps.choiceBombType != BombType.Count then
      ps.choiceBombType = logic.choiceBombFrom((ps.choiceBombType + 1) % BombType.Count)
      logic.showChoice(ps)

  private def keyThrough(ps: Player): Unit =
    if ps.throughCount > 0 && ps.lives > 0 then
      if ps.through != 0 then ps.through = 0
      else
        ps.through = ExtraThroughTime
        ps.throughCount -= 1

  private def keyFrogger(ps: Player): Unit =
    if ps.lives > 0 && ps.frogger != 0 && ps.dying == 0 then logic.doFrog(ps)

  private def extraPoison(ps: Player): Unit =
    if ps.invincible == 0 then ps.dying = Geom.DeadTime

  private def extraLongStunned(ps: Player): Unit =
    play(Sound.Stun, ps)
    ps.stunned = StunTime * 4

  private def run(ps: Player): Unit =
    ps.illness = Health.IllRun
    ps.health = Health.IllRun
    ps.illtime = 0

  private def extraSpeed(ps: Player): Unit =
    play(Sound.Fast, ps)
    run(ps)

  private def extraSpeed2(ps: Player): Unit =
    extraSpeed(ps)
    ps.speed += 1

  private def extraSlow(ps: Player): Unit =
    play(Sound.Slow, ps)
    ps.illness = Health.IllSlow
    ps.health = Health.IllSlow
    ps.illtime = 0

  private def extraMayhem(ps: Player): Unit =
    play(Sound.Slay, ps)
    ps.kick = 1
    run(ps)

  private def extraHolyGrail(ps: Player): Unit =
    play(Sound.Holy, ps)
    ps.lives += logic.killOtherPlayers(ps.team)
    if ps.lives > 9 then ps.lives = 9
    ps.invincible = NewInvincible
    ps.dying = Geom.DeadTime

  private def extraSteal(ps: Player): Unit =
    ps.bombs += logic.stealBombsOtherPlayers(ps.team)
    ps.range += logic.stealRangeOtherPlayers(ps.team)

  private def extraLife(ps: Player): Unit =
    play(Sound.Life, ps)
    if ps.lives < 9 then ps.lives += 1

  private def extraMultiple(ps: Player): Unit =
    rng.number(11) match
      case 0 | 1 => extraSpeed(ps)
      case 2 | 3 => extraPoison(ps)
      case 4 | 5 => extraInvincible(ps)
      case 6 | 7 => extraLongStunned(ps)
      case 8 | 9 => extraAir(ps)
      case 10    => extraLife(ps)
      case _     => ()

  private def keyElectrify(ps: Player): Unit =
    if ps.lives > 0 && ps.electrify != 0 then
      if logic.electrifyOtherPlayers(ps.id) then ps.electrify = 0 else ps.electrify -= 1

  private def keyBfarter(ps: Player): Unit =
    if ps.lives > 0 && ps.bfarter != 0 then
      logic.fartOnOtherPlayers(ps)
      bombs.doAir(ps)

  private def extraCloak(ps: Player): Unit =
    var w = 1
    if ps.cloaking < 0 then
      ps.cloaking *= -1
      w = -1
    ps.cloaking += 2 * ExtraInvincible
    ps.cloaking *= w
    play(Sound.NewCloak, ps)

  private def keyMorph(ps: Player): Unit =
    if 0 < ps.numMorph && 0 < ps.bombs && ps.morphed == 0 then
      ps.morphed = 1
      logic.dropBomb(ps, BombType.Default)

  private def extraPhantom(ps: Player): Unit =
    if ps.phantom == 0 then ps.phantom = 3 * ExtraInvisible else ps.phantom += ExtraInvisible

  private def keySnipe(ps: Player): Unit =
    if 0 < ps.numSnipe && 0 < ps.bombs && ps.sniping == 0 then
      ps.sniping = 2
      logic.dropBomb(ps, BombType.Default)
      ps.sniping = 1
    else if ps.sniping == 1 && bombs.ignitePlayersBombs(ps) != 0 then
      ps.sniping = 1
      ps.dSoll = Dir.Stop
