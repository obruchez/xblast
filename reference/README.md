# Reference material

## `xblast-2.10.4/`

The source code of XBlast TNT 2.10.4 (2006), the last release of the original game, as
it is in the upstream tarball. Nothing is modified here: the oracle compiles these files
directly, and the Scala simulation is transcribed from them.

- Tarball: `xblast-tnt_2.10.4.orig.tar.gz` from the Ubuntu archive
  (`http://archive.ubuntu.com/ubuntu/pool/universe/x/xblast-tnt/`).
- SHA-256: `93cd7c47ff83e00655605fcbec6a031f75d170d7eb467b85bcbe6c1733bcc213`
- Licence: GPL-2.0-or-later (see `COPYING`).
- Authors: Oliver Vogel (original XBlast, from 1993), then Koen, Skywalker, Bombenfutter,
  ALu, Kuni, Snowcrash and Alfie (`AUTHORS`), with additions from the EPFL version.
- Upstream: <https://xblast.sourceforge.net/> (CVS, not active since 2006).

The core of the game is in `bomb.c`, `player.c`, `map.c`, `shrink.c`, `func.c`,
`scramble.c`, `level.c`, `game.c`, `random.c` and `bot.c`.
