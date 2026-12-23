# XBlast

A re-implementation of [XBlast TNT](https://xblast.sourceforge.net/), the multi-player
bomb game of the 1990s and 2000s, in Scala 3 for the browser (Scala.js) and the server (JVM).

This is not a fork: the C code of the original is the reference, and the game is written
again. The goals are a permanent server with a lobby, a network that works over the
Internet, accounts and a ranking, replays, all the original levels with an editor, and
exactly the same gameplay as the original.

**Status: work in progress.** The plan and the state of each step are in
[`docs/plan.md`](docs/plan.md) (in French).

## What is here

| Directory | Content |
|---|---|
| `reference/` | source code of XBlast TNT 2.10.4, not modified |
| `assets/levels/` | the 1188 original levels |
| `oracle/` | the original game compiled without display: it records the state of every frame, to check the port against it |
| `docs/` | plan |

## Fidelity

The port is checked against the original, not against our memory of it. The
[oracle](oracle/README.md) plays games with the C code of 2006 and writes the state after
every frame. The Scala simulation must give the same state at every frame, on every level.

## Licence

GPL-2.0-or-later, like the original code and levels this work derives from. See
[`COPYING`](COPYING).
