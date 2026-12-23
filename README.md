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
| `assets/` | the original levels, images, sprites and sounds, not modified |
| `oracle/` | the original game compiled without display: it records the state of every frame, and what the screen would show, to check the port against it |
| `sim/` | the rules of the game in Scala, and what to draw and play after each frame, for the JVM and the browser |
| `media/` | Scala code that reads the original image files and gives them their colours |
| `protocol/` | the messages between a server and its clients, and the match that both sides play from them. No network yet |
| `server/` | the server: lobby, rooms, matches, over WebSocket. The browser client does not use it yet |
| `client/` | the game in the browser: canvas, keyboard, sounds. For now, a local game against bots |
| `packer/` | writes the packs of files that the client loads |
| `fidelity/` | tests that compare `sim/` and `media/` with the results of the oracle |
| `tools/` | scripts that write Scala code from the original source |
| `docs/` | plan |

## Play in the browser

```sh
sbt client/web
python3 -m http.server 8000 --bind 127.0.0.1 --directory client/target/web
```

Then open `http://127.0.0.1:8000/`. This is a local game: you against bots of the original,
on levels chosen at random. Arrows or W A S D to walk, space to drop a bomb, shift for the
special key, P for pause, N to give the level up. Space or Enter starts a level and goes on
after it. Before a level, the screen shows what the level is like, with the texts of the
original. Between two levels comes the score board; the first player with three victories
wins the game.

Under the game are the settings: your name, your shape (the 20 shapes of the original), the
number of bots (1 to 5), the lives, the victories that win the game, and the keys. The
browser keeps them. There is no network game yet.

## Run the server

```sh
sbt server/run
```

The server listens on `ws://127.0.0.1:8787/ws`. Its settings come from the environment:
`XBLAST_HOST`, `XBLAST_PORT`, `XBLAST_LEVELS` (the directory of the level files),
`XBLAST_WEB` (a directory with the files of the browser client, to give them out too) and
`XBLAST_ORIGINS` (the sites whose pages may connect, with commas between them).

The server has no TLS and no accounts: it is made to run behind a reverse proxy.

## Build and test

```sh
sbt test
```

This needs sbt, a JDK (17 or later) and Node.js (for the tests in JavaScript). The tests
read the reference results in `oracle/`; they do not need Docker. Docker is only needed
to run the oracle again.

The tests replay the 36 reference games of `oracle/golden/` and the three games of four
levels of `oracle/golden-series/` frame by frame, on the JVM and in JavaScript. In the games
played by bots, the bots of the Scala code must choose the same keys as the bots of the
original. After each frame, the Scala code must also show the same thing as the original:
the same squares, the same status bar, the same sprites in the same order, the same
sounds. The tests also read the 1595 image files of `assets/image/` and compare their
pixels, plain and coloured, with what the original reads. To replay the 6449 games of the sweep and the 300 games of six levels too (about
20 seconds), and to see which lines of the code these games use:

```sh
oracle/sweep.sh /tmp/sweep                      # needs Docker, about 15 minutes
oracle/series.sh /tmp/series                    # needs Docker, about 2 minutes
export XBLAST_SWEEP_DIR=/tmp/sweep XBLAST_SERIES_DIR=/tmp/series
sbt fidelity/test
sbt clean coverage fidelity/test simJVM/coverageReport
```

## Fidelity

The port is checked against the original, not against our memory of it. The
[oracle](oracle/README.md) plays games with the C code of 2006 and writes the state after
every frame. The Scala simulation must give the same state at every frame, on every level.

## Licence

GPL-2.0-or-later, like the original code and levels this work derives from. See
[`COPYING`](COPYING).
