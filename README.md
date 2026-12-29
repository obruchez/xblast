# XBlast

## Play it now: [xblast.bruchez.org](https://xblast.bruchez.org/)

In the browser, nothing to install. Alone against the bots, or with others in a room.

[![A match of XBlast: players, bombs and explosions](docs/screenshot.png)](https://xblast.bruchez.org/)

A re-implementation of [XBlast TNT](https://xblast.sourceforge.net/), the multi-player
bomb game of the 1990s and 2000s, in Scala 3 for the browser (Scala.js) and the server (JVM).

This is not a fork: the C code of the original is the reference, and the game is written
again. The goals are a permanent server with a lobby, a network that works over the
Internet, accounts and a ranking, replays, all the original levels with an editor, and
exactly the same gameplay as the original.

**Status: online since December 2026.**

## What is here

| Directory | Content |
|---|---|
| `reference/` | source code of XBlast TNT 2.10.4, not modified |
| `assets/` | the original levels, images, sprites and sounds, not modified |
| `oracle/` | the original game compiled without display: it records the state of every frame, and what the screen would show, to check the port against it |
| `sim/` | the rules of the game in Scala, and what to draw and play after each frame, for the JVM and the browser |
| `media/` | Scala code that reads the original image files and gives them their colours |
| `protocol/` | the messages between a server and its clients, and the match that both sides play from them |
| `server/` | the server: lobby, rooms, matches, over WebSocket |
| `client/` | the game in the browser: canvas, keyboard, sounds. A local game against bots, or a match on a server |
| `packer/` | writes the packs of files that the client loads |
| `fidelity/` | tests that compare `sim/` and `media/` with the results of the oracle |
| `tools/` | scripts that write Scala code from the original source |
| `docs/` | picture of the game |

## Play in the browser

The game is online at <https://xblast.bruchez.org/>. To run the page on your own machine:

```sh
sbt client/web
python3 -m http.server 8000 --bind 127.0.0.1 --directory client/target/web
```

Then open `http://127.0.0.1:8000/`. This is a local game: you against bots of the original,
on levels chosen at random. Arrows or W A S D to walk, space to drop a bomb, shift for the
special key, P for pause, N to give the level up (these two in a local game only: a match
with others has no pause). Space or Enter starts a level and goes on after it. Before a level, the screen shows what the level is like, with the texts of the
original. Between two levels comes the score board; the first player with three victories
wins the game.

Under the game are the settings: your name, your shape (the 20 shapes of the original), the
number of bots (1 to 5), the lives, the victories that win the game, and the keys. The
browser keeps them.

## Play with others

```sh
sbt client/web
XBLAST_WEB=client/target/web sbt server/run
```

Then open <http://127.0.0.1:8787/> in two windows, with two different player names. Under
the game, "Connect" leads to the lobby: open a room, give its link to the others, choose the
bots, the lives, the victories and the teams, and start the match. Somebody who comes during
a match watches it.

The server decides everything. Each client sends its keys, and plays the same game from the
keys that the server confirms; once per second it compares its state with the state of the
server.

The settings of the server come from the environment: `XBLAST_HOST` (127.0.0.1),
`XBLAST_PORT` (8787), `XBLAST_LEVELS` (the directory of the level files), `XBLAST_WEB` (a
directory with the files of the browser client, to give them out too), `XBLAST_ORIGINS`
(the sites whose pages may connect, with commas between them), `XBLAST_REPLAYS` (a
directory to keep the replays in), `XBLAST_ACCOUNTS` (the database file of the accounts and
the rankings) and `XBLAST_JOURNAL` (a file for the journal of the server).

With `XBLAST_JOURNAL`, the server writes who came, for how long, and what matches were
played: names and codes of rooms, never an address. `Journal FILE` shows it day by day (see
[`deploy/README.md`](deploy/README.md)).

With `XBLAST_REPLAYS`, the server keeps the replay of each match that ended (the last 500).
The room shows a link to watch the match again, with a pause, a speed, and a jump to any
level. A replay is a small file: the keys of each frame, about 1 kilobyte for a short match.
The page can also play a replay file from your computer.

With `XBLAST_ACCOUNTS`, a player can make an account (a name and a password, nothing else).
A match between two players with accounts or more counts for their ranking. The ranking is
the ATP ranking of the XBlast players of the EPFL: everybody starts with 1000 points, the
players of a match set their points in play, and the points are given out again in proportion
to the levels won. Somebody who leaves a match before its end gets nothing from it.

Under the settings of the page, "Level editor" opens an editor for levels: start from an
empty level, from a level of the original or from a file, click on the map, try the level
against the bots, and keep it as a file. The first player of a room can give this level to
the room: its matches are then played on it, and do not count for the ranking.

To run the server on a machine of your own, in a container with as few rights as possible
and behind a reverse proxy, see `deploy/README.md`.

A player with an account can take another password ("Change the password"): the server asks
for the password of now. A player who forgot the password asks the administrator.

There is no page for the administrator of a server. The accounts are managed from the
command line, also while the server runs:

```sh
sbt "server/runMain org.bruchez.olivier.xblast.server.Admin accounts.db list"
```

The other commands are `games NAME`, `password NAME` (the new password is read from the
input), `delete NAME` and `backup TO`.

The replays of real matches in `replays/` are part of the tests: they must always be played
the same way. To check replay files by hand:

```sh
sbt "server/runMain org.bruchez.olivier.xblast.server.ReplayCheck assets/levels replays"
```

The server has no TLS and no accounts: it is made to run behind a reverse proxy. Do not put
it on the Internet as it is.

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
