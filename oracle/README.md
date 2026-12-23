# The oracle

The oracle is the original XBlast TNT 2.10.4, compiled without display, sound or network.
It plays levels from a list of jobs and writes the state of the game after every frame.
The Scala simulation must produce the same states: this is how we check that the port
plays exactly like the original.

## What is compiled

- The game logic is the C code of `reference/xblast-2.10.4`, **not modified**, with one
  exception about memory (see "Memory around the tables" below).
- `src/null_gui.c` implements the three interfaces of the original to the machine
  (`gui.h`, `snd.h`, `socket.h`) with functions that do nothing, or that only remember
  what the game asked to draw and to play.
- `src/oracle_main.c` replaces `xblast.c` (menus, event loop). It plays one level per job.
- `src/w_random.c`, `w_map.c`, `w_shrink.c`, `w_bomb.c`, `w_player.c`, `w_func.c` and
  `w_sprite.c` each include the original file of the same name and add functions that read
  its `static` variables. `w_bot.c` includes `bot.c` and gives its tables a fixed place in
  memory.
- Everything is built in a Debian container (`Dockerfile`, `build.sh`) with
  `-O0 -fwrapv -ffp-contract=off`, so that the result does not depend on the optimiser.

The Debian patches of `xblast-tnt` are not applied: they are not needed to compile these
files.

## One frame

The loop is the one of the server of the original (`game_server.c`):

1. `gameTime++`
2. the bots choose their actions (`Player_BotAction`), if the job uses them
3. `GameTurn (gameTime, ...)`
4. the actions of the players are read (random inputs are drawn here)
5. `GameEvalAction (...)`
6. `GameUpdateWindow ()`
7. the state is written

A level ends as in the original: at `GAME_TIME` (2888 frames), or when at most one team is
left and no explosion is running. `LevelResult` then gives the winning team.

## Running it

```sh
python3 oracle/jobs.py golden | oracle/run.sh /tmp/golden   # the 32 traces of oracle/golden
oracle/sweep.sh /tmp/sweep                                  # 6450 games, compared with sweep.sums
oracle/series.sh /tmp/series                                # 300 games of six levels, compared with series.sums
XBLAST_SWEEP_DIR=/tmp/sweep XBLAST_SERIES_DIR=/tmp/series sbt fidelity/test   # replays all these games in Scala
python3 oracle/trace.py info oracle/golden/Blitz.r4.trace.gz
python3 oracle/trace.py config oracle/golden/Blitz.r4.trace.gz   # what the level file says
python3 oracle/trace.py frames FILE player.list             # one line per frame
python3 oracle/trace.py diff FILE1 FILE2                    # first frame and fields that differ
```

`run.sh` needs Docker. It builds the image and the binary when they are missing.

## Jobs

One job per line, as `key=value` pairs:

| Key | Default | Meaning |
|---|---|---|
| `out` | | trace file to write (`/out/...` in the container) |
| `level` | | name of the level file, without `.xal` |
| `seed` | 1 | seed of the random generator of the game |
| `players` | 2 | 2 to 6 |
| `lives` | 1 | lives per player |
| `teams` | | one digit per player: 0 none, 1 red, 2 green, 3 blue |
| `randompos` | 0 | random start positions |
| `input` | `bots` | `bots`, `random` or `none` |
| `inputseed` | 1 | seed of the inputs (not the seed of the game) |
| `dirpct`, `bombpct`, `specialpct` | 12, 6, 3 | random inputs: chance per frame, in percent |
| `quiet` | 0 | random inputs: no bomb and no special key before this frame |
| `rare` | 0 | random inputs: chance per frame, out of 10000, of a key that is seldom used (suicide, laola, loser, abort, cancel the abort) |
| `reclives` | 0 | 1: a level that recommends a number of lives gets it, in place of `lives` |
| `then` | | names of more levels, with commas: the same players play them one after the other |
| `drop` | | `LEVEL:PLAYER` with commas: this player leaves the game just before this level (the first level is 0) |
| `maxframes` | 2888 | stop earlier |
| `full` | 0 | 1: write the whole state of every frame, 0: only its hash |
| `scene` | 0 | 1: also write what the screen shows after every frame (see "The scene") |

Each job runs in its own process (`fork`), so a job never depends on the jobs before it.

With `then`, a job is a game of several levels, and each level has its own trace: `x.trace`
for the first one, then `x+1.trace`, `x+2.trace`... The level number k uses the seed
`seed + k`. Between two levels the oracle does what the original does (`game_local.c`,
`game_server.c`): `LevelResult` a second time, to count the victory; `FinishLevel` and
`DeleteAllExplosions`; then `ConfigLevel` for the next level. A player named by `drop`
becomes inactive like a player whose connection is lost (`UpdatePlayerLink` of
`game_server.c`): no lives, and no place on the map of the next levels.

## Trace file

All numbers are little-endian.

```
"XBORACL1"                      8 bytes
header length                   u32
header                          text, one key=value per line
records                         until the end of the file
```

The header repeats the job and gives two lists of `name@offset`: `configschema` for the
level configuration and `schema` for the state. This is version 2 of the format
(`version=2` in the header): version 1 had no `C` record.

| Record | Content |
|---|---|
| `C` | u32 0, level configuration: same layout as a state, always with its values |
| `S` | u32 0, state: before the first frame |
| `F` | u32 gameTime, u8 number of players, one action byte per player, state |
| `E` | u32 gameTime, i32 winning team, state: after `LevelResult` |
| `R` | u32 gameTime, i32 winning team, state: after the second `LevelResult`, which counts the victory. Only in a game of several levels |
| `D` | u32 gameTime, the scene after this frame, in the layout of a state. Only with `scene=1`, after each `F` record |

A state is: u64 hash, u32 number of values, then the values (i32) if `full=1`.

- The action byte is the one of the network protocol of the original (`PlayerActionToByte`).
- The hash is FNV-1a, 64 bits, over the values as 4 bytes each, low byte first.
- The winning team is 255 when nobody won (draw or out of time).
- In a game of several levels, the header also has `index` (the place of the level, from
  0), `first` and `then` (the levels of the game) and `dropped` (the players who left just
  before this level).

## The state

In this order (see `CollectState`):

| Part | Values |
|---|---|
| `random.*` | the generator of the game: `gRand`, `i97`, `j97`, `c`, `u[97]` (doubles as two words) |
| `player.*` | number of players, then 56 fields per player (`BMPlayer`, in the order of `DumpPlayers`) |
| `map.*` | `maze` (16 x 14), `extra`, `explMaze`, `oldExplMaze` (15 x 13 each), `explDirty`, `explOldDirty`, `distribExtras` |
| `shrink.*` | shrink type, positions of the two cursors in the shrink table, `soundFlipflop` |
| `scramble.*` | time and rows of `scrambleDraw` and `scrambleDel` |
| `bomb.*` | counters, then the list of bombs: 21 fields per bomb (`Explosion`). Variable length, so it comes last |

## The level configuration

What `ConfigLevel` read from the level file, in this order (see `CollectConfig`):

| Part | Values |
|---|---|
| `info.gameMode` | one bit per letter of `R23456STDL` |
| `player.*` | range, bombs, recommended lives, special bombs, illness at start and after a revive, extras at start and after a revive, largest number of players, start positions (before they are shuffled) |
| `map.*` | the five limits of the extra probabilities, what happens to the extras of a dead player |
| `func.*` | special extra and special key, as their position in `extraTable` and `keyTable` |
| `bomb.*` | the three "click" functions (position in `bombClickTable`), start direction, fuse time, haunt, the three bomb types, nasty walls, `slowMotionBurst` |
| `graphics.block` | for each of the 11 kinds of block: its three colours (5 bits per channel; 65535 three times when the picture is used as it is), the length of the name of its picture, the name |
| `shrink.*` | shrink type, then the whole shrink table: time, tile, x, y for each step |

The map itself is not there: it is in `map.maze` of the first state.

Not in the state:

- sprites, status bar, messages, sounds: display only. They are in the scene;
- `kexplMaze` in `map.c`: written but never read;
- the level configuration: it does not change during a level, so it is written once,
  in the `C` record;
- the memory of the bots. What the bots choose is in the trace: the action bytes of each
  frame.

## The scene

The oracle has no screen, but the original still decides what to draw: the game calls its
drawing functions, and `null_gui.c` remembers the last call for each place. With `scene=1`,
a `D` record gives what the screen would show after the frame, as numbers:

| Part | Values |
|---|---|
| map | 13 rows of 15 squares: the block of the square, or 256 + the picture of its flames. This part comes from the memory of the map, not from the drawing calls: see "Stale squares" below |
| status bar | 2 rows of 20 tiles (`GUI_DrawScoreBlock`), then the 60 time leds (`GUI_DrawTimeLed`) |
| text boxes | their number, then for each one: x, y, width, height, flags, length of the text, its characters. One box per place, in the order of their first use |
| sprites | their number, then for each one: type (1 player, 2 bomb, 3 text, 4 icon), mode (0 hidden, 2 shown, 6 shown as a mask), x, y, `ysort`, animation, then the player or the kind of bomb. The order is the one of the list of `sprite.c`: the original draws them in this order |
| sounds | their number, then for each one: 1 play or 0 stop, the sound, its position. These are the sounds asked since the scene before |

-1 means that nothing was drawn there yet. The line of a job with `scene=1` ends with
`scene=` and a hash of all its scenes, then `stale=` (see below). `trace.py scene FILE
FRAME` prints one scene (the job needs `full=1` too).

The game states are the same with and without `scene=1`: the oracle makes the same calls,
it only writes more. All the jobs of `jobs.py` have `scene=1`.

Not in the scene: what the original shows between two levels and at the end of a level
(the winner who jumps, the score board). The oracle does not play these parts.

### Stale squares

The original does not draw the whole map at each frame. It marks the squares that changed,
and draws only these again. On a level without a wall around it, the game can write
outside the map, and then it marks the wrong square: the screen keeps the old picture of
a square until something else makes it draw the square again. So the screen of the
original can show an extra that is not there any more.

The Scala code does not copy this: it draws what the memory of the map says. So the map
of the scene comes from the memory too, and the oracle counts the difference: `stale=` is
the number of times a square of the screen did not show its memory, counted once per
square and per frame. It is 0 in all the reference games of `golden/`. It is more than 0
in 114 of the 6449 games of the sweep (test levels without walls, and one original level,
FullPowerRingOFire) and in 63 of the 1796 levels of the series.

## Memory around the tables

The original never checks the coordinates it uses with its tables (`maze`, `extra`,
`explMaze`, `bombMaze`). Two examples:

- an explosion at the edge of the map looks at the squares next to it, outside the map;
- a player who walks out of the map on the left comes back on the right at x = 960, one
  square after the last column, and can drop a bomb there.

What the game finds outside a table depends on where the compiler puts the variables. With
our first build, an explosion on the left edge read the flags that say which squares to
draw again: the display decided how long the explosion lasted.

So the oracle gives these tables a fixed place: `maze`, then `extra` right after it (as in
the first build), with 1024 zeros before and after; zeros around `explMaze` and `oldExplMaze`;
1024 empty entries around `bombMaze`. `w_map.c` and `w_bomb.c` do it with a few `#define`,
and `build.sh` gives them `map.c` and `bomb.c` without their `#include` line. No other line
of the original changes.

Two more tables get the same treatment, because the test levels (see below) showed that the
game can write outside them:

- the flags that say which squares to draw again (`redrawMaze`, `redrawStat`): a flame that
  leaves the map at the bottom sets a flag far after the end of the table;
- the table of 13 rows that `CheckDistribExpl` receives: a bomb that jumped out of the map
  has a row outside it. The oracle calls the original function with a copy of the table.

On the 1188 original levels, all this changed one game without bots out of 3564
(`FullPowerRingOFire.t6`: 341 frames in place of 394). It also made the bots crash in two
more games: they read the bombs of `bomb.c`.

The bots (`bot.c`) have the same problem, and `w_bot.c` treats it the same way:

- their three tables with one number per square (`laby_perf`, `laby_visit`,
  `laby_shrink`) are used without a check: a grenade next to the edge, or a level without
  a wall around it, sends them outside;
- they copy all the bombs of the game to a table of 100 (`bombes_tmp`);
- they read `fuse_times[curBombTime]`, where the table has 3 numbers and the index is a
  time (32, 64 or 128). So the bots of the original never knew the fuse time of their own
  bombs, and the part that makes "fungus" bombs grow in their forecast never runs.

With zeros around these tables, the bots do not crash any more: the 1290 games of four bots
of the sweep all end. About one game of bots in ten changed.

## Test levels

The original levels do not use every rule: no level has the bombs `row`, `column` and
`psycho` or the shrink types `circle`, `horizontal`, `move`, `outwardExtra` and `spiral5`,
and very few have a map without walls around it. `testlevels.py` writes 102 levels to
`oracle/levels/`: one per bomb type, one per special extra and one per shrink type, on
three kinds of maps, with every value of every other option used in turn. The sweep plays
them like the original levels.

These levels found four ways to stop the original. The test levels now avoid the first
three, and the Scala code does something simple in their place:

| What | The original | The Scala code |
|---|---|---|
| bomb type `snipe` (one original level has it as special bomb) | calls a function after the end of the table of the bomb types: crash | the bomb is a normal bomb |
| bomb `row` or `column` that no player dropped (hidden bomb, or made by another bomb) | reads the direction of a player who does not exist: crash | the bomb is a normal bomb |
| extra `speed2`, when the level puts a new extra on the map each time a player takes one, and the only free square is under the player | each step gives one more step: the game freezes until a counter overflows, after two billion steps | 1000 steps per frame at most |
| a player who walks out of a map that has no wall around it (one game of the test levels, `TestExtraJunkie.t6`) | the number of the picture of the player can be negative, and the display code reads it as a very big number: crash | no display code here: the game goes on. No reference for this game after the crash |

## What we learned

- **The random generator uses doubles** (Marsaglia and Zaman). All its values are multiples
  of 2^-24, so the same operations give the same bits in C, on the JVM and in JavaScript.
- **The bots are not part of the rules.** They only give keys, like a player: a trace
  records the actions they chose, and this is enough to replay it. They call `rand()` of
  the C library, not the generator of the game. The Scala code has the same bots
  (`Bots.scala`) and the same `rand()` (`LibcRand.scala`, the generator of glibc): in every
  game of bots of the sweep and of the series, they choose the same keys as the original at
  every frame.
- **A bot scales its random numbers through a `float`**: `(float) rand () / (RAND_MAX +
  1.0)`. The number loses its low bits, and the result can be the upper bound itself. Two
  of these lines multiply after the cast to `int`, so they give 0 almost always.
- **All the bots of a game share their memory**, and a part of it is never reset: the
  direction chosen last, a counter, what was written around the tables. So a bot depends on
  what the other bots did, and on the levels played before.
- **The bots of the original could crash**: before their tables got a fixed place,
  `TryItAndSee`, `TitleBombenhagel` and `emperorofmouls` with four bots stopped with a
  segmentation fault in `calc_laby_perf` (`bot.c`), and so did the bots on about ten test
  levels. On the original levels, the game logic itself never crashed.
- No level refused a game with 2, 3, 4 or 6 players (the numbers used by the sweep).
- **The start of a level has a few surprises**, all kept by the Scala code:
  - the tables that turn a word of a level file into a number are searched from the top,
    and the search stops at the first name that sorts after the word. Three tables are not
    sorted (`bombDirTable`, `fuseTimeTable`, `hauntFactorTable`): their last names are never
    found, and the default happens to be the same value;
  - the extras that a player has at the start (`initExtra`) are numbers, not bits, but
    several words are combined with "or" and the result is compared with "==";
  - the order of the welcome messages is drawn from the random generator of the game
    (`WelcomePlayers`). The players of the oracle have no welcome message;
  - the start extra `choicebombtype` uses the default bomb of the level played before;
  - a hidden bomb that moves from the start looks at the square next to it while the map
    is still being filled, so it sees the map of the level played before. In the first level
    of a game, the map before is empty;
  - the steps of the shrink are sorted by time with `qsort`. Steps with the same time keep
    their order with the C library of Linux, and this order decides who gets which extra.
- **A frame has a few surprises too**, all kept by the Scala code:
  - the order in which the players move is drawn again at every frame;
  - `MAX_JUNKIE_TIME` is a macro that draws a random number each time it is used;
  - a kick always draws a random number, even without the "daleif" illness;
  - a random illness can be the number 11, which is no illness at all;
  - a bomb only blinks and animates while it has a sprite: a bomb that explodes at once has
    none. These two numbers are part of the state that the oracle writes;
  - when a player dies, the choice of who laughs at him uses the random generator of the
    game, up to six times;
  - the level stops as soon as one team is left and no bomb is on the map. A player who is
    dying at this moment loses this life, so the last player can still lose.

- **A few things stay from one level to the next**, besides the victories. The Scala code
  keeps them all (`Game.next`):
  - the map: see the hidden bombs above. What the game wrote around the map (a bomb one
    column after the last one, for example) stays too;
  - the bombs that are left when a level ends are deleted one by one, and each one still
    blasts the blocks next to it, as if it had exploded. This changes the map that the next
    level starts from;
  - the default bomb, for the start extra `choicebombtype` (see above);
  - one of the two flags that choose the sound of the shrink. It does nothing in the game,
    but it is part of the state that the oracle writes;
  - the result of a level is computed twice, and with several winners in one team each
    time draws a random number. The seed is set again before the next level, so this draw
    changes nothing.

## Reference results

- `golden/`: 36 full traces, with the scene of each frame, on 16 levels, chosen to cover
  as many shrink types, extras, special keys and bomb types as possible. Each level has a game of 4 players with random
  inputs and a game of 3 "walkers" who only start to bomb when the level shrinks. Four
  levels also have a game of 4 bots.
- `sweep.sums`: frames, winning team, final hash, hash of the level configuration, hash
  of the state before the first frame, hash of the scenes and number of stale squares, for
  five games on each of the 1188 original levels
  and of the 102 test levels: two players with random inputs (`r2`), four bots (`b4`), six
  players in three teams (`t6`), three walkers (`w3`) and five players who also use the
  rare keys (`k5`). 6449 results and one crash: the game of the test levels that stops in
  the display code.
- `golden-series/`: 12 full traces, three games of four levels. In two of them, players
  leave on the way; bots play the third one.
- `series.sums`: the same numbers as `sweep.sums`, for 300 games of six levels (4 players,
  or 6 players in three teams, with the rare keys; in two games out of three, one or two
  players leave on the way; bots play one game in five). One game in four has a level that
  starts with the choice of the bomb type, after a test level with another default bomb. 1796 results and one crash
  (the display code again, in the third level of a game).

## The image files

The oracle has no display, but it can read the image files with the code of the original
(`util.c`) and give them colours (`color.c`). A line `media KIND DIR NAME` on its standard
input makes it read one file and print one line (see `src/media.c`):

```
ppm DIR NAME WIDTH HEIGHT PIXELS RECOLOURED1 RECOLOURED2
pbm DIR NAME WIDTH HEIGHT BITS
epm DIR NAME WIDTH HEIGHT DEPTH LAYERS COLOURED1 COLOURED2
```

The last fields are hashes (FNV-1a 64 of the bytes): of the pixels as they are in the
file, then of the pixels with two fixed sets of colours, through `CchToPpm` (blocks, status
bar) and `EpmToPpm` (players). `KIND DIR NAME FAIL` means that the original cannot read
the file.

```sh
oracle/media.sh /tmp/media            # all the files of assets/image, compared with media.sums
oracle/media.sh /tmp/media --update   # write media.sums again
```

`media.sums` has 1595 lines: 270 `.ppm`, 700 `.pbm` and 625 `.epm` files. One file fails:
`block/unknown-file.pbm` is not a mask but a copy of a `.ppm` file with a comment in its
header, which the original cannot read. The Scala code of `media/` must give the same
lines (`MediaFilesSuite`).

Not checked here: how the X11 code of the original turns the pixels into the colours of
the screen. On a screen with 8 bits per channel, the pixels go to the screen as they are.

## The texts before a level

Before a level, the original shows three boxes of text: "Player Info" (what the players start
with), "Level Info" (how the level shrinks, what the bombs do) and "Extra Info" (the special
extra, and how often each extra is found). The functions that configure a level write these
lines, seven per box at most.

A job with `info=1` does not play: it prints one line for its level, with the name of the
level and the lines of the three boxes, separated by tabs (and by `|` inside a box).
`oracle/info.sh OUTDIR` does it for every level and compares the result with
`oracle/info.tsv` (1290 lines); `--update` writes this file. `LevelInfo` in `sim/` gives the
same lines, and `LevelInfoSuite` checks it for every level.

One accident of the original shows here. Its table of bomb names has no entry for the last
three bomb types (search, change of direction, snipe), and the code reads past the end of the
table. As compiled for the oracle, it finds the table of the bomb directions there: a level
with "change of direction" as its default bomb says "Bombs are going up as default". One
level of the original is like this (`anti_gravity2`), and 25 test levels. The Scala code
gives these lines only when asked (`asCompiled`), for the comparison: the client shows no
line for a bomb without a name.

The kick never gets its line ("Initial kick"): the original masks the bit of the kick away
before it looks for it.

## Limits

- A player only leaves a game between two levels, before the next level is set up. The
  server of the original can also drop a player after the level is set up; this is not
  covered.
- The inputs never use pause.
- A job stops after 30 seconds (`HANG` in the results): the original can freeze.
- All players use the default turn step of the keyboard.
