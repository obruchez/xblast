# The oracle

The oracle is the original XBlast TNT 2.10.4, compiled without display, sound or network.
It plays levels from a list of jobs and writes the state of the game after every frame.
The Scala simulation must produce the same states: this is how we check that the port
plays exactly like the original.

## What is compiled

- The game logic is the C code of `reference/xblast-2.10.4`, **not modified**.
- `src/null_gui.c` implements the three interfaces of the original to the machine
  (`gui.h`, `snd.h`, `socket.h`) with functions that do nothing.
- `src/oracle_main.c` replaces `xblast.c` (menus, event loop). It plays one level per job.
- `src/w_random.c`, `w_map.c`, `w_shrink.c` and `w_bomb.c` each include the original file
  of the same name and add one function that reads its `static` variables.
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
oracle/sweep.sh /tmp/sweep                                  # 4752 games, compared with sweep.sums
python3 oracle/trace.py info oracle/golden/Blitz.r4.trace.gz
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
| `maxframes` | 2888 | stop earlier |
| `full` | 0 | 1: write the whole state of every frame, 0: only its hash |

Each job runs in its own process (`fork`), so a job never depends on the jobs before it.

## Trace file

All numbers are little-endian.

```
"XBORACL1"                      8 bytes
header length                   u32
header                          text, one key=value per line
records                         until the end of the file
```

The header repeats the job and gives the `schema` of the state: a list of `name@offset`.

| Record | Content |
|---|---|
| `S` | u32 0, state: before the first frame |
| `F` | u32 gameTime, u8 number of players, one action byte per player, state |
| `E` | u32 gameTime, i32 winning team, state: after `LevelResult` |

A state is: u64 hash, u32 number of values, then the values (i32) if `full=1`.

- The action byte is the one of the network protocol of the original (`PlayerActionToByte`).
- The hash is FNV-1a, 64 bits, over the values as 4 bytes each, low byte first.
- The winning team is 255 when nobody won (draw or out of time).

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

Not in the state:

- sprites, status bar, messages, sounds: display only;
- `kexplMaze` in `map.c`: written but never read;
- the level configuration (function pointers, start positions, probabilities): it does
  not change during a level. Its effects are visible in the state;
- the memory of the bots.

## What we learned

- **The random generator uses doubles** (Marsaglia and Zaman). All its values are multiples
  of 2^-24, so the same operations give the same bits in C, on the JVM and in JavaScript.
- **The bots are not part of the simulation.** They call `rand()` of the C library and keep
  their own memory. A trace records the actions they chose, and this is enough to replay it.
- **The bots of the original can crash**: `TryItAndSee` with four bots stops with a
  segmentation fault in `calc_laby_perf` (`bot.c`). The game logic itself never crashed
  in the 4752 games of the sweep.
- No level refused a game with 2, 3, 4 or 6 players (the numbers used by the sweep).

## Reference results

- `golden/`: 32 full traces on 16 levels, chosen to cover as many shrink types, extras,
  special keys and bomb types as possible. Each level has a game of 4 players with random
  inputs and a game of 3 "walkers" who only start to bomb when the level shrinks.
- `sweep.sums`: frames, winning team and final hash of four games on each of the 1188
  levels (4751 results and the crash above). Three runs gave the same file.

## Limits

- One level per job: what stays from one level to the next (victories, players out of the
  game) is not covered.
- The inputs never use pause, abort, suicide, laola or loser.
- All players use the default turn step of the keyboard.
