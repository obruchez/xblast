#!/usr/bin/env python3
"""Writes job lists for the oracle (one job per line, see oracle_main.c).

    jobs.py sweep [--full]     every level, five games each (see sweep below)
    jobs.py golden             the small set of full traces kept in the repository

The seeds derive from the name of the level, so a list never changes by itself.
"""
import os
import sys
import zlib

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
# the 1188 original levels, and the test levels of testlevels.py
LEVELS = [os.path.join(REPO, "assets", "levels"), os.path.join(REPO, "oracle", "levels")]

# Levels of the golden set (see oracle/README.md).
GOLDEN = [
    "TheAllSeeingBombs", "woiii", "aqua", "Dexpot17", "ClosetPsycho", "liferace",
    "FallingDown", "Morphissimo", "LaBiblio3", "VousAvezDitFromage", "AntiGravity3",
    "ChristineSCages", "Fartmania", "GHB", "MindGames", "Blitz",
]


def levels():
    return sorted(f[:-4] for d in LEVELS for f in os.listdir(d) if f.endswith(".xal"))


def seed(name, salt):
    return zlib.crc32(f"{name}/{salt}".encode()) & 0x7FFFFFFF or 1


def sweep(full):
    for name in levels():
        common = f"level={name} full={1 if full else 0}"
        # short games: the start of a level, extras, first bombs
        print(f"out=/out/{name}.r2.trace {common} seed={seed(name, 'r2')} players=2 lives=1 "
              f"input=random inputseed={seed(name, 'r2i')}")
        # the bots of the original: games that look like real ones
        print(f"out=/out/{name}.b4.trace {common} seed={seed(name, 'b4')} players=4 lives=2 "
              f"input=bots inputseed={seed(name, 'b4i')}")
        # teams, random start positions, few bombs
        print(f"out=/out/{name}.t6.trace {common} seed={seed(name, 't6')} players=6 lives=3 "
              f"teams=112233 randompos=1 input=random inputseed={seed(name, 't6i')} "
              f"bombpct=1 specialpct=2")
        # walkers that only start to bomb when the level shrinks: the end of a level
        print(f"out=/out/{name}.w3.trace {common} seed={seed(name, 'w3')} players=3 lives=3 "
              f"input=random inputseed={seed(name, 'w3i')} bombpct=3 quiet=1500")
        # five players, and the keys that are seldom used: suicide, abort, laola, loser
        print(f"out=/out/{name}.k5.trace {common} seed={seed(name, 'k5')} players=5 lives=2 "
              f"input=random inputseed={seed(name, 'k5i')} bombpct=4 specialpct=6 rare=15")


def golden():
    for name in GOLDEN:
        print(f"out=/out/{name}.r4.trace level={name} full=1 seed={seed(name, 'g4')} players=4 "
              f"lives=2 input=random inputseed={seed(name, 'g4i')} bombpct=3")
        print(f"out=/out/{name}.w3.trace level={name} full=1 seed={seed(name, 'g3')} players=3 "
              f"lives=3 input=random inputseed={seed(name, 'g3i')} bombpct=3 quiet=1500")


if __name__ == "__main__":
    if len(sys.argv) >= 2 and sys.argv[1] == "sweep":
        sweep("--full" in sys.argv)
    elif len(sys.argv) == 2 and sys.argv[1] == "golden":
        golden()
    else:
        print(__doc__)
        sys.exit(2)
