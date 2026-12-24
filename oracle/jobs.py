#!/usr/bin/env python3
"""Writes job lists for the oracle (one job per line, see oracle_main.c).

    jobs.py sweep [--full]     every level, five games each (see sweep below)
    jobs.py golden             the small set of full traces kept in the repository
    jobs.py series             games of six levels played one after the other
    jobs.py golden-series      three such games of four levels, full traces
    jobs.py sums JOBS OUTPUT   one line per level of a list of series and what the oracle said
    jobs.py media              one line per image file (see media.c)
    jobs.py info               one line per level: the texts shown before the level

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


# levels with initExtra=choicebombtype, and test levels with every default bomb
CHOICE_LEVELS = [
    "ChooseYourWeapons", "DoomedToBomb", "LaBiblio3", "NothingShortOfWarfare", "SplitDecision",
    "StarHazzard", "TestExtraFrogger", "TestExtraSpeed", "TestShrinkDown",
]
# the levels that recommend a number of lives
REC_LEVELS = [
    "DeepForest2GraalQuest", "DigDugNostalgy", "ICanSmellThatFromHere", "JAiFroidAuxPieds",
    "TallPoppy", "tall_poppy",
]
BOMB_LEVELS = [
    "TestBombBlastnow", "TestBombClose", "TestBombConstruction", "TestBombDestruction",
    "TestBombFirecracker", "TestBombFungus", "TestBombGrenade", "TestBombNapalm",
    "TestBombPyro", "TestBombRandom", "TestBombRenovation", "TestBombShort", "TestBombThreebombs",
    "TestBombTrianglebombs", "TestBombSearch", "TestBombDiagional", "TestBombNuclear",
]


def job(text):
    """One job. Each one also writes what the screen shows after each frame."""
    print(text + " scene=1")


# Other games than the usual ones, for a longer comparison: XBLAST_SALT=anything.
SALT = os.environ.get("XBLAST_SALT", "")


def seed(name, salt):
    return zlib.crc32(f"{name}/{salt}{SALT}".encode()) & 0x7FFFFFFF or 1


def sweep(full):
    for name in levels():
        common = f"level={name} full={1 if full else 0}"
        # short games: the start of a level, extras, first bombs
        job(f"out=/out/{name}.r2.trace {common} seed={seed(name, 'r2')} players=2 lives=1 "
              f"input=random inputseed={seed(name, 'r2i')}")
        # the bots of the original: games that look like real ones
        job(f"out=/out/{name}.b4.trace {common} seed={seed(name, 'b4')} players=4 lives=2 "
              f"input=bots inputseed={seed(name, 'b4i')}")
        # teams, random start positions, few bombs
        job(f"out=/out/{name}.t6.trace {common} seed={seed(name, 't6')} players=6 lives=3 "
              f"teams=112233 randompos=1 input=random inputseed={seed(name, 't6i')} "
              f"bombpct=1 specialpct=2")
        # walkers that only start to bomb when the level shrinks: the end of a level
        job(f"out=/out/{name}.w3.trace {common} seed={seed(name, 'w3')} players=3 lives=3 "
              f"input=random inputseed={seed(name, 'w3i')} bombpct=3 quiet=1500")
        # five players, and the keys that are seldom used: suicide, abort, laola, loser
        job(f"out=/out/{name}.k5.trace {common} seed={seed(name, 'k5')} players=5 lives=2 "
              f"input=random inputseed={seed(name, 'k5i')} bombpct=4 specialpct=6 rare=15")


def series(count, levels_per_series, full, prefix):
    """Games of several levels: what stays from one level to the next."""
    names = levels()
    for i in range(count):
        name = f"{prefix}{i:03d}"
        picked = [names[seed(name, k) % len(names)] for k in range(levels_per_series)]
        if i % 4 == 3 and levels_per_series > 2:
            # a level where the players start with the choice of their bomb type, after a
            # level with another default bomb: the choice starts from the bomb of the level
            # played before
            picked[1] = BOMB_LEVELS[(i // 4) % len(BOMB_LEVELS)]
            picked[2] = CHOICE_LEVELS[(i // 4) % len(CHOICE_LEVELS)]
        reclives = ""
        if i % 4 == 1 and levels_per_series > 2:
            # the lives that the level recommends
            picked[(i // 4) % 3] = REC_LEVELS[(i // 4) % len(REC_LEVELS)]
            reclives = " reclives=1"
        # half of the games in teams; in two games out of three, players leave on the way
        players = "players=6 teams=112233 randompos=1" if i % 2 else "players=4"
        drop = ["", " drop=2:1", " drop=1:0,3:2"][i % 3]
        # one game in five is played by the bots of the original
        keys = "input=bots" if i % 5 == 2 else "input=random"
        job(f"out=/out/{name}.trace level={picked[0]} then={','.join(picked[1:])} "
              f"full={1 if full else 0} seed={seed(name, 's')} {players} lives=2 {keys} "
              f"inputseed={seed(name, 'si')} bombpct=4 specialpct=6 rare=10{drop}{reclives}")


def sums(jobs_path, output_path):
    """NAME LEVEL FRAMES LASTTEAM HASH CONFIG START SCENE STALE for each level of each series."""
    with open(output_path) as f:
        lines = [l.split() for l in f if l.split() and l.split()[0] in
                 ("OK", "CRASH", "HANG", "SKIP", "ERR")]
    at = 0
    with open(jobs_path) as f:
        for job in f:
            fields = dict(item.split("=", 1) for item in job.split())
            name = os.path.basename(fields["out"])[:-len(".trace")]
            count = 1 + len(fields["then"].split(","))
            for k in range(count):
                if at >= len(lines):
                    break
                line = lines[at]
                at += 1
                label = name if k == 0 else f"{name}+{k}"
                if line[0] != "OK":
                    # the game stops here
                    print(label, line[0])
                    break
                values = dict(item.split("=", 1) for item in line[1:] if "=" in item)
                print(label, values["level"], values["frames"], values["lastTeam"],
                      values["hash"], values["config"], values["start"], values["scene"],
                      values["stale"])


def golden():
    for name in GOLDEN:
        job(f"out=/out/{name}.r4.trace level={name} full=1 seed={seed(name, 'g4')} players=4 "
              f"lives=2 input=random inputseed={seed(name, 'g4i')} bombpct=3")
        job(f"out=/out/{name}.w3.trace level={name} full=1 seed={seed(name, 'g3')} players=3 "
              f"lives=3 input=random inputseed={seed(name, 'g3i')} bombpct=3 quiet=1500")
    # four games played by the bots of the original
    for name in GOLDEN[:4]:
        job(f"out=/out/{name}.b4.trace level={name} full=1 seed={seed(name, 'gb')} players=4 "
              f"lives=2 input=bots inputseed={seed(name, 'gbi')}")


def media():
    """One line per image file of assets/image."""
    root = os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "assets", "image")
    for directory in sorted(os.listdir(root)):
        for name in sorted(os.listdir(os.path.join(root, directory))):
            stem, ext = os.path.splitext(name)
            if ext in (".ppm", ".pbm", ".epm"):
                print(f"media {ext[1:]} image/{directory} {stem}")


def info():
    """One line per level: the texts that the original shows before the level."""
    for name in levels():
        print(f"out=/out/unused level={name} seed=1 players=2 lives=1 info=1")


if __name__ == "__main__":
    if len(sys.argv) >= 2 and sys.argv[1] == "sweep":
        sweep("--full" in sys.argv)
    elif len(sys.argv) == 2 and sys.argv[1] == "golden":
        golden()
    elif len(sys.argv) == 2 and sys.argv[1] == "series":
        series(300, 6, False, "Series")
    elif len(sys.argv) == 2 and sys.argv[1] == "golden-series":
        series(3, 4, True, "Golden")
    elif len(sys.argv) == 2 and sys.argv[1] == "media":
        media()
    elif len(sys.argv) == 2 and sys.argv[1] == "info":
        info()
    elif len(sys.argv) == 4 and sys.argv[1] == "sums":
        sums(sys.argv[2], sys.argv[3])
    else:
        print(__doc__)
        sys.exit(2)
