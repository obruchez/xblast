#!/usr/bin/env python3
"""Writes the test levels of oracle/levels.

The 1188 original levels do not use every rule of the game: no level uses the bombs
"row", "column" and "psycho" or five of the shrink types, and very few levels have a map
without walls around it. These levels fill the gaps. They are not made to be fun.

    testlevels.py        rewrite oracle/levels/*.xal

One level per bomb type (TestBomb...), one per special extra (TestExtra...) and one per
shrink type (TestShrink...). The other options take each of their values in turn, so every
value of every option is used by several levels.

Three things make the original crash or freeze, so these levels avoid them (see
oracle/README.md): the bomb type "snipe", a bomb "row" or "column" that no player dropped,
and the extra "speed2" when new extras appear each time a player takes one.
"""
import os

HERE = os.path.dirname(os.path.abspath(__file__))
OUT = os.path.join(HERE, "levels")

# The names of the tables of the original (bomb.c, func.c, player.c, shrink.c, map.c).
BOMBS = ["blastnow", "changedirectionathalf", "close", "column", "comb", "construction",
         "destruction", "diagional", "distance", "farpyro2", "firecracker", "firecracker2",
         "fungus", "grenade", "lucky", "mine", "napalm", "normal", "nuclear", "parallel",
         "parasol", "protectbombs", "psycho", "pyro", "pyro2", "random", "renovation",
         "ringofire", "row", "scissor", "scissor2", "search", "short", "threebombs",
         "trianglebombs"]
# bombs that need the player who dropped them
OWNED = ["row", "column"]
# bombs that make new bombs of the default type, which no player drops
SPREAD_DEFAULT = ["threebombs", "lucky"]
EXTRAS = ["air", "bfarter", "choicebombtype", "cloak", "daleif", "electrify", "evilgrail",
          "farter", "frogger", "ghost", "holyGrail", "igniteAll", "invincible", "jump",
          "junkie", "kick", "life", "longStunned", "mayhem", "morph", "multiple", "phantom",
          "poison", "rc", "revive", "slow", "snipe", "specialBomb", "speed", "speed2", "steal",
          "stop", "stunOthers", "sucker", "swapcolor", "swapposition", "teleport", "through",
          "void"]
KEYS = ["air", "bfarter", "choicebombtype", "cloak", "electrify", "farter", "frogger", "jump",
        "morph", "rc", "snipe", "specialBomb", "stop", "sucker", "teleport", "through", "void"]
CLICKS = ["anticlockwise", "clockwise", "contact", "initial", "none", "randomdir", "rebound",
          "snooker", "split", "thru"]
DIRECTIONS = ["stop", "down", "left", "right", "up"]
FUSES = ["normal", "long", "short"]
HAUNTS = ["none", "none", "fast", "slow"]
FLAGS = ["none", "airpump", "bfarter", "choicebombtype", "cloak", "daleif", "electrify",
         "farter", "frogger", "jump", "kick", "morph", "phantom", "rc", "revive", "snipe",
         "stop", "sucker", "teleport", "through"]
VIRUSES = ["healthy", "healthy", "bomb", "empty", "invisible", "malfunction", "mini",
           "reverse", "reverse2", "run", "slow", "teleport"]
SHRINKS = ["void", "circle", "compound", "compound2F", "compoundExtra", "compoundF",
           "compoundSolid", "constrictWave", "diag", "down", "downF", "earlySpiral",
           "horizontal", "istyCompound2F", "istySpiral", "lazyCompoundF", "move",
           "outwardExtra", "outwardSpiral", "quad", "savageCompound", "speedSpiral", "spiral",
           "spiral23", "spiral3", "spiral5", "spiralLego", "spiralPlus"]
DISTRIBUTIONS = ["none", "single", "all", "special", "get", "double"]

GRAPHICS = """block00=chess_floor		#000000 #000000 #000000
block01=chess_floor		#000000 #000000 #000000
block02=chess_sphere		#FF0000 #FF4500 #2E8B57
block03=chess_sphere		#008000 #FF4500 #2E8B57
block04=chess_sphere		#0000FF #000000 #FFD700
block05=chess_sphere_O		#0000FF #000000 #FFD700
block06=bomb
block07=range
block08=trap
block09=bomb
block10=chess_sphere		#FFFF00 #000000 #FFD700
"""

W, H = 15, 13


class Rand:
    """A small generator of our own: the levels must not depend on the version of Python."""

    def __init__(self, seed):
        self.state = seed & 0xFFFFFFFF or 1

    def below(self, n):
        self.state ^= (self.state << 13) & 0xFFFFFFFF
        self.state ^= self.state >> 17
        self.state ^= (self.state << 5) & 0xFFFFFFFF
        return self.state % n


def make_map(kind, rand):
    """kind 0: walls around and pillars; 1: nothing around, players can leave the map;
    2: like 0 with holes, rising blocks and a few squares of each other tile."""
    starts = [(1, 1), (13, 11), (13, 1), (1, 11), (7, 1), (7, 11)]
    free = set()
    for (x, y) in starts:
        for (dx, dy) in [(0, 0), (1, 0), (-1, 0), (0, 1), (0, -1)]:
            free.add((x + dx, y + dy))
    rows = []
    for y in range(H):
        row = ""
        for x in range(W):
            edge = x == 0 or y == 0 or x == W - 1 or y == H - 1
            roll = rand.below(100)
            if (x, y) in free and not (edge and kind != 1):
                tile = "_"
            elif edge and kind != 1:
                tile = "B"
            elif kind != 1 and x % 2 == 0 and y % 2 == 0:
                tile = "B"
            elif roll < 45:
                tile = "_"
            elif roll < 75:
                tile = "X"
            elif roll < 81:
                tile = "q"
            elif roll < 85:
                tile = "b"
            elif roll < 89:
                tile = "r"
            elif roll < 92:
                tile = "s"
            elif roll < 95:
                tile = "e"
            elif kind == 2:
                tile = "vRVB"[roll - 95] if roll < 99 else "_"
            else:
                tile = "_"
            row += tile
        rows.append(row)
    return starts, rows


def scramble(name, time, rand):
    n = 2 + rand.below(4)
    lines = [f"[{name}]", f"time={time}", f"numBlocks={n}"]
    for i in range(n):
        lines.append(f"pos{i:03d}={1 + rand.below(13)} {1 + rand.below(11)}")
    return "\n".join(lines) + "\n\n"


def level(index, name, bomb, extra, shrink):
    rand = Rand(index * 7919 + 17)
    key = extra if extra in KEYS and index % 3 != 2 else KEYS[index % len(KEYS)]
    if extra == "specialBomb" or bomb is not None:
        key = "specialBomb" if index % 4 != 3 else key
    default = bomb if bomb is not None else BOMBS[(index * 5 + 3) % len(BOMBS)]
    special = BOMBS[(index * 7 + 1) % len(BOMBS)]
    hidden = BOMBS[(index * 11 + 2) % len(BOMBS)]
    clicks = [CLICKS[index % len(CLICKS)], CLICKS[(index * 3 + 1) % len(CLICKS)],
              CLICKS[(index * 7 + 2) % len(CLICKS)]]
    if hidden in OWNED:
        hidden = "normal"
    if default in OWNED:
        if special in SPREAD_DEFAULT:
            special = "napalm"
        if hidden in SPREAD_DEFAULT:
            hidden = "grenade"
        clicks = ["rebound" if c == "split" else c for c in clicks]
    starts, rows = make_map(index % 3, rand)
    flags = FLAGS[index % len(FLAGS)]
    if index % 2 == 0 and flags != "kick":
        flags = "kick " + flags
    revive = FLAGS[(index * 3 + 1) % len(FLAGS)]
    text = "; XBlast TNT test level, written by oracle/testlevels.py\n\n"
    text += f"[info]\nname={name}\nauthor=oracle/testlevels.py\nhint=A level to test the rules\n"
    text += "gameMode=R23456STDL\n\n"
    text += f"[shrink]\ntype={shrink}\n\n"
    if index % 4 == 1:
        text += scramble("scrambleDraw", "0.2", rand)
    if index % 4 in (1, 2):
        text += scramble("scrambleDel", "0.4", rand)
    text += f"[func]\nextra={extra}\nkey={key}\n\n"
    text += "[player]\n"
    text += f"bombs={[1, 2, 3, 5, 8][index % 5]}\nrange={[1, 2, 3, 4, 6, 9][index % 6]}\n"
    for i, (x, y) in enumerate(starts):
        text += f"pos{i + 1}={x} {y}\n"
    text += f"initExtra={flags}\nreviveExtra={revive}\n"
    text += f"initVirus={VIRUSES[index % len(VIRUSES)]}\n"
    text += f"reviveVirus={VIRUSES[(index * 5 + 2) % len(VIRUSES)]}\n"
    text += f"specialBombs={[30, 12, 255, 3][index % 4]}\n\n"
    text += f"[bombs]\ndefault={default}\nspecial={special}\nhidden={hidden}\n"
    text += f"bombClick={clicks[0]}\nwallClick={clicks[1]}\nplayerClick={clicks[2]}\n"
    text += f"direction={DIRECTIONS[index % len(DIRECTIONS)]}\n"
    text += f"fuseTime={FUSES[index % len(FUSES)]}\n"
    text += f"haunt={HAUNTS[index % len(HAUNTS)]}\n"
    if index % 6 == 4:
        text += f"nastyGentle={1 + index % 3}\nnastyRange={1 + index % 2}\n"
        if index % 12 == 4:
            text += "nastyCeil=1\n"
    text += "\n[graphics]\n" + GRAPHICS + "\n[map]\n"
    distribution = DISTRIBUTIONS[index % len(DISTRIBUTIONS)]
    if extra == "speed2" and distribution in ("get", "double"):
        distribution = "all"
    text += f"extraDistribution={distribution}\n"
    text += "probBomb=10\nprobRange=10\nprobVirus=10\nprobSpecial=24\nprobHidden=6\n"
    if index % 5 == 3:
        text += f"slowMotionBurst={2 + index % 3}\n"
    for y, row in enumerate(rows):
        text += f"row{y:02d}={row}\n"
    return text


def main():
    os.makedirs(OUT, exist_ok=True)
    for f in os.listdir(OUT):
        if f.endswith(".xal"):
            os.remove(os.path.join(OUT, f))
    index = 0
    names = []
    for bomb in BOMBS:
        names.append((f"TestBomb{bomb.capitalize()}", bomb, EXTRAS[index % len(EXTRAS)],
                      SHRINKS[index % len(SHRINKS)]))
        index += 1
    for extra in EXTRAS:
        names.append((f"TestExtra{extra[0].upper()}{extra[1:]}", None, extra,
                      SHRINKS[index % len(SHRINKS)]))
        index += 1
    for shrink in SHRINKS:
        names.append((f"TestShrink{shrink[0].upper()}{shrink[1:]}", None,
                      EXTRAS[(index * 5) % len(EXTRAS)], shrink))
        index += 1
    for i, (name, bomb, extra, shrink) in enumerate(names):
        with open(os.path.join(OUT, name + ".xal"), "w", encoding="latin-1") as out:
            out.write(level(i, name, bomb, extra, shrink))
    print(f"{len(names)} levels written to {OUT}")


if __name__ == "__main__":
    main()
