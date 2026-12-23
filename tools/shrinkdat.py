#!/usr/bin/env python3
"""Writes ShrinkData.scala from shrinkdat.h of the original (the shrink patterns).

    python3 tools/shrinkdat.py

The tables are long: they are stored as text, in pieces, and read once at start.
"""
import os
import re

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
SOURCE = os.path.join(REPO, "reference", "xblast-2.10.4", "shrinkdat.h")
TARGET = os.path.join(REPO, "sim", "src", "main", "scala", "org", "bruchez", "olivier", "xblast",
                      "sim", "ShrinkData.scala")

# names of the map tiles used by the styles (map.h)
TILES = {"BTBackground": -1, "BTFree": 0, "BTBlock": 2, "BTBlockRise": 3, "BTExtra": 4,
         "BTVoid": 10}

PIECE = 4000  # characters per string literal


def numbers(body):
    body = re.sub(r"\bBT\w+", lambda m: str(TILES[m.group(0)]), body)
    return [int(v) for v in re.findall(r"-?\d+", body)]


def scala_name(name):
    parts = name.split("_")
    return parts[0] + "".join(p.capitalize() for p in parts[1:])


def pieces(values):
    text = " ".join(str(v) for v in values)
    out = []
    while len(text) > PIECE:
        cut = text.rfind(" ", 0, PIECE)
        out.append(text[:cut])
        text = text[cut + 1:]
    out.append(text)
    return out


def main():
    with open(SOURCE, encoding="latin-1") as f:
        text = f.read()
    text = re.sub(r"/\*.*?\*/", "", text, flags=re.S)
    lines = [
        "// Written by tools/shrinkdat.py from reference/xblast-2.10.4/shrinkdat.h. Do not edit.",
        "//",
        "// XBlast, (C) by Oliver Vogel and the XBlast TNT team. GPL-2.0-or-later.",
        "package org.bruchez.olivier.xblast.sim",
        "",
        "/** The shrink patterns of the original: where and when the level closes. */",
        "private[sim] object ShrinkData:",
        "",
        "  private def ints(pieces: String*): Array[Int] =",
        "    pieces.mkString(\" \").split(' ').map(_.toInt)",
        "",
    ]
    summary = []
    for kind, name, body in re.findall(
            r"static\s+(shri_data|shri_xoff_data|shri_style2)\s+(\w+)\[\]\s*=\s*\{(.*?)\};", text,
            flags=re.S):
        values = numbers(body)
        if kind == "shri_data":
            assert len(values) % 4 == 0, name
            assert values[-4:] == [-1, -1, -1, -1], name
            values = values[:-4]
            assert all(values[i] != -1 for i in range(0, len(values), 4)), name
            doc = "x, y, offset, level"
        elif kind == "shri_xoff_data":
            doc = "time offset of each level"
        else:
            assert name.endswith("_xx"), name
            name = name[:-3]
            assert len(values) % 3 == 0, name
            doc = "time offset, level offset, tile"
        summary.append(f"{name}:{len(values)}")
        lines.append(f"  /** {doc} */")
        lines.append(f"  val {scala_name(name)}: Array[Int] = ints(")
        for piece in pieces(values):
            lines.append(f"    \"{piece}\",")
        lines.append("  )")
        lines.append("")
    # the style structs only repeat the length of their table
    for name, count in re.findall(r"static\s+shri_style\s+(\w+)\s*=\s*\{\s*(\d+)\s*,", text):
        entry = next(s for s in summary if s.startswith(name + ":"))
        assert int(entry.split(":")[1]) == 3 * int(count), name
    with open(TARGET, "w", encoding="utf-8") as f:
        f.write("\n".join(lines).rstrip("\n") + "\n")
    print(" ".join(summary))


if __name__ == "__main__":
    main()
