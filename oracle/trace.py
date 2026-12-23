#!/usr/bin/env python3
"""Reads the trace files written by the oracle (format: oracle/README.md), gzipped or not.

    trace.py info FILE              header and summary
    trace.py config FILE            configuration of the level, field by field
    trace.py frames FILE [FIELD]    one line per frame (optionally the values of FIELD)
    trace.py diff FILE1 FILE2       first frame and first fields that differ
"""
import gzip
import struct
import sys


class Trace:
    def __init__(self, path):
        with (gzip.open if path.endswith(".gz") else open)(path, "rb") as f:
            data = f.read()
        if data[:8] != b"XBORACL1":
            raise ValueError(f"{path}: not an oracle trace")
        (hlen,) = struct.unpack_from("<I", data, 8)
        text = data[12:12 + hlen].decode("latin-1")
        self.header = dict(line.split("=", 1) for line in text.splitlines() if "=" in line)
        self.full = self.header.get("full") == "1"
        self.schema = []
        for item in self.header.get("schema", "").split(","):
            if "@" in item:
                name, off = item.rsplit("@", 1)
                self.schema.append((name, int(off)))
        self.config_schema = []
        for item in self.header.get("configschema", "").split(","):
            if "@" in item:
                name, off = item.rsplit("@", 1)
                self.config_schema.append((name, int(off)))
        self.config = None
        self.records = []
        # what the screen shows after each frame, if the job had scene=1: time -> (hash, values)
        self.scenes = {}
        pos = 12 + hlen
        while pos < len(data):
            kind = chr(data[pos]); pos += 1
            (time,) = struct.unpack_from("<I", data, pos); pos += 4
            actions = b""
            last_team = None
            if kind == "F":
                n = data[pos]; pos += 1
                actions = data[pos:pos + n]; pos += n
            elif kind in ("E", "R"):
                (last_team,) = struct.unpack_from("<i", data, pos); pos += 4
            h, count = struct.unpack_from("<QI", data, pos); pos += 12
            values = None
            if self.full or kind == "C":
                values = struct.unpack_from(f"<{count}i", data, pos); pos += 4 * count
            if kind == "C":
                self.config = (h, values)
            elif kind == "D":
                self.scenes[time] = (h, values)
            else:
                self.records.append((kind, time, actions, last_team, h, count, values))

    def field(self, values, name):
        """Values of one field of the schema (the last field runs to the end)."""
        for i, (n, off) in enumerate(self.schema):
            if n == name:
                end = self.schema[i + 1][1] if i + 1 < len(self.schema) else len(values)
                return values[off:end]
        raise KeyError(name)

    def field_at(self, index):
        name = "?"
        for n, off in self.schema:
            if off <= index:
                name, base = n, off
        return f"{name}[{index - base}]"


def config(path):
    t = Trace(path)
    if t.config is None:
        print("no configuration record")
        return
    h, values = t.config
    print(f"hash={h:016x}")
    for i, (name, off) in enumerate(t.config_schema):
        end = t.config_schema[i + 1][1] if i + 1 < len(t.config_schema) else len(values)
        print(f"{name} = " + " ".join(str(v) for v in values[off:end]))


def info(path):
    t = Trace(path)
    for k, v in t.header.items():
        if k not in ("schema", "configschema"):
            print(f"{k}={v}")
    print("fields=" + " ".join(f"{n}@{o}" for n, o in t.schema))
    frames = [r for r in t.records if r[0] == "F"]
    end = [r for r in t.records if r[0] == "E"]
    print(f"frames={len(frames)}")
    if end:
        print(f"lastTeam={end[0][3]} finalHash={end[0][4]:016x}")


def frames(path, name=None):
    t = Trace(path)
    for kind, time, actions, last_team, h, count, values in t.records:
        line = f"{kind} {time:5d} {actions.hex():12s} {h:016x} {count:5d}"
        if name and values is not None:
            line += " " + " ".join(str(v) for v in t.field(values, name))
        print(line)


SPRITE_TYPES = {1: "player", 2: "bomb", 3: "text", 4: "icon"}


def scene(path, time):
    """Prints what the screen shows after one frame (trace with scene=1 and full=1)."""
    t = Trace(path)
    if time not in t.scenes or t.scenes[time][1] is None:
        print("no scene with values for this frame")
        return 1
    v = list(t.scenes[time][1])
    pos = 0

    def take(n):
        nonlocal pos
        part = v[pos:pos + n]
        pos += n
        return part

    print("map (block, or e + explosion):")
    for y in range(13):
        row = take(15)
        print("  " + " ".join(f"e{b - 256:<2d}" if b >= 256 else f"{b:<3d}" for b in row))
    print("status bar:")
    for y in range(2):
        print("  " + " ".join(f"{b:2d}" for b in take(20)))
    print("time leds: " + "".join(str(b) if b >= 0 else "-" for b in take(60)))
    for _ in range(take(1)[0]):
        x, y, w, h, flags, n = take(6)
        text = bytes(take(n)).decode("latin-1")
        print(f"text box x={x} y={y} w={w} h={h} flags={flags:#x}: {text!r}")
    for _ in range(take(1)[0]):
        kind, mode, x, y, ysort, anime = take(6)
        line = f"sprite {SPRITE_TYPES.get(kind, kind)} mode={mode} x={x} y={y} ysort={ysort} anime={anime}"
        if kind in (1, 2):
            line += f" index={take(1)[0]}"
        elif kind == 3:
            w, h, n = take(3)
            line += f" w={w} h={h} text={bytes(take(max(n, 0))).decode('latin-1')!r}"
        print(line)
    for _ in range(take(1)[0]):
        kind, sound, position = take(3)
        print(f"sound {'play' if kind else 'stop'} id={sound} position={position}")
    if pos != len(v):
        print(f"{len(v) - pos} values left")
    return 0


def diff(path1, path2):
    a, b = Trace(path1), Trace(path2)
    for ra, rb in zip(a.records, b.records):
        if ra[:5] != rb[:5]:
            print(f"first difference at record {ra[0]} time {ra[1]} / {rb[0]} time {rb[1]}")
            if ra[2] != rb[2]:
                print(f"  actions {ra[2].hex()} / {rb[2].hex()}")
            if ra[6] is not None and rb[6] is not None:
                shown = 0
                for i, (va, vb) in enumerate(zip(ra[6], rb[6])):
                    if va != vb:
                        print(f"  {a.field_at(i)}: {va} / {vb}")
                        shown += 1
                        if shown >= 20:
                            break
                if len(ra[6]) != len(rb[6]):
                    print(f"  state length {len(ra[6])} / {len(rb[6])}")
            return 1
    if len(a.records) != len(b.records):
        print(f"same start, but {len(a.records)} / {len(b.records)} records")
        return 1
    print("identical")
    return 0


if __name__ == "__main__":
    if len(sys.argv) >= 3 and sys.argv[1] == "info":
        info(sys.argv[2])
    elif len(sys.argv) == 3 and sys.argv[1] == "config":
        config(sys.argv[2])
    elif len(sys.argv) >= 3 and sys.argv[1] == "frames":
        frames(sys.argv[2], sys.argv[3] if len(sys.argv) > 3 else None)
    elif len(sys.argv) == 4 and sys.argv[1] == "scene":
        sys.exit(scene(sys.argv[2], int(sys.argv[3])))
    elif len(sys.argv) == 4 and sys.argv[1] == "diff":
        sys.exit(diff(sys.argv[2], sys.argv[3]))
    else:
        print(__doc__)
        sys.exit(2)
