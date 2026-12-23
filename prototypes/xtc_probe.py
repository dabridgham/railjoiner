#!/usr/bin/env python3
"""Probe: can .xtc/.xti be parsed into objects and re-emitted losslessly?

Model: a file is header lines plus objects. An object is a top-level line,
plus indented sub-lines ending at END$SEGS where the type has a body.
Round trip check is byte-exact, after re-emitting from the parsed structure.
Also reports module-relevant facts: end-points (E4) and dangling T4 refs.
"""
import collections
import pathlib
import re
import shlex
import sys

HEADER = {"VERSION", "TITLE1", "TITLE2", "MAPSCALE", "ROOMSIZE", "SCALE",
          "LAYERS", "CURRENT"}
BODY = {"TURNOUT", "STRAIGHT", "CURVE", "CORNU", "DRAW", "TURNTABLE", "JOINT",
        "BEZIER", "BZRLIN", "STRUCTURE", "NOTE", "CAR", "BLOCK", "SIGNAL",
        "SENSOR", "CONTROL", "SWITCHMOTOR"}
NEWLINE = re.compile(rb"\r\n|\n")


def parse(data):
    text = data.decode("latin-1")
    lines = text.split("\n")
    trailing = lines.pop() if lines and lines[-1] == "" else None
    objs, unknown, i = [], collections.Counter(), 0
    while i < len(lines):
        line = lines[i]
        head = line.rstrip("\r").split(" ", 1)[0]
        if head in BODY:
            body = []
            i += 1
            # Bodies may hold SUBSEGS...SUBSEND but always close on END$SEGS
            closer = "END$SIGNAL" if head == "SIGNAL" else "END$SEGS"
            while i < len(lines) and lines[i].strip() != closer:
                body.append(lines[i])
                i += 1
            end = lines[i] if i < len(lines) else None
            i += 1
            objs.append(("obj", head, line, body, end))
            continue
        if head not in HEADER and head != "END$TRACKS" and line and not line.startswith("#"):
            unknown[head] += 1
        objs.append(("raw", head, line, [], None))
        i += 1
    return objs, trailing, unknown


def emit(objs, trailing):
    out = []
    for kind, _, line, body, end in objs:
        out.append(line)
        out.extend(body)
        if end is not None:
            out.append(end)
    return ("\n".join(out) + ("\n" if trailing is not None else "")).encode("latin-1")


def analyse(objs):
    ids, refs, open_ends = set(), [], 0
    for kind, head, line, body, _ in objs:
        if kind != "obj":
            continue
        parts = line.split()
        if len(parts) > 1 and parts[1].isdigit():
            ids.add(int(parts[1]))
        for b in body:
            f = b.split()
            if f and f[0] in ("T4", "T") and len(f) > 1 and f[1].lstrip("-").isdigit():
                refs.append(int(f[1]))
            if f and f[0] in ("E4", "E"):
                open_ends += 1
    return ids, refs, open_ends


def main(root):
    files = sorted(p for p in pathlib.Path(root).iterdir()
                   if p.suffix in (".xtc", ".xti"))
    ok, bad, total = 0, [], collections.Counter()
    unknown_all = collections.Counter()
    dangling, ends, turnout_titles = 0, {}, collections.Counter()
    for p in files:
        data = p.read_bytes()
        objs, trailing, unknown = parse(data)
        unknown_all.update(unknown)
        if emit(objs, trailing) == data:
            ok += 1
        else:
            bad.append(p.name)
        ids, refs, n_open = analyse(objs)
        dangling += sum(1 for r in refs if r not in ids)
        if p.suffix == ".xtc":
            ends[p.name] = n_open
        for kind, head, line, *_ in objs:
            if kind == "obj":
                total[head] += 1
                if head == "TURNOUT":
                    m = re.search(r'"([^"\t]*)\t', line)
                    if m:
                        turnout_titles[m.group(1)] += 1
    print(f"files {len(files)}  byte-exact round trip {ok}  failed {bad}")
    print("objects", dict(total.most_common()))
    print("unknown top-level tokens", dict(unknown_all))
    print("T-refs pointing at absent ids", dangling)
    print("turnout/track manufacturers", dict(turnout_titles.most_common(8)))
    print("open ends per .xtc (sample)", dict(list(sorted(ends.items()))[:14]))


main(sys.argv[1])
