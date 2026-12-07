#!/usr/bin/env python3
"""Compares the number of tracks of the pattern recognition that superv redid for raw events (bank PATR in the
readable output of superv on the raw file) with the PATR of the same events on the REDUC1 tape (readable output of superv
on the REDUC1 sample file).

usage: check_patr_redone.py <raw .bnk> <REDUC1 .bnk> <number of raw events> <number of common events>

Passes if PATR was made for all raw events, for the common events the numbers of tracks are zero in the same events, and
their sums differ by less than a factor 1.5 (the tape banks come from the original reconstruction with its own calibration).
"""
import sys


def parse(fn):
    ev = {}
    cur = None
    lines = open(fn, errors="replace").read().splitlines()
    for i, l in enumerate(lines):
        if l.startswith("> BANK=  HEAD"):
            for j in range(i, min(i + 8, len(lines))):
                if lines[j].startswith(">    1-   6"):
                    f = lines[j].split("|")
                    cur = (int(f[5].split()[1]), int(f[6].split()[0]))  # run, event number: half-words 10, 11
                    ev[cur] = None
                    break
        elif l.startswith("> BANK=  PATR") and cur is not None:
            for j in range(i, min(i + 12, len(lines))):
                if lines[j].startswith(">    1-   3"):
                    ev[cur] = int(lines[j].split("|")[2].split()[0])  # word 2: the number of tracks
                    break
    return ev


raw = parse(sys.argv[1])
red = parse(sys.argv[2])
nraw, ncommon = int(sys.argv[3]), int(sys.argv[4])
common = sorted(set(raw) & set(red))
print("%d raw events, %d with PATR; %d common events" % (len(raw), sum(v is not None for v in raw.values()), len(common)))
ok = len(raw) == nraw and all(v is not None for v in raw.values()) and len(common) == ncommon
a = b = 0
for k in common:
    print("run %d event %d: redone %s tracks, REDUC1 tape %s" % (k[0], k[1], raw[k], red[k]))
    if raw[k] is None or red[k] is None or (raw[k] == 0) != (red[k] == 0):
        ok = False
    else:
        a += raw[k]
        b += red[k]
if b == 0 or not (b / 1.5 < a < b * 1.5):
    ok = False
print("sum of tracks: redone %d, REDUC1 tape %d" % (a, b))
print("PASS: PATR redone for the raw events" if ok else "FAIL: PATR of the raw events")
sys.exit(0 if ok else 1)
