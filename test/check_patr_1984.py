#!/usr/bin/env python3
"""Compares the pattern recognition that superv redid for the events of a reduced tape (control cards REPATR ON and
CALDATE, the calibration as of the date of the original reduction) with the original one of the tape (PATR bank 9),
hit by hit.

usage: check_patr_1984.py <jhtldump> <tape BOS> <redone BOS> <min. identical events %> <min. identical tracks %>

jhtldump writes the track labels of each hit (bank JHTL). An event is identical if the hits are grouped into the same
tracks (the track numbers may differ); a tape track is identical if a redone track has exactly its hits. With the
calibration of the date of the reduction the present code reproduces the tape in about 92 % of the events (97 % of the
tracks) of the sample; with the present calibration in about 67 % (83 %).
"""
import collections
import subprocess
import sys


def load(exe, bos, mode):
    out = bos + "." + mode + ".jhtl"
    subprocess.run([exe, bos, out, mode], check=True, stdout=subprocess.DEVNULL)
    ntr, bank, part = {}, {}, {}
    for line in open(out):
        p = line.split()
        key = (int(p[1]), int(p[2]))
        if p[0] == "EVT":
            ntr[key], bank[key] = int(p[3]), int(p[4])
        elif p[0] == "HIT":
            lab = list(map(int, p[4:]))
            tracks = collections.defaultdict(set)
            for i in range(len(lab) // 2):
                for t in {lab[2 * i], lab[2 * i + 1]} - {0}:
                    tracks[t].add(i)
            part[key] = frozenset(frozenset(h) for h in tracks.values())
    return ntr, bank, part


exe, tape_bos, redo_bos = sys.argv[1:4]
min_ev, min_tr = float(sys.argv[4]), float(sys.argv[5])
tn, tb, tp = load(exe, tape_bos, "tape")
rn, rb, rp = load(exe, redo_bos, "redo")
keys = sorted(k for k in tn if tb[k] == 9 and k in rn)
same_ev = sum(tp.get(k, frozenset()) == rp.get(k, frozenset()) for k in keys)
ntape = sum(len(tp.get(k, ())) for k in keys)
same_tr = sum(len(tp.get(k, frozenset()) & rp.get(k, frozenset())) for k in keys)
sum_t, sum_r = sum(tn[k] for k in keys), sum(rn[k] for k in keys)
same_n = sum(tn[k] == rn[k] for k in keys)
f_ev = 100. * same_ev / max(len(keys), 1)
f_tr = 100. * same_tr / max(ntape, 1)
print("%d events with the tape PATR (bank 9), %d redone" % (len(keys), sum(1 for k in rn)))
print("tracks: tape %d, redone %d; same number of tracks in %d events" % (sum_t, sum_r, same_n))
print("identical events %.1f %% (minimum %.1f), identical tape tracks %.1f %% (minimum %.1f)" % (f_ev, min_ev, f_tr, min_tr))
ok = len(keys) > 0 and f_ev >= min_ev and f_tr >= min_tr
print("PASS: PATR of the tape reproduced" if ok else "FAIL: PATR of the tape not reproduced")
sys.exit(0 if ok else 1)
