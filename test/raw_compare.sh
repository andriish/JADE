#!/bin/sh
# Compares the same events in a RAW file and in a REDUC1 file (FPACK, read with jadedatainfo, third argument
# "events": per event the run, the event number, the activity flag and the stage, and per bank a checksum of its
# words). The events that are in both files (same run and event number) must
#  - be RAW (activity flag 0, no PATR) in the first file and REDUC1 or later in the second one,
#  - have all banks of the raw file in the REDUC1 file with the same words, except the raw jet chamber bank JETC:
#    REDUC1 keeps it as JETC number 1 and its JETC number 0 is a changed copy.
# usage: raw_compare.sh <jadedatainfo> <RAW FPACK file> <REDUC1 FPACK file> <work dir> <number of common events>
JADEDATAINFO=$1; RAWFILE=$2; REDFILE=$3; WORK=$4; NCOMMON=$5
cd "$WORK" || exit 1
for f in raw red; do
  if [ $f = raw ]; then in=$RAWFILE; else in=$REDFILE; fi
  GFORTRAN_CONVERT_UNIT=native F_UFMTENDIAN= FORT_CONVERT_UNIT=native "$JADEDATAINFO" "$in" "" events > raw_compare_$f.out 2>&1 \
    || { echo "FAIL: jadedatainfo of $in"; exit 1; }
done
awk -v ncommon="$NCOMMON" '
  FNR==1 { file++ }
  $1=="EVENT" { key=$2 " " $3; ev[file, key]=1; lev[file, key]=$5; flag[file, key]=$4; if (file==1) keys[++n]=key }
  $1=="EVBANK" { key=$2 " " $3; b=$4 " " $5; bank[file, key, b]=$6 " " $7; if (file==1) { nb[key]++; bl[key, nb[key]]=b } }
  END {
    common=0; bad=0
    for (i=1; i<=n; i++) {
      key=keys[i]
      if (!((2, key) in ev)) continue
      common++
      if (lev[1, key]!=0 || flag[1, key]!=0) { print "FAIL: not RAW in the raw file:", key; bad++ }
      if (lev[2, key]<1) { print "FAIL: not REDUC1 or later in the second file:", key; bad++ }
      for (j=1; j<=nb[key]; j++) {
        b=bl[key, j]; split(b, p, " ")
        if (p[1]=="JETC") {
          if (p[2]!=0) continue
          if (bank[2, key, "JETC 1"]!=bank[1, key, b]) { print "FAIL: raw JETC differs from JETC 1 of REDUC1:", key; bad++ }
          if (bank[2, key, "JETC 0"]==bank[1, key, b]) { print "FAIL: JETC 0 of REDUC1 is not changed:", key; bad++ }
        } else if (bank[2, key, b]!=bank[1, key, b]) { print "FAIL: bank", b, "differs:", key, "raw", bank[1, key, b], "REDUC1", bank[2, key, b]; bad++ }
      }
    }
    print common, "common events (expected " ncommon "), mismatches:", bad
    if (common!=ncommon) { print "FAIL: number of common events"; exit 1 }
    if (bad) exit 1
    print "PASS: the raw banks are the same in the RAW and REDUC1 files"
  }' raw_compare_raw.out raw_compare_red.out
