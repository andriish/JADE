#!/bin/sh
# Compares the run table of jadedatainfo (reads the FPACK file directly) and of bosinfo (reads the BOS file
# that fptobos made from it): the runs, the numbers of events and the CM energy must be equal.
# usage: info_compare.sh <jadedatainfo> <FPACK file> <bosinfo> <BOS file> <work dir>
JADEDATAINFO=$1; FPFILE=$2; BOSINFO=$3; BOSFILE=$4; WORK=$5
cd "$WORK" || exit 1
# byte order settings of the Fortran runtimes (gfortran, Intel, NVIDIA) for each program
GFORTRAN_CONVERT_UNIT=native F_UFMTENDIAN= FORT_CONVERT_UNIT=native "$JADEDATAINFO" "$FPFILE" > jadedatainfo.out 2>&1 || { echo "FAIL: jadedatainfo"; exit 1; }
GFORTRAN_CONVERT_UNIT='big_endian;native:2' F_UFMTENDIAN=big:2 FORT_CONVERT_UNIT='big_endian;native:2' "$BOSINFO" "$BOSFILE" > bosinfo.out 2>&1 || { echo "FAIL: bosinfo"; exit 1; }
# the lines with the numbers: the number of events and of runs, the table of the runs (run, events, beam and CM
# energy), and the mean CM energy. jadedatainfo writes the table as RUNTAB lines with the dates of the runs added:
# the prefix and the dates are dropped, so that the tables are written in the same way.
grep -E "events with bank HEAD|number of runs|mean CM energy" jadedatainfo.out > jadedatainfo.cmp
awk '$1=="RUNTAB" && $2 ~ /^[0-9]+$/ {printf "%9d%10d%12.3f%12.3f\n", $2, $3, $4, $5}' jadedatainfo.out >> jadedatainfo.cmp
grep -E "events with bank HEAD|number of runs|mean CM energy" bosinfo.out > bosinfo.cmp
awk '$1 ~ /^[0-9]+$/ && NF==4 && $3 ~ /^[0-9]+\.[0-9]+$/ && $4 ~ /^[0-9]+\.[0-9]+$/ {printf "%9d%10d%12.3f%12.3f\n", $1, $2, $3, $4}' bosinfo.out >> bosinfo.cmp
# the same order of the lines in both files
sort jadedatainfo.cmp > jadedatainfo.srt; sort bosinfo.cmp > bosinfo.srt
cat jadedatainfo.cmp
if diff jadedatainfo.srt bosinfo.srt; then echo "PASS: the same runs, numbers of events and energy"; else echo "FAIL: jadedatainfo and bosinfo differ"; exit 1; fi
