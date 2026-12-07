# datacatalog: the catalogue of the archived JADE data tapes

The JADE data tapes (FPACK files `JADnnn/fileNNN`, the CERN Open Data record 26999,
`root://eospublic.cern.ch//eos/opendata/jade/datasets/jadetapes/`) have no index: which runs, how many events, at which
beam energy and in which year are on a tape is only known from reading it. This directory has the tools that read all the
tape files once with a small program of the JADE software, and the result of that scan, an SQLite database. The program
(`jadedatainfo`) and the script that manages the data (`manage_jade_data`) are built and installed with the JADE software. The database is
the basis of the dataset records of the CERN Open Data portal (`records`), of the overview of the tapes (`summary`), and of the facts about the tapes in `AGENTS.md` (overlaps of the tapes, event counts, years and
energies). The tapes themselves are not part of the repository (about 620 GB); the sample tape of the test suite,
`test/jadetapes/JAD073/file006`, is one of them.

| file | content |
|---|---|
| `jade_tapes.sqlite` | the scan results for all 2863 tape files of the record 26999 (250 MB): the tables `files`, `runs`, `tapes`, `selections` (see below) |
| `manage_jade_data.py` | the Python 3 script that scans the tapes, fills and reads the database and writes the dataset records: the commands `fetch-files`, `scan`, `import-scan`, `classify`, `summary`, `records`. Installed as the command `<prefix>/bin/manage_jade_data` |
| `ze4vdatainfo.f` | the same for the files with events in the ZE4V format (no HEAD bank), see the notes below; built and installed with `jadedatainfo` |
| `jadedatainfo.f`, `CMakeLists.txt` | the program `jadedatainfo`: the runs, the numbers of events, the beam and centre-of-mass energies and the range of the dates of every run of a raw data file (FPACK), read directly with the unpacking routines of `fptobos`; the lines `RUNTAB run events Ebeam Ecm dmin dmax`. It is a part of the top-level project (`add_subdirectory(datacatalog)`, `-DJADE_BUILD_DATACATALOG=OFF` leaves it out together with the script), installed to `<prefix>/bin`, and used by the tests (`JADEDATAINFO_DATA_1`, `INFO_COMPARE_DATA_1`). |

## Requirements

- **Python 3**: `manage_jade_data` is a Python 3 script. The interpreter is a requirement of the build of the JADE software
  (CMake looks for it, `find_package(Python3)`, and installs the script; without it the part `datacatalog` cannot be built),
  and of the use of the script, with its module `sqlite3` (part of Python; the script reads and writes the database with it).
- **SQLite** (https://www.sqlite.org): the database is one file, `jade_tapes.sqlite`. The library comes with Python (the
  `sqlite3` module above); the `sqlite3` program, the command-line shell that was used for the examples below, is only needed to
  look into the database by hand.
- Network access for `fetch-files` (the list of the published files from `https://opendata.cern.ch/api/records/26999`).
- For a new scan only: the tapes (a local copy, or mounted) and the program `jadedatainfo` (it is built and installed with
  the JADE software, `sh jadeinstall.sh`, or `cmake -S . -B build && cmake --build build && cmake --install build`; the
  installation has it as `<prefix>/bin/jadedatainfo`, next to `manage_jade_data`, which uses that one).

Reading the database (`summary`, `records`, `sqlite3`) needs none of the JADE software.

### Installing the requirements

    # Fedora, CentOS Stream (EPEL enabled), RHEL
    sudo dnf install python3 sqlite
    # Debian, Ubuntu
    sudo apt install python3 sqlite3
    # macOS (Homebrew; the sqlite3 program is also part of the system)
    brew install python sqlite

Check: `python3 -c "import sqlite3; print(sqlite3.sqlite_version)"` and `sqlite3 --version`.

## Typical use

    # the JADE software with the program jadedatainfo and the script manage_jade_data (once, from the root of the repository)
    sh jadeinstall.sh                       # installs installedGNU64/bin/jadedatainfo and installedGNU64/bin/manage_jade_data
    P="installedGNU64/bin/manage_jade_data --db datacatalog/jade_tapes.sqlite"
    $P fetch-files                          # the published files: uri, size, checksum
    $P scan --tapes /path/to/jadetapes --jobs 12   # the runs of every tape file (restartable), with jadedatainfo
    $P classify --thresholds 3000,300,50    # the derived quantities, the tapes and their selections
    $P summary                              # the table of the tapes
    $P records --output-dir <dir>           # the dataset records of the Open Data portal (JSON, one file per year)

`manage_jade_data scan --tapes <dir> --jobs N` reads the tape files, `N` at a time, with `jadedatainfo` (the one installed
next to the script, else the one on the `PATH`, or `--jadedatainfo <program>`) and stores the result in the database; it skips
what is already in the database, `--rescan` repeats it, `--limit` stops after some files. `import-scan` loads the results of a scan that
was made in another way (files `<tape>_<file>.done` with the `RUNTAB` lines and a line `rc=<exit code>`). `classify` can be run again at any time, it recomputes everything
derived from the table `runs`. The database is a result: it is changed by the commands above, not by hand.

## The processing stage of the events (RAW, REDUC1, REDUC2)

The tapes hold the same runs at different stages of the data reduction (JADE Computing Notes 38, 43, 92): the second
reduction (REDUC2) is run on the output of the first (REDUC1), the 1986 data were reduced again with other calibrations. The
files carry no label of the stage. `jadedatainfo` infers it for every event with a HEAD bank from two things in the file, the
activity flag (half-word 27 of HEAD, set by REDUC1; the neighbouring half-word is read if the byte order of the half-words is
swapped, as for the beam energy) and the presence of the banks `PATR` (the pattern recognition) and `LGCL` (the lead glass
clusters):

| stage | rule (the first that applies, from the bottom) |
|---|---|
| `REDUC2` (2) | the bank `LGCL` is present |
| `REDUC1` (1) | the activity flag is not 0, or the bank `PATR` is present (and no `LGCL`) |
| `RAW` (0) | otherwise: flag 0 and neither `PATR` nor `LGCL`, i.e. the event was not reconstructed (it has the raw `JETC` data) |

The output has, besides `RUNTAB`, the lines `RUNLEV run n_raw n_reduc1 n_reduc2` (events per stage, one line per run) and
`FILELEVEL label n_raw n_reduc1 n_reduc2` (the same for the file). The label of the file lists the stages that occur in it,
joined by `+` in the order RAW, REDUC1, REDUC2: `RAW`, `REDUC1`, `REDUC2`, `RAW+REDUC1`, `RAW+REDUC2`, `REDUC1+REDUC2` or
`RAW+REDUC1+REDUC2` (`NONE` without events); so a file with some events that have no `PATR` among reconstructed ones is
`RAW+REDUC1`, not just "mixed".

`jadedatainfo <file> <swap> events` also prints, per event, the line `EVENT run event flag stage` and per bank (except HEAD) a
line `EVBANK run event name nr n_words checksum`, to compare the same events in files of different stages. The test
`RAW_REDUC1_COMPARE_1` does this for the raw file `test/jadetapes/JAD152/file006_slice` (6 records of `JAD152/file006`, 166 kB,
30 events of the runs 17993-18008, flag 0, no `PATR`) and the REDUC1 sample file `JAD073/file006`: 7 events (run 18008) are in
both, and all their banks of the raw file are the same words in the REDUC1 file, except `JETC`: REDUC1 keeps the raw `JETC` as
bank number 1 and has a changed (calibrated) `JETC` as number 0. `superv` run on the raw file (`FPTOBOS_RAW_1`, `SUPERV_RAW_1`)
redoes the pattern recognition (`PATR_REDONE_RAW_1`): see `AGENTS.md`.

Status and limits: the rule was derived from the banks of one file of each of 11 tapes (e.g. JAD010, 024, 027, 101, 152:
`RAW`; JAD030, 071, 090: `REDUC1`; JAD146, 147, 172: `REDUC2`) and is not checked against a documented label; the notes do
not say which tape holds which stage, and the presence of `LGCL` as the mark of REDUC2 is an assumption (the second reduction
note describes a cluster check, the bank may also be written by other processing). The values of the flag (mostly 1, some 8
and 9) are not decoded. The stage is stored in the database (`files`, `runs`, `tapes`).

## The SQLite database

`jade_tapes.sqlite` has four tables. One row of `files` is one tape file, the rows of `runs` are the runs found in it, and
`tapes` and `selections` are derived from them by `classify`. In the database that was made here: 2863 files (2860 scanned),
386,890 rows of `runs`, 165 tapes, 4 selections.

**`files`**: one row per published tape file, key (`tape`, `file`).

| column | type | meaning |
|---|---|---|
| `tape`, `file` | text | the tape (`JAD073`, also `JAD005a`) and the file on it (`file006`) |
| `uri` | text | the `root://` address of the file at CERN |
| `size` | integer | the size in bytes |
| `checksum` | text | the checksum of the record (`adler32`), identical copies of files on different tapes have the same size and checksum |
| `scanned` | integer | 1: the file was scanned and could be read, 0: not yet, or not readable |
| `rc` | integer | the exit code of the scan program (0: ok; 139, 143, 1 for the three files that could not be read) |
| `scan_time`, `scan_program` | text | time of the scan (UTC) and the program used (`jadedatainfo`; `fpdate`, its former name, in the rows of the database as it was made) |
| `scan_output` | text | the `RUNTAB` lines and the other lines of the program that were kept (the raw result; `runs` is made from it) |
| `format` | text | `BOS`: events with banks and a HEAD bank (read by `jadedatainfo`); `ZE4V`: events in the compressed ZE4V format, without HEAD (read by `ze4vdatainfo`; `JAD174/file006`) |
| `nevents` | integer | the events with a HEAD bank (for `ZE4V` files the events with a ZE4V bank) |
| `nruns`, `run_min`, `run_max` | integer | the number of distinct runs and the first and last run number |
| `ecm_min`, `ecm_max` | real | the range of the mean centre-of-mass energies of the runs in GeV, of the runs with Ecm >= 5 GeV |
| `date_min`, `date_max` | integer | the range of the dates `YYYYMMDD` in the HEAD banks, of the runs with a year between 1978 and 1990 |
| `year` | integer | the year with the majority of the events |
| `nevents_bad_date` | integer | the events in runs with a date outside 1978-1990 (a few runs have unphysical dates in HEAD) |
| `nevents_low_ecm` | integer | the events in runs with Ecm < 5 GeV (unphysical beam energies) |
| `median_events_per_run` | real | the median of the numbers of events of the runs of the file |
| `kind` | text | `simulated` if all the runs have the run number 0 (Monte Carlo), else `collision` |

**`runs`**: one row per run in a tape file, key (`tape`, `file`, `run`), `tape` and `file` refer to `files`.

| column | type | meaning |
|---|---|---|
| `tape`, `file`, `run` | | the file and the run number (0 for Monte Carlo: one row per file) |
| `events` | integer | the events of this run in this file |
| `ebeam`, `ecm` | real | the mean beam energy and the mean centre-of-mass energy (twice the beam energy) in GeV |
| `dmin`, `dmax` | integer | the first and the last date `YYYYMMDD` of the events (the HEAD bank; for Monte Carlo the date given to the simulation) |

**`tapes`**: one row per tape, made by `classify` from `files` and `runs`, key `tape`.

| column | type | meaning |
|---|---|---|
| `tape` | text | the tape |
| `nfiles`, `nfiles_scanned` | integer | the number of files of the tape and of those that were scanned |
| `nruns` | integer | the number of distinct runs (Monte Carlo is not counted when the tape also has runs) |
| `nevents` | integer | the events with a HEAD bank on the tape |
| `run_min`, `run_max` | integer | the range of the run numbers |
| `year_min`, `year_max` | integer | the range of the years of the runs (dates outside 1978-1990 are left out) |
| `median_events_per_run` | real | the median number of events per run, over the runs of the tape: the quantity that separates the selections |
| `kind` | text | `collision`, `simulated`, `mixed` (both kinds, only JAD006), `unscanned` (no file could be read, only JAD162) |
| `selection` | integer | for `collision` and `mixed` tapes the number of the selection (below), else NULL |

**`selections`**: the definition of the selections, key `selection`. The different tapes hold different selections
(reductions) of the same runs; they are told apart by the median number of events per run (a selection with a high number
keeps more of the events of a run).

| selection | label | `min_median` (inclusive) | `max_median` (exclusive) |
|---|---|---|---|
| 1 | Selection 1 | 3000 | none |
| 2 | Selection 2 | 300 | 3000 |
| 3 | Selection 3 | 50 | 300 |
| 4 | Selection 4 | 0 | 50 |

(`classify --thresholds 3000,300,50` writes this table.) The constants `VALID_YEARS = (1978, 1990)` and `MIN_ECM = 5.0` that
select the "valid" dates and energies are in `manage_jade_data.py`.

An example, the sample tape of the test suite (`test/jadetapes/JAD073/file006`):

    $ sqlite3 -header datacatalog/jade_tapes.sqlite \
        "select tape,file,size,nevents,nruns,run_min,ecm_min,date_min,year,kind from files where tape='JAD073' and file='file006'"
    tape|file|size|nevents|nruns|run_min|ecm_min|date_min|year|kind
    JAD073|file006|4130280|354|1|18008|44.2|19840914|1984|collision

Other questions to the database, e.g. the events per year of the collision data, the tapes that have a given run, or the
runs that are on many tapes:

    select year, count(distinct run), sum(events) from runs join files using (tape, file) where run > 0 group by year;
    select tape, file, events from runs where run = 18008 order by events desc;
    select run, count(distinct tape) n from runs where run > 0 group by run order by n desc limit 10;

(the sums of `events` over all tapes count the same events several times, see the section on the tapes in `AGENTS.md`).

## Notes

- Three files used to fail. `JAD151/file004` (crash) and `JAD162/file001` (endless loop) have a damaged bank each (`LGCL`
  with a garbage cluster count, `PATR` with a garbage track count) that the print routines of `fptobos` followed past the
  event buffer; they now warn (`PRILGCL WARNING`, `PRIPATR WARNING`) and skip the bank, and both files are read completely
  (18,268 and 25,858 events). `JAD174/file006` has events in the compressed ZE4V format (72,809 events, 12,053 runs, run and
  event number and beam energy in the bank ZE4V, no date, no processing stage); the program `ze4vdatainfo` reads such files
  (same output lines as `jadedatainfo` plus `FILEFORMAT ZE4V`), and `scan` tries it for a file in which `jadedatainfo` finds
  no run. The files cannot be reconstructed again (no raw data in them). In a ZE4V file `dmin = dmax = 0`, the stage is
  `ZE4V`, and its runs have no `n_raw`/`n_reduc1`/`n_reduc2`; the stage of a tape is computed from its `BOS` files only.
- The run table of `jadedatainfo` had 1000 entries, and the events of further runs of a file were dropped silently (228 files
  had exactly 1000 runs). It has 30000 entries now and the program warns if it overflows; the 228 files were scanned again.
- `records` writes the JSON records in the layout of the repository of the CERN Open Data portal (default directory
  `data/records`; the metadata of the records, e.g. the publisher and the licence of the data, are in the script).
- The database is 250 MB and is not committed to git (`datacatalog/*.sqlite` is in `.gitignore`): it is a local result of the
  scan. To update it run the scan and `classify` again.
- The facts about the tapes that were derived from the database (the years and the energies, the overlaps, the event counts,
  the number of the events that are not collisions) are in `AGENTS.md`, the section "Data tapes".
