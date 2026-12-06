#!/usr/bin/env python3
# -*- coding: utf-8 -*-
#
# manage_jade_data: the catalogue of the archived JADE data tapes (datacatalog/ of the JADE software repository);
# installed with the JADE software as <prefix>/bin/manage_jade_data.

"""Manage the data of the JADE tapes: the scan of the tapes, the database and the dataset records.

All information on the tapes is kept in an SQLite database (``--db``):

* ``files``: one row per published tape file: tape, file, uri, size,
  checksum, the scan status and the raw output of jadedatainfo, and the quantities
  derived from it (events, runs, energies, dates, year, kind);
* ``runs``: one row per run of a tape file: run number, events, mean beam
  and centre-of-mass energies, first and last date;
* ``tapes``: one row per tape: the numbers of files, runs and events, the
  median number of events per run, the kind and the selection;
* ``selections``: the definition of the selections: the tapes of collision
  data are put into selections by the median number of events per run.

The workflow is::

    S=manage_jade_data     # <prefix>/bin/manage_jade_data, or datacatalog/manage_jade_data.py
    # the published tape files (uri, size, checksum) from the record 26999
    $S --db jade_tapes.sqlite fetch-files
    # the runs of every tape file, with jadedatainfo of the JADE software
    # (by default the one installed next to this script, or on the PATH)
    $S --db jade_tapes.sqlite scan --tapes <jadetapes> --jobs 12
    # the derived quantities and the selections of the tapes
    $S --db jade_tapes.sqlite classify --thresholds 3000,300,50
    # the overview of the tapes and the records
    $S --db jade_tapes.sqlite summary
    $S --db jade_tapes.sqlite records

The scan runs ``--jobs`` tape files at a time, it can be interrupted and
resumed, the files already scanned are skipped.  ``jadedatainfo`` is the
program ``datacatalog/jadedatainfo.f`` of the JADE software
(https://github.com/andriish/JADE, installed with it), which prints a line::

    RUNTAB  run  events  Ebeam/GeV  Ecm/GeV  first_date  last_date

for every run (dates as YYYYMMDD from the HEAD bank).  Results of an
external scan (files ``<tape>_<file>.done`` with these lines and a line
``rc=<exit code>``) can be loaded with ``import-scan``.

The tape files are classified with the HEAD bank information:

* files whose runs all have run number 0 are Monte Carlo (the date in the
  HEAD bank is the date given to the simulation, usually that of the
  simulated detector configuration, sometimes later);
* other files are collision data.  The same runs can be on several tapes,
  which contain different selections of the events; the tapes are put into
  the selections 1, 2, ... by their median number of events per run
  (``classify --thresholds``, the selection 1 has the most events per run).

Records (one file ``jade-datasets-<year>.json`` per year, the year of a tape
file is that of the majority of its events):

* collision data: one record per selection and year,
  recid 27000 + 100 * selection + yy;
* simulated data: one record per year, recid 27000 + yy;
* tape files not scanned yet or not readable: a placeholder record, recid
  27999 (``jade-datasets-unclassified.json``).
"""

import argparse
import collections
import concurrent.futures
import datetime
import glob
import json
import os
import shutil
import sqlite3
import statistics
import subprocess
import sys
import urllib.request

RECID_BASE = 27000
RECID_UNCLASSIFIED = 27999
DATE_PUBLISHED = "2026"
API_URL = "https://opendata.cern.ch/api/records/26999"


class UsageError(Exception):
    """A wrong use of a command: the message is printed and the exit code is 2."""


def echo(text):
    """Print a line and flush, so that the progress shows also in a pipe or a file."""
    print(text, flush=True)


def existing_directory(value):
    """Type of an argument: a directory that exists."""
    if not os.path.isdir(value):
        raise argparse.ArgumentTypeError("%r is not an existing directory" % value)
    return value


def existing_path(value):
    """Type of an argument: a file or directory that exists."""
    if not os.path.exists(value):
        raise argparse.ArgumentTypeError("%r does not exist" % value)
    return value


def database_file(value):
    """Type of an argument: a path that is not a directory (the file may be new)."""
    if os.path.isdir(value):
        raise argparse.ArgumentTypeError("%r is a directory" % value)
    return value
VALID_YEARS = (1978, 1990)
MIN_ECM = 5.0

COMMON = {
    "accelerator": "DESY-PETRA",
    "collaboration": {"name": "JADE collaboration", "recid": "26050"},
    "collections": ["JADE-Primary-Datasets"],
    "date_published": DATE_PUBLISHED,
    "doi": "",
    "experiment": ["JADE"],
    "keywords": ["e+e- physics"],
    "license": {"attribution": "CC0-1.0"},
    "publisher": "CERN Open Data Portal",
}

USAGE = {
    "description": "The data are stored in the FPACK format of the JADE data tapes. "
    "They can be converted into the BOS format with the fptobos utility and "
    "reconstructed and analysed with the JADE software, available in containers. "
    "See the links below for instructions.",
    "links": [
        {
            "description": "Getting started with JADE open data",
            "url": "/docs/jade-getting-started",
        },
        {"description": "Understanding JADE software", "url": "/docs/jade-software"},
        {
            "description": "Understanding JADE MC generation",
            "url": "/docs/jade-mc-generation",
        },
    ],
}

TRIGGER = (
    "<p>The events from the e+e- collisions were filtered by three trigger levels. "
    "The first relied on analog signals from scintillators and lead glass counters "
    "and filtered based on energy sums. The second level relied on the tracking "
    "chamber only accepted certain paths, while the third level was based on "
    "signals from the muon system.</p>"
)

SCAN_NOTE = (
    "<p>The numbers of events, the run numbers, the dates and the centre-of-mass "
    "energies were obtained from the HEAD banks of the events with the jadedatainfo "
    "utility of the JADE software.</p>"
)

SCHEMA = """
CREATE TABLE IF NOT EXISTS files (
    tape TEXT NOT NULL,
    file TEXT NOT NULL,
    uri TEXT NOT NULL,
    size INTEGER NOT NULL,
    checksum TEXT NOT NULL,
    scanned INTEGER NOT NULL DEFAULT 0,  -- 1: scanned and readable
    rc INTEGER,                -- exit code of jadedatainfo
    scan_time TEXT,            -- time of the scan (UTC)
    scan_program TEXT,         -- jadedatainfo used for the scan (fpdate: its former name)
    scan_output TEXT,          -- the RUNTAB lines of jadedatainfo
    nevents INTEGER,           -- events with the bank HEAD
    nruns INTEGER,
    run_min INTEGER,
    run_max INTEGER,
    ecm_min REAL,              -- range of the mean CM energies of the runs, GeV
    ecm_max REAL,              --   (runs with Ecm >= MIN_ECM)
    date_min INTEGER,          -- range of the dates, YYYYMMDD
    date_max INTEGER,          --   (runs with a year in VALID_YEARS)
    year INTEGER,              -- year of the majority of the events
    nevents_bad_date INTEGER,  -- events in runs with a date outside VALID_YEARS
    nevents_low_ecm INTEGER,   -- events in runs with Ecm < MIN_ECM
    median_events_per_run REAL,
    kind TEXT,                 -- collision, simulated
    stage TEXT,                -- stages of the events: RAW, REDUC1, REDUC2 joined by +
    n_raw INTEGER,             -- events per processing stage (README: the processing stage)
    n_reduc1 INTEGER,
    n_reduc2 INTEGER,
    format TEXT,               -- BOS: banks with HEAD (jadedatainfo); ZE4V: compressed events, no HEAD (ze4vdatainfo)
    PRIMARY KEY (tape, file)
);
CREATE TABLE IF NOT EXISTS runs (
    tape TEXT NOT NULL,
    file TEXT NOT NULL,
    run INTEGER NOT NULL,
    events INTEGER NOT NULL,
    ebeam REAL NOT NULL,    -- mean beam energy, GeV
    ecm REAL NOT NULL,      -- mean centre-of-mass energy, GeV
    dmin INTEGER NOT NULL,  -- first date, YYYYMMDD
    dmax INTEGER NOT NULL,  -- last date, YYYYMMDD
    n_raw INTEGER,          -- events per processing stage
    n_reduc1 INTEGER,
    n_reduc2 INTEGER,
    PRIMARY KEY (tape, file, run),
    FOREIGN KEY (tape, file) REFERENCES files (tape, file)
);
CREATE TABLE IF NOT EXISTS tapes (
    tape TEXT PRIMARY KEY,
    nfiles INTEGER,
    nfiles_scanned INTEGER,
    nruns INTEGER,          -- distinct runs
    nevents INTEGER,
    run_min INTEGER,
    run_max INTEGER,
    year_min INTEGER,
    year_max INTEGER,
    median_events_per_run REAL,
    kind TEXT,              -- collision, simulated, mixed, unscanned
    selection INTEGER,      -- for collision data, see the table selections
    stage TEXT,             -- stages of the events, as in files
    n_raw INTEGER,
    n_reduc1 INTEGER,
    n_reduc2 INTEGER,
    format TEXT             -- BOS, ZE4V or BOS+ZE4V, as in files
);
CREATE TABLE IF NOT EXISTS selections (
    selection INTEGER PRIMARY KEY,
    label TEXT NOT NULL,
    min_median REAL,        -- median events per run of the tapes, inclusive
    max_median REAL         -- exclusive, NULL: no upper limit
);
"""


def stage_label(n_raw, n_reduc1, n_reduc2):
    """The stages that occur, joined by +: RAW, REDUC1, REDUC2 (None if not known)."""
    if None in (n_raw, n_reduc1, n_reduc2):
        return None
    names = [
        name
        for name, n in (("RAW", n_raw), ("REDUC1", n_reduc1), ("REDUC2", n_reduc2))
        if n > 0
    ]
    return "+".join(names) if names else "NONE"


def tape_file(uri):
    """Return ``JADnnn/fileNNN`` of an EOS URI."""
    return "/".join(uri.split("/")[-2:])


def parse_scan(text):
    """Parse the output of jadedatainfo; return (runs, exit code).

    The runs have the events per processing stage (n_raw, n_reduc1, n_reduc2)
    if the output has the lines RUNLEV, else None.
    """
    runs = []
    rc = None
    levels = {}
    for line in text.splitlines():
        words = line.split()
        if words and words[0] == "RUNLEV" and len(words) == 5 and words[1].isdigit():
            levels[int(words[1])] = tuple(int(w) for w in words[2:])
        elif words and words[0] == "RUNTAB" and len(words) == 7 and words[1].isdigit():
            runs.append(
                {
                    "run": int(words[1]),
                    "events": int(words[2]),
                    "ebeam": float(words[3]),
                    "ecm": float(words[4]),
                    "dmin": int(words[5]),
                    "dmax": int(words[6]),
                }
            )
        elif line.startswith("rc="):
            rc = int(line.strip()[3:])
    for r in runs:
        r["n_raw"], r["n_reduc1"], r["n_reduc2"] = levels.get(r["run"], (None,) * 3)
        if scan_format(text) == "ZE4V":
            r["n_raw"] = r["n_reduc1"] = r["n_reduc2"] = None  # no processing stage
    return runs, rc


def scan_format(text):
    """The format of the scanned file: ZE4V if the output has the line FILEFORMAT ZE4V, else BOS."""
    return "ZE4V" if any(l.split()[:2] == ["FILEFORMAT", "ZE4V"] for l in text.splitlines()) else "BOS"


def valid_year(d):
    """Return True if the date YYYYMMDD has a plausible year."""
    return VALID_YEARS[0] <= d // 10000 <= VALID_YEARS[1]


def connect(db):
    """Open the database and create the tables."""
    con = sqlite3.connect(db)
    con.executescript(SCHEMA)
    # databases made before the column format: add it, the files scanned so far have the banks with HEAD
    for table in ("files", "tapes"):
        if "format" not in [r[1] for r in con.execute("PRAGMA table_info(%s)" % table)]:
            con.execute("ALTER TABLE %s ADD COLUMN format TEXT" % table)
    con.execute("UPDATE files SET format='BOS' WHERE format IS NULL AND scanned=1")
    con.commit()
    return con


def file_stats(runs, fmt="BOS"):
    """Return the quantities derived from the runs of a tape file.

    ZE4V files have no HEAD banks: no dates and no processing stage.
    """
    good_dates = [r for r in runs if valid_year(r["dmin"])]
    good_ecm = [r for r in runs if r["ecm"] >= MIN_ECM]
    per_year = collections.Counter()
    for r in good_dates:
        per_year[r["dmin"] // 10000] += r["events"]
    stages = [
        sum(r[k] for r in runs) if all(r.get(k) is not None for r in runs) else None
        for k in ("n_raw", "n_reduc1", "n_reduc2")
    ]
    return {
        "nevents": sum(r["events"] for r in runs),
        "nruns": len({r["run"] for r in runs}),
        "run_min": min(r["run"] for r in runs),
        "run_max": max(r["run"] for r in runs),
        "ecm_min": min((r["ecm"] for r in good_ecm), default=None),
        "ecm_max": max((r["ecm"] for r in good_ecm), default=None),
        "date_min": min((r["dmin"] for r in good_dates), default=None),
        "date_max": max((r["dmax"] for r in good_dates), default=None),
        "year": per_year.most_common(1)[0][0] if per_year else None,
        "nevents_bad_date": 0
        if fmt == "ZE4V"
        else sum(r["events"] for r in runs if not valid_year(r["dmin"])),
        "nevents_low_ecm": sum(r["events"] for r in runs if r["ecm"] < MIN_ECM),
        "median_events_per_run": statistics.median(r["events"] for r in runs),
        "kind": "simulated" if all(r["run"] == 0 for r in runs) else "collision",
        "stage": "ZE4V" if fmt == "ZE4V" else stage_label(*stages),
        "n_raw": stages[0],
        "n_reduc1": stages[1],
        "n_reduc2": stages[2],
    }


def store_scan(con, tape, name, runs, rc, output, program):
    """Store the scan result of one tape file."""
    con.execute("DELETE FROM runs WHERE tape=? AND file=?", (tape, name))
    con.executemany(
        "INSERT INTO runs (tape, file, run, events, ebeam, ecm, dmin, dmax, "
        "n_raw, n_reduc1, n_reduc2) VALUES (?,?,?,?,?,?,?,?,?,?,?)",
        [
            (
                tape,
                name,
                r["run"],
                r["events"],
                r["ebeam"],
                r["ecm"],
                r["dmin"],
                r["dmax"],
                r.get("n_raw"),
                r.get("n_reduc1"),
                r.get("n_reduc2"),
            )
            for r in runs
        ],
    )
    fmt = scan_format(output) if runs else None
    stats = file_stats(runs, fmt) if runs else {}
    stats["format"] = fmt
    columns = [
        "nevents",
        "nruns",
        "run_min",
        "run_max",
        "ecm_min",
        "ecm_max",
        "date_min",
        "date_max",
        "year",
        "nevents_bad_date",
        "nevents_low_ecm",
        "median_events_per_run",
        "kind",
        "stage",
        "n_raw",
        "n_reduc1",
        "n_reduc2",
        "format",
    ]
    con.execute(
        "UPDATE files SET scanned=?, rc=?, scan_time=?, scan_program=?, "
        "scan_output=?, "
        + ", ".join("%s=?" % c for c in columns)
        + " WHERE tape=? AND file=?",
        [
            1 if runs else 0,
            rc,
            datetime.datetime.now(datetime.timezone.utc).isoformat(timespec="seconds"),
            program,
            output,
        ]
        + [stats.get(c) for c in columns]
        + [tape, name],
    )


def fetch_files(con, url):
    """Store the published tape files (uri, size, checksum)."""
    with urllib.request.urlopen(url) as response:
        metadata = json.load(response)["metadata"]
    n = 0
    for index in metadata["_file_indices"]:
        for f in index["files"]:
            tape, name = tape_file(f["uri"]).split("/")
            con.execute(
                "INSERT INTO files (tape, file, uri, size, checksum) VALUES (?,?,?,?,?) "
                "ON CONFLICT (tape, file) DO UPDATE SET uri=excluded.uri, "
                "size=excluded.size, checksum=excluded.checksum",
                (tape, name, f["uri"], f["size"], f["checksum"]),
            )
            n += 1
    con.commit()
    echo("%d files" % n)


def default_jadedatainfo():
    """The jadedatainfo installed next to this script, else the one on the PATH."""
    here = os.path.dirname(os.path.realpath(__file__))
    for path in (os.path.join(here, "jadedatainfo"), shutil.which("jadedatainfo")):
        if path and os.access(path, os.X_OK):
            return path
    return None


def default_ze4vdatainfo(jadedatainfo):
    """The ze4vdatainfo next to jadedatainfo or the script, else the one on the PATH."""
    here = os.path.dirname(os.path.realpath(__file__))
    folders = [os.path.dirname(jadedatainfo)] if jadedatainfo else []
    for path in [os.path.join(d, "ze4vdatainfo") for d in folders + [here]] + [shutil.which("ze4vdatainfo")]:
        if path and os.access(path, os.X_OK):
            return path
    return None


def run_jadedatainfo(jadedatainfo, path, timeout=None, ze4vdatainfo=None):
    """Run jadedatainfo on one tape file; return (RUNTAB lines, exit code).

    A file without events with HEAD banks is tried with ze4vdatainfo (events in the ZE4V format).
    """
    text, rc = _run_scan_program(jadedatainfo, path, timeout)
    if ze4vdatainfo and not parse_scan(text)[0] and rc != 124:
        text2, rc2 = _run_scan_program(ze4vdatainfo, path, timeout)
        if parse_scan(text2)[0]:
            return text2, rc2
    return text, rc


def _run_scan_program(jadedatainfo, path, timeout=None):
    """Run jadedatainfo or ze4vdatainfo on one tape file."""
    env = dict(os.environ, GFORTRAN_CONVERT_UNIT="native", F_UFMTENDIAN="")
    env["FORT_CONVERT_UNIT"] = "native"
    try:
        p = subprocess.run(
            [jadedatainfo, path],
            stdin=subprocess.DEVNULL,
            stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT,
            env=env,
            timeout=timeout,
        )
    except subprocess.TimeoutExpired:
        return "", 124  # a file that does not end (JAD162/file001)
    text = "\n".join(
        line
        for line in p.stdout.decode("latin-1").splitlines()
        if line.startswith(("RUNTAB", "RUNLEV", "FILELEVEL", "FILEFORMAT"))
    )
    return text, p.returncode


def scan(con, tapes, jadedatainfo, jobs, rescan, limit, timeout, ze4vdatainfo=None):
    """Scan the tape files with jadedatainfo."""
    jadedatainfo = jadedatainfo or default_jadedatainfo()
    if not jadedatainfo:
        raise UsageError(
            "jadedatainfo was not found next to this script or on the PATH, "
            "use --jadedatainfo"
        )
    query = "SELECT tape, file FROM files"
    if not rescan:
        query += " WHERE scanned=0"
    todo = con.execute(query + " ORDER BY tape, file").fetchall()
    if limit:
        todo = todo[:limit]
    jadedatainfo = os.path.abspath(jadedatainfo)
    ze4vdatainfo = ze4vdatainfo or default_ze4vdatainfo(jadedatainfo)
    if ze4vdatainfo:
        ze4vdatainfo = os.path.abspath(ze4vdatainfo)
    with concurrent.futures.ThreadPoolExecutor(jobs) as pool:
        futures = {
            pool.submit(run_jadedatainfo, jadedatainfo, os.path.join(tapes, t, f), timeout, ze4vdatainfo): (t, f)
            for t, f in todo
        }
        for i, future in enumerate(concurrent.futures.as_completed(futures), 1):
            tape, name = futures[future]
            text, rc = future.result()
            runs, _ = parse_scan(text)
            store_scan(con, tape, name, runs, rc, text, jadedatainfo)
            con.commit()
            echo(
                "%d/%d %s/%s: %d runs, exit code %d"
                % (i, len(todo), tape, name, len(runs), rc)
            )


def import_scan(con, scan_dir, program):
    """Load the results of an external scan."""
    n = 0
    for tape, name in con.execute("SELECT tape, file FROM files").fetchall():
        path = os.path.join(scan_dir, "%s_%s.done" % (tape, name))
        if os.path.exists(path):
            with open(path) as f:
                text = f.read()
            runs, rc = parse_scan(text)
            output = "\n".join(
                line
                for line in text.splitlines()
                if line.startswith(("RUNTAB", "RUNLEV", "FILELEVEL", "FILEFORMAT"))
            )
            store_scan(con, tape, name, runs, rc, output, program)
            n += 1
    con.commit()
    echo("%d scan results loaded" % n)


def classify(con, thresholds):
    """Fill the table tapes and assign the selections."""
    if thresholds:
        try:
            limits = [float(t) for t in thresholds.split(",")]
        except ValueError:
            raise UsageError("--thresholds: numbers separated by commas, e.g. 3000,300,50")
        if limits != sorted(limits, reverse=True):
            raise UsageError("--thresholds: the thresholds must decrease")
        con.execute("DELETE FROM selections")
        upper = [None] + limits
        lower = limits + [0.0]
        for i, (lo, hi) in enumerate(zip(lower, upper), 1):
            con.execute(
                "INSERT INTO selections VALUES (?,?,?,?)",
                (i, "Selection %d" % i, lo, hi),
            )
    selections = con.execute(
        "SELECT selection, min_median, max_median FROM selections"
    ).fetchall()
    if not selections:
        raise UsageError("no selections defined, use --thresholds")

    # recompute the derived quantities of the files from the stored runs
    runs_of = collections.defaultdict(list)
    for row in con.execute(
        "SELECT tape, file, run, events, ebeam, ecm, dmin, dmax, "
        "n_raw, n_reduc1, n_reduc2 FROM runs"
    ):
        runs_of[row[:2]].append(
            dict(
                zip(
                    ("run", "events", "ebeam", "ecm", "dmin", "dmax",
                     "n_raw", "n_reduc1", "n_reduc2"),
                    row[2:],
                )
            )
        )
    format_of = {(t, f): fmt for t, f, fmt in con.execute("SELECT tape, file, format FROM files")}
    for (tape, name), runs in runs_of.items():
        stats = file_stats(runs, format_of.get((tape, name)) or "BOS")
        con.execute(
            "UPDATE files SET "
            + ", ".join("%s=?" % c for c in stats)
            + " WHERE tape=? AND file=?",
            list(stats.values()) + [tape, name],
        )

    con.execute("DELETE FROM tapes")
    for (tape,) in con.execute("SELECT DISTINCT tape FROM files").fetchall():
        nfiles, nscanned = con.execute(
            "SELECT count(*), sum(scanned) FROM files WHERE tape=?", (tape,)
        ).fetchone()
        kinds = {
            k
            for (k,) in con.execute(
                "SELECT DISTINCT kind FROM files WHERE tape=? AND scanned=1", (tape,)
            )
        }
        runs = [r for (t, _), rs in runs_of.items() if t == tape for r in rs]
        formats = {format_of.get(k) or "BOS" for k in runs_of if k[0] == tape}
        # the processing stage is known for the files with HEAD banks only (not for ZE4V)
        stage_runs = [
            r for (t, f), rs in runs_of.items()
            if t == tape and (format_of.get((t, f)) or "BOS") == "BOS" for r in rs
        ]
        if not runs:
            con.execute(
                "INSERT INTO tapes (tape, nfiles, nfiles_scanned, kind) "
                "VALUES (?,?,?,?)",
                (tape, nfiles, nscanned or 0, "unscanned"),
            )
            continue
        kind = kinds.pop() if len(kinds) == 1 else "mixed"
        data_runs = [r for r in runs if r["run"] != 0] or runs
        median = statistics.median(r["events"] for r in data_runs)
        years = [r["dmin"] // 10000 for r in data_runs if valid_year(r["dmin"])]
        stages = [
            sum(r[k] for r in stage_runs)
            if stage_runs and all(r[k] is not None for r in stage_runs)
            else None
            for k in ("n_raw", "n_reduc1", "n_reduc2")
        ]
        selection = None
        if kind in ("collision", "mixed"):
            for sel, lo, hi in selections:
                if median >= lo and (hi is None or median < hi):
                    selection = sel
        con.execute(
            "INSERT INTO tapes (tape, nfiles, nfiles_scanned, nruns, nevents, "
            "run_min, run_max, year_min, year_max, median_events_per_run, kind, "
            "selection, stage, n_raw, n_reduc1, n_reduc2, format) "
            "VALUES (?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?)",
            (
                tape,
                nfiles,
                nscanned,
                len({r["run"] for r in data_runs}),
                sum(r["events"] for r in runs),
                min(r["run"] for r in data_runs),
                max(r["run"] for r in data_runs),
                min(years, default=None),
                max(years, default=None),
                median,
                kind,
                selection,
                stage_label(*stages) if stage_runs else "ZE4V",
                *stages,
                "+".join(sorted(formats)),
            ),
        )
    con.commit()
    for kind, sel, n, ev in con.execute(
        "SELECT kind, selection, count(*), sum(nevents) FROM tapes "
        "GROUP BY kind, selection ORDER BY kind, selection"
    ):
        echo("%-10s selection %-4s %4d tapes %10s events" % (kind, sel, n, ev))


def summary(con):
    """Print the table of the tapes."""
    echo(
        "tape    files scanned  runs     events  run range      years      "
        "median/run kind       sel stage"
    )
    for row in con.execute(
        "SELECT tape, nfiles, nfiles_scanned, nruns, nevents, run_min, run_max, "
        "year_min, year_max, median_events_per_run, kind, selection, stage "
        "FROM tapes ORDER BY tape"
    ):
        tape, nf, ns, nr, ne, r0, r1, y0, y1, med, kind, sel, stage = row
        echo(
            "%-7s %5s %7s %5s %10s  %-14s %-10s %10s %-10s %-4s %s"
            % (
                tape,
                nf,
                ns,
                nr if nr is not None else "",
                ne if ne is not None else "",
                "%s-%s" % (r0, r1) if r0 is not None else "",
                "%s-%s" % (y0, y1) if y0 is not None else "",
                "%.0f" % med if med is not None else "",
                kind,
                sel if sel is not None else "",
                stage or "",
            )
        )


def fmt_date(d):
    """Format a date given as the integer YYYYMMDD."""
    return "%04d-%02d-%02d" % (d // 10000, d // 100 % 100, d % 100)


def fmt_energy_range(emin, emax):
    """Format a range of centre-of-mass energies."""
    if abs(emax - emin) < 0.05:
        return "%.1f GeV" % emin
    return "%.1f-%.1f GeV" % (emin, emax)


def energy_table(runs):
    """Return an HTML list of the events per centre-of-mass energy."""
    per_energy = collections.defaultdict(lambda: [0, set()])
    for r in runs:
        if r["ecm"] >= MIN_ECM:
            e = round(r["ecm"], 1)
            per_energy[e][0] += r["events"]
            per_energy[e][1].add(r["run"])
    items = []
    for e in sorted(per_energy):
        n, rs = per_energy[e]
        if rs == {0}:
            items.append("<li>%.1f GeV: %d events</li>" % (e, n))
        else:
            items.append(
                "<li>%.1f GeV: %d events in %d runs (%d-%d)</li>"
                % (e, n, len(rs), min(rs), max(rs))
            )
    return "<ul>" + "".join(items) + "</ul>"


def data_quality_note(runs):
    """Return a note on the events with implausible dates or energies."""
    bad_date = sum(r["events"] for r in runs if not valid_year(r["dmin"]))
    low_ecm = sum(r["events"] for r in runs if r["ecm"] < MIN_ECM)
    notes = []
    if bad_date:
        notes.append("%d events have an implausible date" % bad_date)
    if low_ecm:
        notes.append(
            "%d events have a centre-of-mass energy below %.0f GeV in the event "
            "header" % (low_ecm, MIN_ECM)
        )
    return "<p>%s.</p>" % "; ".join(notes).capitalize() if notes else ""


def make_record(recid, kind, year, selection, files, runs, tapes):
    """Make one record."""
    nevents = sum(r["events"] for r in runs)
    record = dict(COMMON)
    tape_list = "<p>Tapes: %s.</p>" % ", ".join(tapes)
    if kind == "unclassified":
        record["title"] = "JADE data, tapes not yet classified (placeholder)"
        record["abstract"] = {
            "description": "<p>Placeholder: JADE data tapes that are not yet "
            "classified into collision and simulated data. The numbers of events, "
            "the dates and the centre-of-mass energies will be filled in.</p>"
            + tape_list
        }
        record["collision_information"] = {"energy": "12-46.7 GeV", "type": "e+e-"}
        record["date_created"] = ["1979-1986"]
        record["methodology"] = {"description": TRIGGER}
        record["type"] = {"primary": "Dataset", "secondary": ["Collision"]}
    else:
        ecms = [r["ecm"] for r in runs if r["ecm"] >= MIN_ECM]
        dates = [r for r in runs if valid_year(r["dmin"])]
        dmin = min(r["dmin"] for r in dates)
        dmax = max(r["dmax"] for r in dates)
        record["collision_information"] = {
            "energy": fmt_energy_range(min(ecms), max(ecms)),
            "type": "e+e-",
        }
        record["date_created"] = [str(year)]
        if kind == "collision":
            sel_id, sel_label, lo, hi = selection
            nruns = len({r["run"] for r in runs})
            if hi is None:
                sel_text = "at least %.0f" % lo
            elif lo:
                sel_text = "%.0f to %.0f" % (lo, hi)
            else:
                sel_text = "fewer than %.0f" % hi
            record["title"] = "JADE collision data %d, %s" % (year, sel_label)
            record["abstract"] = {
                "description": "<p>e+e- collision data recorded by the JADE "
                "detector at the PETRA storage ring in %d, %s: %d events in %d "
                "runs, recorded between %s and %s.</p><p>Events per "
                "centre-of-mass energy:</p>%s"
                % (
                    year,
                    sel_label,
                    nevents,
                    nruns,
                    fmt_date(dmin),
                    fmt_date(dmax),
                    energy_table(runs),
                )
                + "<p>The JADE data tapes contain different selections of the "
                "events, so that the same runs can be contained in several "
                "selections. %s consists of the tapes with a median number of "
                "%s events per run.</p>" % (sel_label, sel_text)
                + data_quality_note(runs)
                + tape_list
            }
            record["methodology"] = {"description": TRIGGER + SCAN_NOTE}
            record["type"] = {"primary": "Dataset", "secondary": ["Collision"]}
        else:
            record["title"] = "JADE simulated data %d" % year
            record["abstract"] = {
                "description": "<p>Monte Carlo events simulated for the JADE "
                "detector, with the year %d in the event headers: %d events. "
                "The dates in the event headers are between %s and %s.</p>"
                "<p>Events per centre-of-mass energy (from the beam energy in the "
                "event headers):</p>%s"
                % (year, nevents, fmt_date(dmin), fmt_date(dmax), energy_table(runs))
                + data_quality_note(runs)
                + tape_list
            }
            record["methodology"] = {
                "description": "<p>The events were simulated with the JADE "
                "detector simulation program MCJADE and reconstructed with the "
                "JADE reconstruction program SUPERV. The events have the run "
                "number 0.</p>" + SCAN_NOTE
            }
            record["type"] = {"primary": "Dataset", "secondary": ["Simulated"]}
    record["distribution"] = {
        "formats": ["fpack"],
        "number_events": nevents,
        "number_files": len(files),
        "size": sum(f["size"] for f in files),
    }
    record["files"] = [
        {"checksum": f["checksum"], "size": f["size"], "uri": f["uri"]}
        for f in sorted(files, key=lambda f: f["uri"])
    ]
    record["recid"] = str(recid)
    record["usage"] = USAGE
    return record


def records(con, output_dir):
    """Write the dataset records; run classify before."""
    selections = {
        row[0]: row
        for row in con.execute(
            "SELECT selection, label, min_median, max_median FROM selections"
        )
    }
    tape_selection = dict(con.execute("SELECT tape, selection FROM tapes"))
    runs_of = collections.defaultdict(list)
    for row in con.execute(
        "SELECT tape, file, run, events, ebeam, ecm, dmin, dmax, "
        "n_raw, n_reduc1, n_reduc2 FROM runs"
    ):
        runs_of[row[:2]].append(
            dict(
                zip(
                    ("run", "events", "ebeam", "ecm", "dmin", "dmax",
                     "n_raw", "n_reduc1", "n_reduc2"),
                    row[2:],
                )
            )
        )
    groups = collections.defaultdict(lambda: ([], [], set()))
    for tape, name, uri, size, checksum, scanned, kind, year in con.execute(
        "SELECT tape, file, uri, size, checksum, scanned, kind, year FROM files"
    ):
        runs = runs_of.get((tape, name), [])
        selection = tape_selection.get(tape)
        if not scanned or not runs or year is None:
            key = ("unclassified", 0, None)
        elif kind == "simulated":
            key = ("simulated", year, None)
        elif selection is None:
            key = ("unclassified", 0, None)
        else:
            key = ("collision", year, selection)
            runs = [r for r in runs if r["run"] != 0]
        group = groups[key]
        group[0].append({"uri": uri, "size": size, "checksum": checksum})
        group[1].extend(runs)
        group[2].add(tape)

    per_output = collections.defaultdict(list)
    for (kind, year, sel), (gfiles, gruns, gtapes) in sorted(
        groups.items(), key=lambda kv: (kv[0][0], kv[0][1], kv[0][2] or 0)
    ):
        if kind == "collision":
            recid = RECID_BASE + 100 * sel + year % 100
            out = "jade-datasets-%d.json" % year
        elif kind == "simulated":
            recid = RECID_BASE + year % 100
            out = "jade-datasets-%d.json" % year
        else:
            recid = RECID_UNCLASSIFIED
            out = "jade-datasets-unclassified.json"
        per_output[out].append(
            make_record(
                recid,
                kind,
                year,
                selections.get(sel),
                gfiles,
                gruns,
                sorted(gtapes),
            )
        )
        echo(
            "%-12s %4s sel %-4s recid %d: %4d files, %10d events"
            % (
                kind,
                year or "",
                sel or "",
                recid,
                len(gfiles),
                sum(r["events"] for r in gruns),
            )
        )

    for old in glob.glob(os.path.join(output_dir, "jade-datasets-*.json")):
        if os.path.basename(old) not in per_output:
            os.remove(old)
    for out, recs in per_output.items():
        recs.sort(key=lambda r: r["recid"])
        with open(os.path.join(output_dir, out), "w") as f:
            json.dump(recs, f, indent=2, sort_keys=True, ensure_ascii=False)
            f.write("\n")


def build_parser():
    """The command line: the global option --db and the commands (the functions above)."""
    parser = argparse.ArgumentParser(
        prog="manage_jade_data",
        description="Manage the data of the JADE tapes: scan, database, dataset records.",
    )
    parser.add_argument(
        "--db",
        default="jade_tapes.sqlite",
        type=database_file,
        help="SQLite database with the information on the tapes "
        "(default: %(default)s); it is given before the command.",
    )
    commands = parser.add_subparsers(dest="command", metavar="COMMAND", required=True)

    def command(name, function, **kwargs):
        doc = function.__doc__.strip()
        sub = commands.add_parser(name, help=doc, description=doc, **kwargs)
        sub.set_defaults(function=function)
        return sub

    sub = command("fetch-files", fetch_files)
    sub.add_argument("--url", default=API_URL, help="Record API URL (default: %(default)s).")

    sub = command("scan", scan)
    sub.add_argument(
        "--tapes",
        required=True,
        type=existing_directory,
        help="Directory with the tapes JADnnn/fileNNN.",
    )
    sub.add_argument(
        "--jadedatainfo",
        "--fpinfo",
        dest="jadedatainfo",
        type=existing_path,
        help="jadedatainfo program (default: the one installed next to this script, "
        "else the one on the PATH; --fpinfo is the old name of the option).",
    )
    sub.add_argument(
        "--ze4vdatainfo",
        type=existing_path,
        help="ze4vdatainfo program for the files with events in the ZE4V format (default: next to "
        "jadedatainfo or this script, else on the PATH).",
    )
    sub.add_argument("--jobs", type=int, default=4, help="Parallel jobs (default: %(default)s).")
    sub.add_argument("--rescan", action="store_true", help="Scan also the files already scanned.")
    sub.add_argument("--limit", type=int, default=0, help="Scan at most this number of files.")
    sub.add_argument(
        "--timeout",
        type=int,
        default=3600,
        help="Seconds after which the scan of a file is given up, exit code 124 "
        "(default: %(default)s).",
    )

    sub = command("import-scan", import_scan)
    sub.add_argument(
        "--scan-dir",
        required=True,
        type=existing_directory,
        help="Directory with the <tape>_<file>.done scan results.",
    )
    sub.add_argument(
        "--program", default="jadedatainfo", help="Name of the scan program (default: %(default)s)."
    )

    sub = command("classify", classify)
    sub.add_argument(
        "--thresholds",
        help="Decreasing medians of the events per run that separate the "
        "selections, e.g. 3000,300,50 (default: keep the stored selections).",
    )

    command("summary", summary)

    sub = command("records", records)
    sub.add_argument(
        "--output-dir",
        default="data/records",
        type=existing_directory,
        help="Directory for the jade-datasets-*.json files (default: %(default)s).",
    )
    return parser


def main(argv=None):
    """Run the command; the exit code is 0, or 2 for a wrong use."""
    args = vars(build_parser().parse_args(argv))
    function = args.pop("function")
    args.pop("command")
    db = args.pop("db")
    try:
        function(connect(db), **args)
    except UsageError as error:
        print("manage_jade_data: error: %s" % error, file=sys.stderr)
        return 2
    return 0


if __name__ == "__main__":
    sys.exit(main())
