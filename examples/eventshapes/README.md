# Example: event shapes in a ROOT ntuple, with a program in C++ (the chain `fptobos` -> `superv` -> `eventshapes`)

A C++ program that reads the BOS file of a JADE data tape, calculates event shape variables as `jtjob` does and writes a
ROOT ntuple. The example is a CMake project of its own (`CMakeLists.txt`), it needs only the installed JADE
(`find_package(JADE)`, see `JADEConfig.cmake`) and ROOT.

| step | program | card |
|---|---|---|
| `EVENTSHAPES_FPTOBOS` | `fptobos`: the FPACK tape -> the BOS file `file006.bos` | `fptobos.card.in` (the tape name and the byte order are filled in by CMake) |
| `EVENTSHAPES_SUPERV` | `superv`: the reconstruction of the events -> `supervfile006.bos` | `superv.card` |
| `EVENTSHAPES_ANALYSIS` | `eventshapes` (`eventshapes.cc`, C++): reads `supervfile006.bos`, writes `eventshapes.root` | |
| `EVENTSHAPES_MANY_TAPES` | `run_all.sh`: the chain for several tapes at a time (see below) | |

## The program

`eventshapes <input BOS file> <output ROOT file> [maximum number of events]` calls the Fortran routines of the JADE
libraries from C++ (declared `extern "C"`, gfortran naming):

- the BOS library: the memory of the banks is the common block `/BCS/` (an array of ints defined by the program),
  `BINT` initialises it, `BDLG` drops the banks of the previous event, `BREAD` reads an event (it has alternate returns,
  which a Fortran compiler implements as the integer value of the function: 0, 1 error, 2 end of file), `IBLN` gives the
  pointer to a bank; `HEADFX` puts the half-words of the bank `HEAD` of real data in the order of the machine;
- the particles of an event are made as in `jtuple/src/jtevnt.F` with the default cuts of `jtjob`: the tracks of the
  bank `PATR` (`ZE4VVX` the event vertex, `PRTOCI` the circle, `CRDOCA` the momentum; the pion mass; at least 20 hits in
  (r,phi) and 12 in z, |z| < 350 mm, the distance to the beam < 50 mm, p > 0.1 GeV, p < 4/3 of the beam energy) and the
  clusters of the lead glass of the bank `LGCL` above 0.15 GeV as massless particles; the matching of the clusters to the
  tracks and the options `ZE4VMODE` and `PEDRO` of `jtjob` are not made;
- the event shapes come from `QQEVSH` of `jtuple` (the library `ntuple`), as for the variables `TDTC` and `CPDTC` of the
  ntuple of `jtjob` (tracks and clusters together).

The BOS file is read from the Fortran unit 2. A Fortran runtime opens an unconnected unit as the file `fort.2`: the
program makes that file in the working directory as a link to the input file and removes it at the end. The byte order of
the file is that of the unit 2 for the runtime (the files of `superv` are big-endian:
`GFORTRAN_CONVERT_UNIT="native;big_endian:2"`, set by `jade_fortran_test` of `JADEConfig.cmake`).

The ntuple `eventshapes` of the output file has the variables `run`, `event`, `ebeam` (GeV), `ntrk` (selected tracks), `ncls`
(selected clusters), `evis` (the sum of the energies of the tracks and the clusters, GeV), `thrust` (1 - T, the thrust of
`QQEVSH`) and `cpar` (the C parameter); the event shapes are -1 for an event with fewer than three particles.

## Many tapes, in parallel

CMake makes two shell scripts in the build directory from the templates `process_file.sh.in` and `run_all.sh.in` (they get
the installation, the program and the environment of the Fortran runtime for the byte order of the files of the compiler):

    build/run_all.sh [-j <jobs>] [-o <output directory>] [-m <merged ROOT file>] [-l <list>] [tape ...]

`run_all.sh` takes a list of data tapes, as files on the command line or as a text file with one tape per line (`-l`; empty
lines and lines that start with `#` are ignored; both can be given), and runs the full chain `fptobos` -> `superv` ->
`eventshapes` for every tape, `-j` tapes at a time (default: the number of processors; `xargs -P`). Every tape is processed by
`process_file.sh` in a directory of its own, `<output directory>/<number>_<name of the tape>` (default `eventshapes_out`),
so that the programs do not disturb each other: the calibration files and the tape are links, the logs of the programs
(`fptobos.log`, `superv.log`, `eventshapes.log`) and the ntuple `eventshapes.root` of the tape are there. The summary lists
the tapes with the numbers of events or `FAILED` with the directory of the logs; a failed tape does not stop the others, and
the exit code is not 0 if any tape failed. With `-m` the ntuples of all the tapes are merged with `hadd` of ROOT.

    build/run_all.sh -j 4 -o out -m out/merged.root /data/jade/run1.tape /data/jade/run2.tape
    build/run_all.sh -j 8 -o out -l tapes.txt

`process_file.sh <tape> <directory>` runs the chain for one tape. The test `EVENTSHAPES_MANY_TAPES` runs `run_all.sh` for two
links to the data tape, two at a time, with the merge.

## Result on the sample tape

The sample tape has 354 events of run 18008 (beam energy 22.1 GeV); 236 of them have at least three particles. The values of
1 - T and of the C parameter agree with those that `jtjob` writes for the same events in the example `root_analysis`
(`Tdtc`, `Cpdtc` of its ntuple) where the selections are the same: for 154 of the 180 events with both values defined
the difference of 1 - T is below 0.02. The other events differ because `jtjob` is run there with `ZE4VMODE` and `PEDRO` and
corrects and rejects clusters that are matched to tracks, which this program does not do.

## Data

The data are not part of the example. `JADE_EXAMPLE_DATA` is the directory with the FPACK tapes and `JADE_EXAMPLE_TAPE`
(default `JAD073/file006`) the tape in it. Without `JADE_EXAMPLE_DATA` the small sample tape of the installed test project
(`<prefix>/share/JADE/test/jadetapes`) is used.
`fptobos` reads the name of the tape in 52 characters (a longer name is cut and the program does not report it), so
the tape is linked into the working directory as `tape`, and the card of `fptobos` names that link. Every step needs the
file of the previous one (`REQUIRED_FILES` of the tests): a step that did not produce its file shows as a failed test.

## Running

    cmake -S eventshapes -B build -DCMAKE_PREFIX_PATH=<install prefix> [-DJADE_EXAMPLE_DATA=<directory with the tapes>]
    cmake --build build        # the program eventshapes
    ctest --test-dir build     # the three steps and the test of the scripts; the result is build/run/eventshapes.root

The compilers, the flags and the number of bits are those of the installation. The example is installed to
`<prefix>/share/JADE/examples/eventshapes` and can be built from there. In ROOT: `eventshapes->Draw("thrust")`.
