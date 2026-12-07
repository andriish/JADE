# Homebrew formulae and bottles for JADE on macOS

`Formula/` holds the Homebrew recipes JADE needs that are not (or not in the right
version) in homebrew-core, and the recipe of the JADE software itself:

| Formula | Version | Origin |
|---|---|---|
| `cernlib` | 2026.11.01.1 | based on the recipe of [davidchall/homebrew-hep](https://github.com/davidchall/homebrew-hep), plus `CMAKE_POLICY_VERSION_MINIMUM=3.5` for CMake 4 |
| `hepmc3` | 3.3.1 | based on the recipe of davidchall/homebrew-hep, updated to the release from the [HepMC3 project page](https://hepmc.web.cern.ch/hepmc/); no Python bindings, no ROOT I/O, examples not built |
| `jade` | 2026.11.0.20261207 | the JADE software: a snapshot of the `master` branch (commit `87d2752`), the counterpart of the RPM `JADE.spec` of [HEPrpms](https://github.com/andriish/HEPrpms) (branch `JADE`); all programs, the static libraries, `share/JADESOFT` (calibration, luminosity table, data files) and the CMake configuration `share/JADE/cmake/JADEConfig.cmake` in one keg (no `-devel` split). Depends on `cernlib` and `hepmc3` of this tap, `gcc`, `root`, `openmotif`, `libx11`, `python@3.14` (for the script `manage_jade_data`) |

The recipes have no `bottle do` block. Bottles are built by
`.github/workflows/homebrew-bottles.yml` on the newest GitHub macOS image and pushed to
GitHub Packages as `ghcr.io/<owner>/jade/<formula>:<pkg_version>-<rebuild>`.
The rebuild number is computed from the SHA-256 of the recipe file
(`bottles.py rebuild`), so:

- changing a recipe (and pushing it) builds and publishes new bottles; a change of `cernlib.rb` or
  `hepmc3.rb` also gives new `jade` bottles (`TAP_DEPS` in `bottles.py`), because JADE links them;
- the `jade` job runs after the `cernlib` and `hepmc3` jobs and installs their bottles first;
- an unchanged recipe is detected on ghcr.io and the workflow does nothing;
- the workflow can also be started by hand (`workflow_dispatch`).

## Installing the JADE software on a Mac

On an ordinary Mac (Apple Silicon) with [Homebrew](https://brew.sh) and the command line tools
(`xcode-select --install`, they provide `git` and `python3`). Only the directory `.github/homebrew`
of the repository is needed, not the sources (the archive of the sources is about 0.5 GB):

```sh
git clone --depth 1 --filter=blob:none --sparse https://github.com/andriish/JADE.git
cd JADE
git sparse-checkout set .github/homebrew
bash .github/homebrew/install.sh jade
```

This installs `cernlib`, `hepmc3` and `jade` from their bottles on GitHub Packages
(`ghcr.io/andriish/jade/cernlib`, `.../hepmc3`, `.../jade`), and the other dependencies (`gcc`,
`root`, `openmotif`, ...) from homebrew-core. The bottles are built on the newest GitHub macOS image
(macOS 27, arm64); on another macOS version or an Intel Mac Homebrew builds the three formulae from
source instead, which takes a long time.

After the installation:

- the programs (`superv`, `mcjade`, `jadez`, `fptobos`, `convert_hepmc_to_jade`, `jtjob`,
  `jade_h2root`, `jadedatainfo`, `manage_jade_data`, ...) are on the `PATH` (`$(brew --prefix)/bin`);
- the calibration files, the luminosity table and the data files of the programs are in
  `$(brew --prefix jade)/share/JADESOFT`, the test suite and the examples in
  `$(brew --prefix jade)/share/JADE`;
- projects that use JADE find it with CMake: `cmake -DCMAKE_PREFIX_PATH=$(brew --prefix jade) ...`
  (`find_package(JADE)`, see `share/JADE/cmake/JADEConfig.cmake`);
- the binary files are big-endian: run the programs with the byte order settings of the test suite,
  e.g. `GFORTRAN_CONVERT_UNIT='big_endian;native:2' superv < card`;
- the event display `jadez` needs an X server: `brew install --cask xquartz`.

A quick check: `cp $(brew --prefix jade)/share/JADESOFT/lumi.dat . && echo "1 30397" | taklumi`
prints the luminosity of all runs.

Update: `git pull` in the clone, then `JADE_REINSTALL=1 bash .github/homebrew/install.sh jade`.
Remove: `brew uninstall jade/hep/jade jade/hep/hepmc3 jade/hep/cernlib`.

## Installing the dependencies only (to build JADE from the repository)

On a Mac with Homebrew (Apple Silicon, standard prefix `/opt/homebrew`), from the root of this repository:

```sh
bash .github/homebrew/install.sh            # cernlib and hepmc3
bash .github/homebrew/install.sh cernlib    # only one
bash .github/homebrew/install.sh jade       # the JADE software (with cernlib and hepmc3)
```

The script creates a local tap `jade/hep` (no git), copies the recipes there, reads the
bottle digests for the current recipe from ghcr.io and writes the `bottle do` block, then
runs `brew install jade/hep/<formula>`. Without a matching bottle (another macOS version,
recipe not yet published) Homebrew builds from source. `JADE_REINSTALL=1` reinstalls
formulae that are already installed; `JADE_BOTTLES_OWNER` selects another GitHub owner.

Notes:

- The packages (`cernlib`, `hepmc3`, `jade`) must be public on GitHub Packages for anonymous download (package
  settings, "Change visibility"), the first time they are pushed.
- A formula with the same name from another tap (e.g. an older `hepmc3` or `cernlib`) must be
  uninstalled first.
- Nothing else is needed from the `davidchall/hep` tap: Pythia8 is `brew install pythia` (homebrew-core).
- After installing, build JADE with `sh jadeinstall.sh --toolchain=GNU-N` (N = version of the
  Homebrew `gcc`); CERNLIB is found in `/opt/homebrew/lib/cernlib/<year>/lib`.
- Bottles are poured with `cellar: :any`, i.e. they expect the standard Homebrew prefix
  (`/opt/homebrew` on Apple Silicon).
