# JADE
Software of the JADE experiment at PETRA (DESY): the reconstruction, the detector simulation and the tools for the analysis of the
archived JADE data and of simulated events.

## Contents

 - [Part 1: Using the JADE software](#part-1-using-the-jade-software)
   - [What the JADE software is](#what-the-jade-software-is)
   - [Installing from pre-built packages (recommended)](#installing-from-pre-built-packages-recommended)
     - [Fedora and CentOS Stream: COPR repository](#fedora-and-centos-stream-copr-repository)
     - [macOS: Homebrew tap andriish/jade](#macos-homebrew-tap-andriishjade)
     - [After the installation](#after-the-installation)
   - [Using the software in a container](#using-the-software-in-a-container)
   - [Developing an analysis](#developing-an-analysis)
   - [Event display](#event-display)
   - [Data catalogue of the tapes](#data-catalogue-of-the-tapes)
 - [Part 2: Development of the JADE software](#part-2-development-of-the-jade-software)
   - [What is needed to build the software](#what-is-needed-to-build-the-software)
   - [Compiling in official containers](#compiling-jade-software-in-official-containers)
   - [Building natively](#building-jade-software-natively)
     - [Supported platforms and toolchains](#supported-platforms-and-toolchains)
     - [Installing the dependencies](#installing-the-dependencies)
     - [Building](#building)
   - [Testing](#testing)
   - [External (non-JADE) codes](#external-non-jade-codes)
   - [Development options](#development-options)

## Part 1: Using the JADE software

### What the JADE software is

 The JADE software is the software of the JADE experiment at PETRA (DESY): legacy Fortran 77 with some C and C++, revived for
 modern systems. It processes the archived JADE data (the data tapes of the CERN Open Data portal) and simulated events:
 - ``fptobos`` converts the raw data tapes to BOS;
 - ``convert_hepmc_to_jade`` converts the events of modern generators, e.g. Pythia8, to the JADE format;
 - ``mcjade`` simulates the detector and ``superv`` reconstructs the events;
 - ``jtjob``, ``jzread`` and ``jade_h2root`` write the ntuples (HBOOK, converted to ROOT);
 - ``jadez`` is the event display, ``manage_jade_data`` the catalogue of the data tapes, and the test suite runs the
   complete chains, which makes it a set of examples as well.

 All this is the **core software**, which is in this repository. The programs and scripts that you write to analyse the ntuples or
 the reconstructed events are the **user analysis**: they are developed outside of this repository, on top of the installed core software
 (``find_package(JADE)``); the repository provides working examples to start from.

 Documentation: the JADE Computing Notes (scanned, in ``doc/`` and on the CERN Open Data portal) and, for the software, the Note 103
 "A Guide to the Resurrected JADE Data and Software".

 There are two ways of working with the software:
 - **using it and developing an analysis (part 1):** install the core software from the pre-built packages (recommended; this works in a container as well),
   then write the analysis starting from the examples;
 - **developing the JADE software itself (part 2):** build it from the sources, test it and change it.

### Installing from pre-built packages (recommended)

 **This is the recommended way to get the core software.** The standard processing of the data and of the simulated events (conversion of the
 tapes, Monte Carlo, reconstruction, ntuples, event display) needs no compilation: the programs, the data files, the libraries and the CMake
 configuration come in pre-built packages, a snapshot of the ``master`` branch (the Homebrew formula pins one commit, so it can be a little behind ``master``).
 Building from the sources is only needed for a platform without packages or to change the core software (part 2).
 The packages are built for:

| Platform | Architectures | Source |
|---|---|---|
| Fedora 45 | ``x86_64``, ``i686``, ``aarch64``, ``s390x`` (big-endian) | COPR ``averbyts/JADE`` (RPM) |
| CentOS Stream / EPEL 9 and 10 | ``x86_64`` | COPR ``averbyts/JADE`` (RPM) |
| macOS 27 | Apple Silicon (``arm64``) | Homebrew tap ``andriish/jade`` (bottles) |

#### Fedora and CentOS Stream: COPR repository

 The COPR repository ``averbyts/JADE`` (https://copr.fedorainfracloud.org/coprs/averbyts/JADE/) has the RPM packages ``JADE``, ``JADE-devel`` and ``cernlib``.
 The other dependencies (ROOT, HepMC3, Motif, ...) come from the distribution (on CentOS Stream from EPEL and CRB).

 - Fedora 45:
    ```
    sudo dnf -y install dnf-plugins-core
    sudo dnf -y copr enable averbyts/JADE
    sudo dnf -y install JADE          # the programs and their data files
    sudo dnf -y install JADE-devel    # static libraries, CMake configuration, test suite and examples: needed to develop an analysis
    ```
 - CentOS Stream 9 and 10:
    ```
    sudo dnf -y install epel-release dnf-plugins-core
    sudo dnf config-manager --set-enabled crb
    sudo dnf -y copr enable averbyts/JADE
    sudo dnf -y install JADE JADE-devel
    ```

 The packages install the programs into ``/usr/bin`` (``superv``, ``mcjade``, ``jadez``, ``fptobos``, ``unpjad``, ``convert_hepmc_to_jade``, ``ze4v``, ``jzread``,
 ``jtjob``, ``jade_h2root``, ``jadedatainfo``, ``manage_jade_data``, the generators, ...) and the calibration files, the luminosity table and the other data files
 into ``/usr/share/JADESOFT``. ``JADE-devel`` adds the static libraries (``/usr/lib64``, ``/usr/lib`` on ``i686``), the CMake configuration
 ``/usr/share/JADE/cmake/JADEConfig.cmake`` and the test suite and the examples in ``/usr/share/JADE``.

 Check the installation. The first command prints the luminosity of all runs; the second runs the test suite on the installed software (the Monte Carlo tests need ``pythia8-devel``):

 ```
 cp /usr/share/JADESOFT/lumi.dat . && echo "1 30397" | taklumi
 cmake -S /usr/share/JADE/test -B jadetest && cmake --build jadetest && (cd jadetest && ctest)
 ```

#### macOS: Homebrew tap andriish/jade

 For macOS on Apple Silicon there is a Homebrew tap, [andriish/homebrew-jade](https://github.com/andriish/homebrew-jade), with the formulae ``jade``
 (the JADE software), ``cernlib`` and ``hepmc3``. The bottles (pre-built packages) are on GitHub Packages (``ghcr.io/andriish/jade/...``) and are built by the workflow
 of the tap. The other dependencies (``gcc``, ``root``, ``openmotif``, ``python@3.14``, ...) come from homebrew-core.

 - Prerequisites: the command line tools of Xcode and [Homebrew](https://brew.sh) in its standard place ``/opt/homebrew`` (skip what is already done):
    ```
    xcode-select --install
    /bin/bash -c "$(curl -fsSL https://raw.githubusercontent.com/Homebrew/install/HEAD/install.sh)"
    ```
 - Installation of the JADE software:
    ```
    brew tap andriish/jade
    brew install andriish/jade/jade
    ```
 - The event display ``jadez`` needs an X server:
    ```
    brew install --cask xquartz
    ```
 - Check the installation. The first command prints the luminosity of all runs; the second runs the test suite on the installed software (the Monte Carlo tests need Pythia8):
    ```
    cp $(brew --prefix jade)/share/JADESOFT/lumi.dat . && echo "1 30397" | taklumi
    brew install pythia
    cmake -S $(brew --prefix jade)/share/JADE/test -B jadetest -DCMAKE_PREFIX_PATH=$(brew --prefix jade) && cmake --build jadetest && (cd jadetest && ctest)
    ```
 - Update and removal:
    ```
    brew update && brew upgrade andriish/jade/jade
    brew uninstall jade hepmc3 cernlib
    ```

 The formulae install the programs into ``$(brew --prefix)/bin``, the data files into ``$(brew --prefix jade)/share/JADESOFT``, and the static libraries, the CMake
 configuration (``$(brew --prefix jade)/share/JADE/cmake/JADEConfig.cmake``; use ``-DCMAKE_PREFIX_PATH=$(brew --prefix jade)``), the test suite and the examples
 into ``$(brew --prefix jade)/share/JADE``. The bottles are built on the newest macOS of GitHub (macOS 27, Apple Silicon). On another macOS version, or on an Intel Mac,
 Homebrew builds the formulae from source: on the GitHub machines cernlib takes about 15 minutes, hepmc3 one minute and jade about 10 minutes, plus the installation of ``gcc`` and ``root``
 if they are missing. See the README of the tap for details.

#### After the installation

 The binary data files of JADE are big-endian: run the programs with the byte order settings used by the test suite, e.g.
 ``GFORTRAN_CONVERT_UNIT='big_endian;native:2' superv < card``. To write an analysis see "Developing an analysis".

### Using the software in a container

 No special JADE container is needed: take an ordinary container (or virtual machine) of Fedora 45 or CentOS Stream 9 or 10 and install the packages in it as described above.
 The JADE images of the continuous integration (``ghcr.io/andriish/fedora45x86_64_gnu``, ``fedora45x86_64i686_gnu`` and ``fedora45aarch64_gnu``, built from the ``Dockerfile_*`` files
 of this repository; the list is at https://github.com/andriish?tab=packages&repo_name=JADE) already have all the dependencies (the compilers, ROOT, HepMC3, CERNLIB, X11, Motif and the tools of the tests),
 so that only the packages have to be installed in them. Building the software in these images is described in part 2.

### Developing an analysis

 With the core software installed the analysis needs no build of the core software. The user analysis is a separate project with its own sources that uses the installed software;
 it is not part of this repository and should not be developed inside it. You need:
 - the installed core software (the programs and ``JADEConfig.cmake``; on Fedora and CentOS Stream the package ``JADE-devel``);
 - ``cmake`` (3.10 or higher) and a compiler: a C++ compiler and ROOT 6 for the ntuple route, a Fortran compiler for the Fortran route;
 - data: the archived tapes of the CERN Open Data portal (record 26999, https://opendata.cern.ch/record/26999; the files are
   ``root://eospublic.cern.ch//eos/opendata/jade/datasets/jadetapes/JADnnn/fileNNN`` in the FPACK tape format, which ``fptobos`` converts to BOS; what is on them is in the "Data catalogue of the tapes"),
   the small sample tape of the installed test project, or simulated events (a generator such as Pythia8, then ``convert_hepmc_to_jade`` and ``mcjade``).

 There are two usual routes:
 - **Ntuples and ROOT** (the usual one): ``jtjob`` (QCD observables) or ``jzread`` (general event variables) write HBOOK ntuples from the reconstructed events,
   ``jade_h2root`` converts them to ROOT files, and the analysis is a ROOT macro or a C++ program (a ``TSelector``) on them.
 - **Fortran on the reconstructed events**: the BOS file written by ``superv`` is read with the routines of the BOS library, and the analysis is a Fortran program linked with the installed libraries.

 Both can be CMake projects (as the examples are) that find the software with ``find_package(JADE)`` (with Homebrew add ``-DCMAKE_PREFIX_PATH=$(brew --prefix jade)``). It gives the imported
 targets ``JADE::<name>`` of the installed programs and libraries and the compilers, flags and byte order settings of the installation.

 **Examples.** The directory ``examples/`` has two complete examples, each with its own cards and README: ``examples/k0s`` (``fptobos`` -> ``superv`` -> a Fortran analysis of K0S -> pi+ pi-) and
 ``examples/root_analysis`` (``fptobos`` -> ``superv`` -> ``ze4v`` -> ``jzread`` -> ``jtjob`` -> ``jade_h2root`` -> a ROOT analysis of the thrust and the energies).
 They are installed with the software (``/usr/share/JADE/examples`` on Fedora and CentOS Stream, ``$(brew --prefix jade)/share/JADE/examples`` on macOS). Copy one as the start of
 your analysis and build it against the installed software, e.g. the ROOT one on Fedora and CentOS Stream:

 ```
 cp -r /usr/share/JADE/examples myanalysis
 cmake -S myanalysis/root_analysis -B build -DJADE_EXAMPLE_DATA=<directory with the tapes>
 cmake --build build && ctest --test-dir build      # the results are in build/run (ctest --test-dir needs CMake 3.20 or higher)
 ```
 and on macOS:

 ```
 cp -r $(brew --prefix jade)/share/JADE/examples myanalysis
 cmake -S myanalysis/root_analysis -B build -DCMAKE_PREFIX_PATH=$(brew --prefix jade) -DJADE_EXAMPLE_DATA=<directory with the tapes>
 cmake --build build && ctest --test-dir build      # the results are in build/run
 ```
 Without ``JADE_EXAMPLE_DATA`` the examples use the small sample tape of the installed test project. More examples are the steering cards and scripts of the test suite
 (``test/cards`` and ``test/src`` in the repository, installed to ``share/JADE/test``), which run the complete chains for real data and for simulated events
 (Pythia8 -> ``convert_hepmc_to_jade`` -> ``mcjade`` -> ``superv``).

### Event display

 The interactive event display ``jadez`` is installed with the software. It needs an X server: XQuartz on macOS, the display of the desktop or a virtual one on Linux.
 Its graphics, the fixes made for it and its tests are described in ``doc/EventDisplay.md``.

#### Displaying the events of a tape file

 ``jadez`` reads BOS files, not the FPACK tape files of the Open Data portal, so a tape file is first converted with ``fptobos``. The display reads its
 input, the calibration file ``F11LHO.AUPDAT1`` and the help file ``F22BOW.HELP.DATASET`` from the working directory. With the packages installed
 (``JADESOFT=/usr/share/JADESOFT`` on Fedora and CentOS Stream, ``JADESOFT=$(brew --prefix jade)/share/JADESOFT`` on macOS):

 ```
 mkdir display && cd display
 JADESOFT=/usr/share/JADESOFT
 cp $JADESOFT/F22BOW.HELP.DATASET .
 cp $JADESOFT/cal/aupdat1.b F11LHO.AUPDAT1
 ln -s /path/to/JAD073/file006 tape            # fptobos reads the name of the tape in 52 characters: use a short link
 printf '         1   1000000         0         0         0         0         1\ntape\nfile006.bos\n' > fptobos.card
 GFORTRAN_CONVERT_UNIT=native fptobos < fptobos.card
 GFORTRAN_CONVERT_UNIT='big_endian;native:2' jadez
 ```
 The first field of the card of ``fptobos`` (``1``) swaps the bytes of the words of the tape, which is right for a little-endian machine (x86_64, aarch64, Apple Silicon);
 on a big-endian machine (s390x) use ``0``. The second and the third line of the card are the tape and the BOS file to write; the number ``1000000`` is the maximum number of records.

 ``jadez`` asks for the name of the dataset: type ``file006.bos``, press ``<ENTER>`` at the question about the calibration file to take ``F11LHO.AUPDAT1``, and give the commands:
 - ``MENU`` and ``HELP`` list the commands; ``STAT`` lists the display flags that ``OPT n`` toggles;
 - ``RB``, ``RA``, ``RC``, ``ZXB`` and others draw the views of the detector, the hits and the tracks; ``H`` writes the picture to a PostScript file ``JADE.nnn.ps`` in the working directory;
 - ``N`` reads the next event, ``N5`` the fifth one after the current event, ``N-1`` the previous one; ``FIND run event`` finds an event by its run and event numbers (only forward in the file);
 - ``END`` ends the session. Always end with ``END``: the end of the input (Ctrl-D) makes the program crash.

 The tracks are drawn if the event has them. The tapes that were reduced (the processing stages are in the catalogue of the tapes) contain the reconstructed tracks (``PATR``) and the lead glass clusters (``LGCL``);
 the events of the raw tapes have only the detector hits. To have tracks for them, reconstruct the file with ``superv`` first and open its output file in ``jadez`` (as the tests ``JADEZ_*`` do with the file written by ``superv``).
 The files of the tapes that hold a given run, and what is on them, can be found with ``manage_jade_data`` (see "Data catalogue of the tapes").

### Data catalogue of the tapes

 The directory ``datacatalog/`` has the catalogue of the archived JADE data tapes (the files ``JADnnn/fileNNN`` of the CERN Open Data record 26999, about 620 GB, not part of the repository):
 an SQLite database (made locally, not committed) with the runs, the numbers of events, the beam energies, the dates and the selections of all 2863 tape files (tables ``files``, ``runs``,
 ``tapes`` and ``selections``), and the tools that made it:
 - ``jadedatainfo`` reads every tape file once (``ze4vdatainfo`` does the same for the file with events in the compressed ZE4V format); both are installed with the software and used by the tests;
 - ``manage_jade_data`` (a Python script, installed with the software) loads the result, derives the tapes and the selections, prints an overview and writes the dataset records of the Open Data portal.

 The tools need Python 3 with ``sqlite3`` (a dependency of the packages); reading the database does not need the JADE software. The layout of the tables, the commands and the way to query the
 database are in ``datacatalog/README.md``; the facts about the tapes found with it (the years and the energies, the overlaps of the tapes, the event counts) are in ``AGENTS.md``.

## Part 2: Development of the JADE software

 The core software is built from the sources only if there is no package for your platform, if you want to test it with other
 compilers, or if you change it (the reconstruction, the simulation, the converters). The user analysis does not need it.

### What is needed to build the software

 To build the JADE software, the following dependencies should be satisfied:

 - C++ compiler with C++11 standard support
 - Fortran compiler
 - ``ROOT6`` (> 6.10, recommended)
 - ``cmake`` (3.10 or higher; a higher version may be required by the used ROOT version)
 - ``HepMC3`` with development packages (> 3.2)
 - Lapack with development packages
 - X11 (including ``libXt``) or XQuartz libraries with development packages
 - Motif with development packages (e.g. ``motif-devel``), for the event display ``jadez``
 - ``Pythia8`` with development packages, for the Monte Carlo tests (only needed for ``jadetest.sh``)
 - ``gengetopt`` (optional, the generated ``cmdline.c/h`` of ``convert`` are included)
 - bash-compatible shell
 - ``cernlib`` (> 2022, recommended)
 - ``make``
 - ``git``
 - ``Python 3`` (the interpreter is needed to build the part ``datacatalog``: it installs the script ``manage_jade_data``), with its module ``sqlite3`` (part of Python) when the script runs; the ``sqlite3`` program is optional (to look into the database by hand)

 Because of certain ``cernlib`` limitations on 64-bit platforms, the 32-bit builds (i686 on x86_64) are the best tested
 configuration of the JADE software. The 64-bit builds pass all the tests as well.
 It is recommended to use one of these configurations, or to work in an official container (see "Compiling JADE software in official containers" below).
 See the available pre-built images for ``x86_64`` and ``aarch64`` here: ``https://github.com/andriish?tab=packages&repo_name=JADE``

### Compiling JADE software in official containers

 The official images of the continuous integration have the compilers and all the dependencies; the software is built in them with ``jadeinstall.sh``.
 The installation goes to the directory ``installed<toolchain><bits>`` of the cloned repository, which the container shares with the host, so it stays after the container is stopped.

  - For Linux ``x86_64`` hosts

    - Install docker, podman, or apptainer.

    - Clone the repository and go into it (the container mounts the current directory):
      ```
      $ git clone https://github.com/andriish/JADE
      $ cd JADE
      ```

    - Running the container and attaching to it (now you are working inside a different environment where the software packages and workflows are cut out for the application):

      ```
      $ docker run -dit --name jade_soft -v $(pwd):/home ghcr.io/andriish/fedora45x86_64i686_gnu
      $ docker attach jade_soft
      $ cd /home
      ```
      The first command will run the container, the second will start a shell in the container and the third goes into the repository.
      The container execution can be monitored in the docker-desktop application.

    - For 64-bit builds use the image ``ghcr.io/andriish/fedora45x86_64_gnu`` and ``sh jadeinstall.sh --bits=64`` / ``sh jadetest.sh --bits=64``.
      The Dockerfiles are ``Dockerfile_fedora45x86_64i686_gnu`` (32-bit) and ``Dockerfile_fedora45x86_64_gnu`` (64-bit); they also
      contain the tools needed to run the tests (``ctest``, ``bash``, ``valgrind``, a virtual X server ``xvfb-run`` for the event display tests,
      Python with Pillow and ghostscript).
    - On aarch64 (64-bit ARM) use the image ``ghcr.io/andriish/fedora45aarch64_gnu`` (``Dockerfile_fedora45aarch64_gnu``, built by
      ``.github/workflows/fedora45aarch64_gnu.yml`` on an ARM runner) with the same ``--bits=64`` commands. 32-bit builds are only possible on x86.

    - Installing the JADE software and running some tests (this has to be done inside the attached container):
      ```
      $ sh jadeinstall.sh --bits=32
      $ sh jadetest.sh --bits=32
      ```

  - For Apple Silicon hosts

    - Install Docker desktop from ```https://www.docker.com/products/docker-desktop/```

    - In the terminal, navigate to a folder where the program should be installed (using: ```cd path/to/folder```):
    - Clone the JADE repository: ```git clone https://github.com/andriish/JADE```
      - If the git package is not installed: ```brew install git```
      - If homebrew is not installed: ```/bin/bash -c "$(curl -fsSL https://raw.githubusercontent.com/Homebrew/install/HEAD/install.sh)"```

    - Running the container and attaching to it (now you are working inside a different environment where the software packages and workflows are cut out for the application).
      The list of containers can be found here: ```https://github.com/andriish?tab=packages&repo_name=JADE```
      The container includes all required dependencies. Two options are possible:

      - Native (fast, 64-bit only): the ``aarch64`` image
        ```
        $ docker run -dit --name jade_soft -v $(pwd):/home ghcr.io/andriish/fedora45aarch64_gnu
        $ docker attach jade_soft
        ```
        and then ``sh jadeinstall.sh --bits=64`` and ``sh jadetest.sh --bits=64`` inside the container.

      - Emulated ``x86_64`` (slow, supports 32-bit builds): the ``x86_64`` image run with ``--platform linux/amd64``
        ```
        $ docker run -dit --platform linux/amd64 --name jade_soft -v $(pwd):/home ghcr.io/andriish/fedora45x86_64i686_gnu
        $ docker attach jade_soft
        ```
        and then ``sh jadeinstall.sh --bits=32`` and ``sh jadetest.sh --bits=32`` inside the container.

      The first command will run the container and the second will start a shell in the container.
      The container execution can be monitored in the docker-desktop application.

### Building JADE software natively

#### Supported platforms and toolchains

 Supported platforms/toolchains (tested in CI):

  - CentOS Stream 9 and 10 x86_64 with **GNU** compilers
  - Fedora 45 (the official containers) x86_64, i686 on x86_64 and aarch64 with **GNU** compilers
  - macOS 27 on Apple Silicon (arm64) with **GNU** compilers (Homebrew ``gcc-16``/``gfortran-16``, ``--toolchain=GNU-16``)
  - Fedora 45 s390x (big-endian, emulated with QEMU, on request) with **GNU** compilers

 Tested by hand on Fedora 45 (all tests pass), but not in CI:

  - Fedora 45 x86_64 with **Intel** compilers (oneAPI icx/icpx/ifx 2026.2)
  - Fedora 45 x86_64 with **NVidia** HPC SDK compilers (nvfortran 26.11); the needed fixes are in the ``nvidia`` branch and are not yet in ``master``

 It should be possible to compile the software with the following platforms/toolchains, but this was not tested:

  - MacOSX 10.15+ x86_64 with **GNU** gfortran and XCode
  - MacOSX 10.15+ x86_64 with **Intel** compilers
  - CentOS Stream 9 i686 on x86_64 with **GNU** compilers
  - CentOS Stream 9 and 10 ppc64le with **GNU** compilers
  - CentOS Stream 9 and 10 x86_64 with **SUN** compilers

  However, some of the untested combinations above may produce executables that would crash at runtime or
  would not be able to read the input files in different endianness.

 The **NAG**, **XL** and **SUN** toolchains (see below) in particular might have problems: they may fail to compile the legacy code
 or to read the data in different endianness.

  Below are some remarks about other platforms and Fortran compilers that could be potentially used.
  None of them is tested, and their usage is intended for the debug purposes only.

   - Linux x86_64 with **NAG** Fortran and gcc
      nagfor 7.0 compiler will not accept the old style-init. The earlier versions seem to be fine.
   - MacOSX 10.15+ x86_64/arm64 with **NAG** Fortran and XCode
      nagfor 7.0 compiler will not accept the old style-init. These options have not been tested yet.
   - Linux ppc64le with IBM **XL** compilers
      Newest xlf will not accept the jumps inside loops, so it might have problems.
   - MacOSX 10.15+ x86_64 with **PGI** (NVidia) compilers
      Not tested. On Linux the NVIDIA toolchain works, the runtime endianness is set with ``FORT_CONVERT_UNIT``.
   - CentOS Stream 9 and 10 x86_64 with **SUN** (Oracle) compilers
      The **SUN** toolchain should work, but it has not been tested for years and might have problems.

 Note: CentOS 7 and CentOS 8 are phased out (end of life). They are no longer tested in CI and are no longer supported.

#### Installing the dependencies

   - For CentOS Stream 9 and 10 the dependencies are in the default, CRB and EPEL repositories,
     and CERNLIB is in the COPR repository ``averbyts/JADE`` (this is what the CI images do, see ``Dockerfile_centos9x86_64_gnu`` and ``Dockerfile_centos10x86_64_gnu``)
     ```
     yum -y install epel-release dnf-plugins-core
     dnf config-manager --set-enabled crb
     yum -y install  gcc gcc-c++ gcc-gfortran make git which cmake cmake-data cmake-filesystem
     yum -y install  HepMC3*
     yum -y install  lapack-static  lapack-devel lapack  gengetopt  blas-devel blas atlas-devel atlas  openblas-devel openblas openblas-serial64 openblas-threads  --skip-broken
     yum -y install  libX11-devel libX11  libXmu-devel libXmu libXau-devel libXau libXcursor-devel
     yum -y install  libXcursor  libSM-devel libSM libICE libICE-devel libXext-devel libXext
     yum -y install  libXt-devel motif-devel --skip-broken
     yum -y install  root-*6* --exclude=*doc* --exclude=*debug* --skip-broken
     dnf -y copr enable averbyts/JADE
     yum -y install  cernlib*
     yum -y install  python3 sqlite     # manage_jade_data of the data catalogue (datacatalog/)
     ```
   - For MacOSX the XCode and homebrew should be installed (see above). Most dependencies are in the homebrew default repository,
     ``cernlib`` and ``hepmc3`` come from the Homebrew tap ``andriish/jade`` (https://github.com/andriish/homebrew-jade):
     ```
     xcode-select --install
     brew install coreutils gcc cmake gengetopt wget root openmotif libx11
     brew install --cask xquartz
     brew install python sqlite     # manage_jade_data of the data catalogue (datacatalog/); the sqlite3 program is also part of macOS
     brew tap andriish/jade
     brew install andriish/jade/cernlib andriish/jade/hepmc3
     ```
     The last command uses the prebuilt bottles for Apple Silicon (otherwise Homebrew builds from source). Use ``--toolchain=GNU-N`` with the major
     version of the installed ``gcc``, the plain ``GNU`` toolchain does not set the compilers on macOS. The version and the build are:
     ```
     GCCV=$(brew list --versions gcc | awk '{print int($2)}')
     sh jadeinstall.sh --toolchain=GNU-$GCCV
     ```
     ROOT and Motif (``openmotif``, needed only for the event display ``jadez``) are installed by the first command.
     The git and LAPACK should be preinstalled on the newest MacOS.
     Pythia8 (``brew install pythia``) is only needed for the tests, see "Testing". Run the build command from the cloned repository (see "Building").

#### Building

- Clone the repository using git
     ``git clone https://github.com/andriish/JADE``

- Run the build script inside the repository:
    `` sh jadeinstall.sh ``
    The software will be installed to the ``installed<toolchain><bits>`` directory, e.g. ``installedGNU64``.
    To change the location run ``sh jadeinstall.sh --prefix=/full/path/to/desired/location``
    (the toolchain name and the number of bits are appended to the prefix as well).
    The word size can be selected with ``--bits=32`` or ``--bits=64`` (the default is the one of the host).
    Remember the values of ``--prefix``, ``--toolchain`` and ``--bits`` used here: ``jadetest.sh`` has to be run with the same ones.

    By default the GNU compilers are used. The other toolchains are selected with the ``--toolchain`` flag, e.g.
     ``sh jadeinstall.sh --prefix=/full/path/to/desired/location --toolchain=Intel``
    The supported values for this flag are:

     - **GNU** (also **GNU-11** to **GNU-16** for the compilers of that version, on macOS ``gcc-N``/``gfortran-N`` from homebrew)
     - **Intel** (oneAPI ``icx``/``icpx``/``ifx``, no fallback to GNU)
     - **PGI** (the NVIDIA HPC SDK: ``nvc``/``nvc++``/``nvfortran``)
     - **XL** (might have problems)
     - **NAG** (might have problems)
     - **SUN** (might have problems)

``jadeinstall.sh`` only translates these options for the top-level ``CMakeLists.txt``, which is one CMake project
with the parts ``jadesoft``, ``convert``, ``jtuple``, ``fptobos``, ``h2root`` and ``datacatalog`` as subdirectories. It can be used
directly:

    cmake -S . -B buildGNU64 -DJADE_TOOLCHAIN=GNU -DJADE_BITS=64 -DCMAKE_INSTALL_PREFIX=/full/path/to/desired/location
    cmake --build buildGNU64 --parallel
    cmake --install buildGNU64

(the default prefix is ``installed<toolchain><bits>`` in the source directory; ``-DJADE_BUILD_CONVERT=OFF``,
``-DJADE_BUILD_JTUPLE=OFF``, ``-DJADE_BUILD_FPTOBOS=OFF`` and ``-DJADE_BUILD_H2ROOT=OFF`` leave out parts).
The installation contains ``share/JADE/cmake/JADEConfig.cmake``: ``find_package(JADE)`` gives the imported targets
``JADE::<name>`` of all installed executables and libraries and the variables ``JADE_BIN_DIR``, ``JADE_LIB_DIR``,
``JADE_DATA_DIR``, ``JADE_TOOLCHAIN``, ``JADE_BITS``, ``JADE_<lang>_COMPILER``, ``JADE_EXECUTABLES``, ``JADE_LIBRARIES``, ...

``jadeinstall.sh`` builds in the directory ``build<toolchain><bits>`` (e.g. ``buildGNU64``) of the repository. The tests (``jadetest.sh``) run in
``build<toolchain><bits>/test``, where the files that they write are left, among them the ``.root`` files made from the data.

### Testing

The test suite of the installed pre-built software is run with the commands given in the installation sections above (the
suite is installed to ``share/JADE/test``). The description below is for the build from the sources.

The tests are the CMake project ``test/``. It uses the installed JADE software through its ``JADEConfig.cmake`` (the toolchain,
the bits and the compilers are those of the installation):

    cmake -S test -B buildGNU64/test -DCMAKE_PREFIX_PATH=<install prefix>
    cmake --build buildGNU64/test --parallel 2
    cd buildGNU64/test && ctest --timeout 200 --output-on-failure

``-DJADE_FAIL_ON_SKIP=ON`` (or the environment variable ``JADE_FAIL_ON_SKIP=1``) makes skipped tests (no X display, ...) fail,
``-DJADE_TEST_TIMEOUT_FACTOR=N`` multiplies the time limits. ``jadetest.sh`` does the same with the options of ``jadeinstall.sh``.

To run some simple tests:

 - Install the dependencies
   - For CentOS Stream 9 and 10 the dependencies are in the EPEL repository
     ```
     yum -y install pythia8-devel pythia8 pythia8-data
     ```
     Optional: the tests of the event display need a virtual X server and tools to check the pictures
     (``yum -y install xorg-x11-server-Xvfb python3 python3-pillow ghostscript``); without ``xvfb-run`` these
     tests are skipped. The ``H2ROOT_*`` and ``ROOT_ANALYSIS_*`` tests need ``jade_h2root`` (see below)
     and are skipped without it. The memory-check tests run only if ``valgrind`` is installed (``yum -y install valgrind``).
   - For MacOSX Pythia8 is in the homebrew default repository
     ```
     brew install pythia
     ```

 - ``jade_h2root``: the tests convert the HBOOK files into ROOT files with ``h2root``. The ``h2root`` of ROOT 6.40.04 (package ``root-hbook``)
   crashes with a segmentation fault on 64-bit machines (it truncates the address of its ntuple buffer to 32 bits).
   Therefore the repository contains a copy of the fixed sources (``h2root/``, see ``h2root/README.md``) that ``jadeinstall.sh`` builds and installs as ``jade_h2root``;
   the tests prefer it, and ``root-hbook`` is not needed. Without ``jade_h2root`` (and without a working ``h2root`` in ``PATH``) the tests are skipped.

 - Run the ``jadetest.sh`` script with exactly the same ``--prefix``, ``--toolchain`` and ``--bits`` options as the ``jadeinstall.sh`` script
   was run with, e.g.
   ``sh jadeinstall.sh --prefix=/full/path --toolchain=Intel --bits=64`` followed by ``sh jadetest.sh --prefix=/full/path --toolchain=Intel --bits=64``.
   The script looks for the software in ``<prefix><toolchain><bits>``, so with different options it will not find the installed software
   (or will test a different build). If an option was omitted for the installation, omit it here as well.
   The script will run several sequential tests in the `test` directory and returns the exit status of ``ctest``.


### External (non-JADE) codes

The JADE experiment code itself is in ``jadesoft/src*``, ``main*``, ``job*``, ``cal``. The following codes
are written by others and are either used as external dependencies or included in the repository.

#### Dependencies installed separately

| Code | Used for | Link |
|---|---|---|
| CERNLIB (packlib, kernlib, mathlib, HIGZ/``libgrafX11``) | Required: HBOOK, HIGZ graphics of the event display ``jadez`` | https://cernlib.web.cern.ch/ |
| ROOT 6 | ``jtuple``, ``h2root``, analysis tests | https://root.cern |
| HepMC3 | Event record read by ``convert`` and written by the tests | https://gitlab.cern.ch/hepmc/HepMC3 |
| Pythia 8 | Generation of the MC test events | https://pythia.org |
| LAPACK / BLAS | Linear algebra | https://www.netlib.org/lapack/ |
| X11, Motif | Graphics libraries | https://www.x.org, https://motif.ics.com |
| gengetopt | Generates the command line parser of ``convert`` (optional, ``cmdline.c/h`` are included) | https://www.gnu.org/software/gengetopt/ |
| SQLite 3 (the ``sqlite3`` module of Python 3, the ``sqlite3`` program), Python 3 | The data catalogue of the tapes in ``datacatalog/``: the script ``manage_jade_data`` (installed with the software; the interpreter is needed to build it, ``sqlite3`` to run it) | https://www.sqlite.org |
| Xvfb, Python 3 + Pillow, Ghostscript | Virtual display, picture conversion and checks in the display tests | https://www.x.org/releases/X11R7.7/doc/man/man1/Xvfb.1.xhtml, https://python-pillow.org, https://ghostscript.com |

#### Codes included in the repository

| Location | Code | Origin / link |
|---|---|---|
| ``convert/src/AtlasPID.h`` | AtlasPID (PDG ID utilities, PDG 2022 numbering) | Andrii Verbytskyi, https://gitlab.cern.ch/averbyts/atlaspid |
| ``convert/cmdline.c``, ``cmdline.h`` | Output of gengetopt 2.23 from ``cmdline.ggo`` | https://www.gnu.org/software/gengetopt/ |
| ``test/src/fjcore/`` | fjcore, the core of FastJet 3.5.3 | https://fastjet.fr |
| ``h2root/`` | ``h2root.cxx`` and the minicern Fortran/C sources of the ROOT branch ``v6-40-00-patches`` (contain the 64 bit fix, ``h2root/README.md``) | https://github.com/root-project/root (``main/src/h2root.cxx``, ``misc/minicern``) |
| ``jadesoft/util*/mcgen/src/`` | Monte Carlo generators used for historic JADE productions: JETSET 6.3 / 7.4 (``jetset63*.f``, ``jt74opal.f``), PYTHIA 5.7 (``pythia5722.f``, ``pystfu.f``, ``pymaxi.f``), HERWIG 5.8 / 5.9 (``herwig58d.f``, ``herwig59.f``), ARIADNE 4.08 (``ariadne408.f``), COJETS 6.23 (``coj623d.f``), the PX and CKERN jet clustering packages (``px113.f``, ``px114.f``, ``ckern104.f``, ``ckern105.f``) | https://www.lund.tp.se/ (Lund MC: JETSET, PYTHIA, ARIADNE), https://herwig.hepforge.org (HERWIG); original CMZ/CAR sources are kept in ``util/mcgen/src`` |
| ``jadesoft/util/Rbin/``, ``Pbin/`` ``fsplit.c`` | ``fsplit`` Fortran file splitter, University of California (BSD licence) | https://www.freebsd.org |
| ``jadesoft/src*/grafix/ellips.f``, ``disaxi.f`` | Mortran/Sheltran-generated sources carrying the "Copyright Stanford Mortran 3.1" notice | https://www.slac.stanford.edu |

Individual files keep the licence and author notices they came with; check the file headers before reusing them.
The reference pictures in ``doc/eventdisplayreferences/`` and the notes in ``doc/`` are historic JADE material.

### Development options

 The options of the top-level CMake project are given with ``-D<name>=<value>`` to ``cmake``; ``jadeinstall.sh`` and ``jadetest.sh`` set the ones of the first group from
 their command line options (``--toolchain``, ``--bits``, ``--prefix``, ``--timeout-factor``).

 | Option | Default | Meaning |
 |---|---|---|
 | ``JADE_TOOLCHAIN`` | ``GNU`` | The compilers: ``GNU``, ``GNU-11`` to ``GNU-16`` (the compilers of that version), ``Intel``, ``PGI`` (NVIDIA HPC SDK), ``XL``, ``NAG``, ``SUN`` (``--toolchain``) |
 | ``JADE_BITS`` | the word size of the host | ``32`` or ``64`` (``--bits``); ``JADE_FORCE_32`` is set from it and should not be set by hand |
 | ``CMAKE_INSTALL_PREFIX`` | ``installed<toolchain><bits>`` in the source directory | The installation directory (``--prefix`` of the scripts) |
 | ``JADE_PREFIX_BASE`` | not set | The prefix is ``<JADE_PREFIX_BASE><toolchain><bits>``: the meaning of ``--prefix`` of ``jadeinstall.sh`` |
 | ``JADE_OLD_MC`` | ``ON`` | Compile the executables of the old Monte Carlo generators of the historic productions |
 | ``JADE_FPE`` | ``OFF`` | Trap floating point exceptions (the old code handles bit patterns as reals, so it is off by default) |
 | ``JADE_CAL_DIR_NAME`` | ``cal2026`` on little-endian, ``cal`` on big-endian hosts | The calibration files that are installed (see "Conventions" in ``AGENTS.md``): ``cal`` has the binary files of a big-endian machine, ``cal2026`` the same converted for little-endian hosts |
 | ``JADE_BUILD_CONVERT`` | ``ON`` | Build ``convert_hepmc_to_jade`` (needs HepMC3) |
 | ``JADE_BUILD_JTUPLE`` | ``ON`` | Build ``jtjob``, ``jzread`` and the other ntuple programs (need ROOT) |
 | ``JADE_BUILD_FPTOBOS`` | ``ON`` | Build ``fptobos`` and ``unpjad`` |
 | ``JADE_BUILD_H2ROOT`` | ``ON`` | Build ``jade_h2root`` (``h2root`` with the 64-bit fix) |
 | ``JADE_BUILD_DATACATALOG`` | ``ON`` | Build ``jadedatainfo``, ``ze4vdatainfo`` and install ``manage_jade_data`` |
 | ``JADE_CXX_STANDARD`` | ``14`` | The C++ standard of the C++ programs |
 | ``PYTHIA8_ROOT_DIR`` | not set | Where to look for Pythia8 (CMake or environment variable); needed for the Monte Carlo tests when Pythia8 is not in a standard place |

 The test project (``test/``, ``jadetest.sh``) and the examples (``examples/``) have their own options:

 | Option | Default | Meaning |
 |---|---|---|
 | ``CMAKE_PREFIX_PATH`` | | The installation that the tests and the examples use (``find_package(JADE)``) |
 | ``JADE_FAIL_ON_SKIP`` | ``OFF`` | Skipped tests (no X display, no Pythia8, ...) count as failures; the environment variable ``JADE_FAIL_ON_SKIP=1`` does the same |
 | ``JADE_TEST_TIMEOUT_FACTOR`` | ``1`` | Multiplies the time limits of the tests (``--timeout-factor=N`` of ``jadetest.sh``; 20 for slow machines, e.g. s390x under QEMU) |
 | ``JADE_EXAMPLE_DATA``, ``JADE_EXAMPLE_TAPE`` | the sample tape of the test project, ``JAD073/file006`` | The directory with the FPACK tapes and the tape in it, for the examples ``k0s`` and ``root_analysis`` |

 Environment variables of the tests: ``JADEZ_TEST_DISPLAY`` (the X display for the display tests when ``xvfb-run`` is not installed), ``GFORTRAN_CONVERT_UNIT`` (the byte order of the files,
 set by the tests; ``F_UFMTENDIAN`` for Intel and ``FORT_CONVERT_UNIT`` for NVIDIA). The CMake variables of the installed ``JADEConfig.cmake`` (``JADE_BIN_DIR``, ``JADE_DATA_DIR``, ``JADE_TOOLCHAIN``,
 ``JADE_BITS``, ``JADE_BIG_ENDIAN``, ``JADE_H2ROOT``, ...) are described in the file itself; ``JADE_NO_TARGETS`` makes it define only the variables and the macros, usable before ``project()``.
