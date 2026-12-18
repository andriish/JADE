# Example: event shapes of the JADE events in a ROOT ntuple, with a program in C++: the chain fptobos -> superv -> eventshapes.
#   fptobos converts the tape to the BOS format, superv reconstructs the events, eventshapes (eventshapes.cc, C++) reads the
#   BOS file with the BOS library of the JADE software, makes the tracks and the clusters of the lead glass of every event
#   as jtjob does, calculates the event shapes 1-T (thrust) and C parameter with the routine QQEVSH of jtuple, and writes a
#   ROOT ntuple (eventshapes.root). The programs read their cards from the standard input, in the directory <build>/run.
#
#   cmake -S examples/eventshapes -B build -DCMAKE_PREFIX_PATH=<install prefix> [-DJADE_EXAMPLE_DATA=<directory with the tapes>]
#   cmake --build build            # eventshapes
#   ctest --test-dir build         # the chain, the result is build/run/eventshapes.root
#
# Many tapes: the script build/run_all.sh runs the chain for a list of tapes, many at a time (see README.md):
#   build/run_all.sh -j 4 -o out -m out/merged.root tape1 tape2 tape3 ...
#
# The data are not part of the example: JADE_EXAMPLE_DATA is the directory with the FPACK tapes (default: the sample
# data of the installed test project, JADE_TEST_DIR/jadetapes), JADE_EXAMPLE_TAPE the tape in it. The package JADE is
# required: the compilers, the flags and the number of bits are those of the installation (JADEConfig.cmake).
cmake_minimum_required(VERSION 3.24)
set(JADE_NO_TARGETS ON)
find_package(JADE 2000.0.0 CONFIG REQUIRED)
unset(JADE_NO_TARGETS)
jade_use_toolchain()
project(JADEEVENTSHAPESEXAMPLE Fortran C CXX)
jade_use_flags()
set(CMAKE_CXX_STANDARD 17)
find_package(JADE 2000.0.0 CONFIG REQUIRED)
find_package(ROOT REQUIRED COMPONENTS Core RIO Tree)
enable_testing()

# the data: a directory, not part of the example
set(JADE_EXAMPLE_DATA "${JADE_TEST_DIR}/jadetapes" CACHE PATH "Directory with the data (FPACK tapes)")
set(JADE_EXAMPLE_TAPE "JAD073/file006" CACHE STRING "The tape, relative to JADE_EXAMPLE_DATA")
set(JADE_EXAMPLE_TAPE_PATH "${JADE_EXAMPLE_DATA}/${JADE_EXAMPLE_TAPE}")
if(NOT EXISTS "${JADE_EXAMPLE_TAPE_PATH}")
  message(FATAL_ERROR "The data tape ${JADE_EXAMPLE_TAPE_PATH} does not exist: give the directory with "
                      "-DJADE_EXAMPLE_DATA=<directory> (and -DJADE_EXAMPLE_TAPE=<file in it>)")
endif()
message(STATUS "JADE example eventshapes: data ${JADE_EXAMPLE_TAPE_PATH}")

# The first field of the card of fptobos (IBYTSW) switches the byte swapping of the words of the FPACK file (big-endian
# words) on: right for a little-endian host; on a big-endian host the words must not be swapped.
if(JADE_BIG_ENDIAN)
  set(JADE_IBYTSW_FIELD "         0")
else()
  set(JADE_IBYTSW_FIELD "         1")
endif()

# The analysis program: C++, it calls the Fortran routines of the libraries of JADE (the BOS library, the vertex and the
# momentum of the tracks, the event shapes of jtuple: the library ntuple). The libraries refer to each other and to
# CERNLIB: a link group; the Fortran runtime libraries are needed by the C++ link.
add_executable(eventshapes eventshapes.cc)
jade_link_group(eventshapes ${JADE_CORE_TARGETS} JADE::ntuple ${JADE_CERNLIB_TARGETS})
target_link_libraries(eventshapes PRIVATE ROOT::Core ROOT::RIO ROOT::Tree LAPACK::LAPACK BLAS::BLAS
                      ${CMAKE_Fortran_IMPLICIT_LINK_LIBRARIES})

# the working directory of the chain: the calibration files of the installation and the cards
set(workdir ${CMAKE_CURRENT_BINARY_DIR}/run)
file(MAKE_DIRECTORY ${workdir})
foreach(f aupdat1 aupdat1.b bupdat0 bupdat0.b bupdat1 bupdat1.b)
  configure_file(${JADE_CAL_DIR}/${f} ${workdir}/${f} COPYONLY)
endforeach()
# fptobos reads the name of the tape in 52 characters: the tape is a link with a short name in the working directory
file(REMOVE ${workdir}/tape)
file(CREATE_LINK "${JADE_EXAMPLE_TAPE_PATH}" ${workdir}/tape SYMBOLIC)
configure_file(fptobos.card.in ${workdir}/fptobos.card @ONLY)
configure_file(superv.card ${workdir}/superv.card COPYONLY)

# A step of the chain: the program reads its card from the standard input.
function(jade_example_step name program card depends)
  add_test(NAME ${name} WORKING_DIRECTORY ${workdir} COMMAND sh -c "\"$0\" < \"$1\"" ${program} ${card})
  if(depends)
    set_property(TEST ${name} PROPERTY DEPENDS ${depends})
  endif()
endfunction()

jade_example_step(EVENTSHAPES_FPTOBOS ${JADE_fptobos_EXECUTABLE} fptobos.card "")
jade_fortran_test(EVENTSHAPES_FPTOBOS "GFORTRAN_CONVERT_UNIT=native" "F_UFMTENDIAN=" " ")
jade_example_step(EVENTSHAPES_SUPERV ${JADE_superv_EXECUTABLE} superv.card EVENTSHAPES_FPTOBOS)
set_property(TEST EVENTSHAPES_SUPERV PROPERTY REQUIRED_FILES ${workdir}/file006.bos)
jade_fortran_test(EVENTSHAPES_SUPERV "GFORTRAN_CONVERT_UNIT=big_endian\;native:2" "F_UFMTENDIAN=big:1,3-100" " ")
# the BOS file of superv is read from the Fortran unit 2, big-endian (the files of superv are big-endian)
add_test(NAME EVENTSHAPES_ANALYSIS WORKING_DIRECTORY ${workdir}
         COMMAND $<TARGET_FILE:eventshapes> supervfile006.bos eventshapes.root)
set_property(TEST EVENTSHAPES_ANALYSIS PROPERTY DEPENDS EVENTSHAPES_SUPERV)
set_property(TEST EVENTSHAPES_ANALYSIS PROPERTY REQUIRED_FILES ${workdir}/supervfile006.bos)
jade_fortran_test(EVENTSHAPES_ANALYSIS "GFORTRAN_CONVERT_UNIT=native\;big_endian:2" "F_UFMTENDIAN=big:2" "FORT_CONVERT2=big_ieee")

# ---- Many tapes at a time ------------------------------------------------------------------------------------------
# The scripts <build>/process_file.sh (the chain for one tape, in a directory of its own) and <build>/run_all.sh (the chain
# for a list of tapes, many at a time) are made from the templates: they get the installation, the program eventshapes and
# the environment of the Fortran runtime for the byte order of the files (the same as for the tests above, as strings).
# jade_fortran_env(<variable> <GNU environment> <Intel environment> <NAG environment>): the same selection as
# jade_fortran_test of JADEConfig.cmake, but the result is a plain string, for the scripts below: <variable> is set to
# NAME=VALUE of the Fortran compiler of the project, used as "env ${variable} program".
function(jade_fortran_env var gnuenv intelenv nagenv)
  set(_jade_env "")
  if(CMAKE_Fortran_COMPILER_ID MATCHES "GNU")
    set(_jade_env "${gnuenv}")
  elseif(CMAKE_Fortran_COMPILER_ID MATCHES "Intel")
    set(_jade_env "${intelenv}")
  elseif(CMAKE_Fortran_COMPILER_ID MATCHES "NAG")
    set(_jade_env "${nagenv}")
  elseif(CMAKE_Fortran_COMPILER_ID MATCHES "PGI|NVHPC")
    string(REPLACE "GFORTRAN_CONVERT_UNIT" "FORT_CONVERT_UNIT" _jade_env "${gnuenv}")
  endif()
  set(${var} "${_jade_env}" PARENT_SCOPE)
endfunction()
jade_fortran_env(ENV_FPTOBOS "GFORTRAN_CONVERT_UNIT=native" "F_UFMTENDIAN=" " ")
jade_fortran_env(ENV_SUPERV "GFORTRAN_CONVERT_UNIT=big_endian;native:2" "F_UFMTENDIAN=big:1,3-100" " ")
jade_fortran_env(ENV_ANALYSIS "GFORTRAN_CONVERT_UNIT=native;big_endian:2" "F_UFMTENDIAN=big:2" "FORT_CONVERT2=big_ieee")
set(ESHAPES_EXE ${CMAKE_CURRENT_BINARY_DIR}/eventshapes)
set(CARD_SUPERV ${CMAKE_CURRENT_SOURCE_DIR}/superv.card)
configure_file(process_file.sh.in ${CMAKE_CURRENT_BINARY_DIR}/process_file.sh @ONLY)
configure_file(run_all.sh.in ${CMAKE_CURRENT_BINARY_DIR}/run_all.sh @ONLY)

# a test of the scripts: two tapes (links to the data tape), two at a time, the ntuples merged
file(MAKE_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}/tapes)
foreach(n a b)
  file(REMOVE ${CMAKE_CURRENT_BINARY_DIR}/tapes/tape_${n})
  file(CREATE_LINK "${JADE_EXAMPLE_TAPE_PATH}" ${CMAKE_CURRENT_BINARY_DIR}/tapes/tape_${n} SYMBOLIC)
endforeach()
add_test(NAME EVENTSHAPES_MANY_TAPES WORKING_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}
         COMMAND ${CMAKE_CURRENT_BINARY_DIR}/run_all.sh -j 2 -o many_tapes -m many_tapes/merged.root
                 tapes/tape_a tapes/tape_b)
set_property(TEST EVENTSHAPES_MANY_TAPES PROPERTY REQUIRED_FILES ${CMAKE_CURRENT_BINARY_DIR}/eventshapes)
