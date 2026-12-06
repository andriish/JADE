# The data catalogue of the JADE tapes: the programs jadedatainfo and ze4vdatainfo and the script manage_jade_data.
#  - jadedatainfo: the run table of an archived raw data file (FPACK), read directly with the unpacking routines of fptobos:
#    the runs, the numbers of events, the beam and centre-of-mass energies and the range of the dates of every run. It is
#    used by manage_jade_data to scan the tapes and by the tests (JADEDATAINFO_DATA_1, INFO_COMPARE_DATA_1).
#  - ze4vdatainfo: the same for the files with events in the compressed ZE4V format (no HEAD bank, e.g. JAD174/file006); the
#    tests are ZE4VDATAINFO_ZE4V_1 and JADEDATAINFO_ZE4V_1. Built, installed and required by JADEConfig.cmake like jadedatainfo.
#  - manage_jade_data (manage_jade_data.py): Python 3 script that scans the tapes with jadedatainfo (and ze4vdatainfo for the
#    files that have no HEAD bank), keeps the database
#    jade_tapes.sqlite of this directory and writes the dataset records. It needs Python 3 with the modules sqlite3 and click.
# All three are installed to <prefix>/bin. A part of the top-level CMakeLists.txt (-DJADE_BUILD_DATACATALOG=OFF leaves it out).
set(VERSION 2026.11)
include("GNUInstallDirs")
list(APPEND CMAKE_MODULE_PATH "${CMAKE_CURRENT_SOURCE_DIR}/../cmake/Modules")
set(CMAKE_VERBOSE_MAKEFILE OFF)
option(JADE_FORCE_32                   "Force build of 32 bit libraries." OFF)
if (JADE_FORCE_32)
  list(PREPEND CMAKE_SYSTEM_LIBRARY_PATH "/usr/lib")
  message(STATUS "${CMAKE_SYSTEM_LIBRARY_PATH}")
  set( FIND_LIBRARY_USE_LIB32_PATHS  ON)
  set( FIND_LIBRARY_USE_LIB64_PATHS  OFF)
  set(CMAKE_SIZEOF_VOID_P 4)
  set(LIB_SUFFIX )
endif()
########################################################################
include(JADE_compiler_setup)
set(CMAKE_POSITION_INDEPENDENT_CODE FALSE)
########################################################################
find_package(BLAS REQUIRED)
find_package(LAPACK REQUIRED)
message(STATUS "JADE DATACATALOG: LAPACK_LIBRARIES=${LAPACK_LIBRARIES}")
########################################################################
find_package(CERNLIB  REQUIRED)
set(JEXTERN_LIBRARIES  "${CERNLIB_PACKLIB_STATIC};${CERNLIB_KERNLIB_STATIC};${CERNLIB_MATHLIB_STATIC}" )
message(STATUS "JADE DATACATALOG: JEXTERN libraries: ${JEXTERN_LIBRARIES}")
########################################################################
if(TARGET interface AND TARGET jadegs AND TARGET boslib AND TARGET zlib)
  # built together with jadesoft (top-level CMakeLists.txt): the libraries of this build
  set(JADESOFT_LIBRARIES_STATIC interface jadegs boslib zlib)
else()
  find_package(JADESOFT REQUIRED)
endif()
########################################################################
# Python 3 for manage_jade_data (the script is installed, not compiled): the module sqlite3 that it imports is checked
find_package(Python3 REQUIRED COMPONENTS Interpreter)
execute_process(COMMAND ${Python3_EXECUTABLE} -c "import sqlite3"
                RESULT_VARIABLE JADE_PYTHON_MODULES OUTPUT_QUIET ERROR_QUIET)
if(NOT JADE_PYTHON_MODULES EQUAL 0)
  message(WARNING "JADE DATACATALOG: ${Python3_EXECUTABLE} cannot import the module sqlite3 that manage_jade_data "
                  "needs; the script is installed anyway")
endif()
message(STATUS "JADE DATACATALOG: Python ${Python3_VERSION} (${Python3_EXECUTABLE}) for manage_jade_data")
########################################################################
set(JADEDATAINFOEXE jadedatainfo)
# the unpacking routines of fptobos (UNPJAD and the printing of the banks)
set(JADEDATAINFO_UNP unpjad.f unpaff.f bytswp.f chasci.f cnvibm3e.f chebcd.f twoin1.f pripatr.f prihead.f prizvtx.f
    prizehd.f prize4v.f prilgcl.f prigvtx.f primur1.f primur2.f pritpev.f pritptr.f pritpvx.f pritagg.f)
list(TRANSFORM JADEDATAINFO_UNP PREPEND "${CMAKE_CURRENT_SOURCE_DIR}/../fptobos/src/")
add_executable(${JADEDATAINFOEXE} ${CMAKE_CURRENT_SOURCE_DIR}/jadedatainfo.f ${JADEDATAINFO_UNP})
# the same for the files of events in the compressed ZE4V format (no bank HEAD), e.g. JAD174/file006
set(ZE4VDATAINFOEXE ze4vdatainfo)
add_executable(${ZE4VDATAINFOEXE} ${CMAKE_CURRENT_SOURCE_DIR}/ze4vdatainfo.f ${JADEDATAINFO_UNP})

foreach(EXE ${JADEDATAINFOEXE} ${ZE4VDATAINFOEXE})
  if(${CMAKE_SYSTEM_NAME} MATCHES "Darwin")
    target_link_libraries(${EXE} ${JEXTERN_LIBRARIES} ${JADESOFT_LIBRARIES_STATIC} ${LAPACK_LIBRARIES})
  else()
    target_link_libraries(${EXE} -Wl,--start-group ${JEXTERN_LIBRARIES} ${JADESOFT_LIBRARIES_STATIC} ${LAPACK_LIBRARIES} -Wl,--end-group)
  endif()
endforeach()

########################################################################
INSTALL(TARGETS ${JADEDATAINFOEXE} ${ZE4VDATAINFOEXE} EXPORT JADETargets RUNTIME DESTINATION ${CMAKE_INSTALL_BINDIR})
# the script, as the command manage_jade_data (the interpreter is found by the shebang: #!/usr/bin/env python3)
INSTALL(PROGRAMS ${CMAKE_CURRENT_SOURCE_DIR}/manage_jade_data.py DESTINATION ${CMAKE_INSTALL_BINDIR} RENAME manage_jade_data)
########################################################################
