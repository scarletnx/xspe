# SPDX-License-Identifier: GPL-3.0-or-later
# The two builds of ctil compile the same sources: CTIL_SRCS, tools/ctil/CMakeLists.txt's xspe_ctil_sources, and
# CTIL0SRCS of tools/gui/Makefile, which builds the GUI's ctil0 with make alone (the release archives do). A source in
# one list and not in the other is an undefined reference in the build that no other test runs.
cmake_minimum_required(VERSION 3.28)

set(cm)
foreach(f ${CTIL_SRCS})
    cmake_path(RELATIVE_PATH f BASE_DIRECTORY ${SRC}/tools)
    list(APPEND cm ${f})
endforeach()
file(READ "${SRC}/tools/gui/Makefile" mk)
string(REPLACE "\\\n" " " mk "${mk}")
string(REGEX MATCH "\nCTIL0SRCS =[^\n]*" mk "${mk}")
string(REGEX MATCHALL "\\$\\((BTIL|CTILC)\\)/[A-Za-z0-9_]+\\.c" mk "${mk}")
list(TRANSFORM mk REPLACE "^\\$\\(BTIL\\)" "btil/src")
list(TRANSFORM mk REPLACE "^\\$\\(CTILC\\)" "ctil/c")
if(NOT cm OR NOT mk)
    message(FATAL_ERROR "no list read: xspe_ctil_sources is \"${cm}\", CTIL0SRCS is \"${mk}\"")
endif()
# what the CMake build adds itself: the tree's paths, and the engines' library (none in ctil0)
list(REMOVE_ITEM mk btil/src/paths.c ctil/c/engines0.c)

set(only_cm ${cm})
list(REMOVE_ITEM only_cm ${mk})
set(only_mk ${mk})
list(REMOVE_ITEM only_mk ${cm})
if(only_cm OR only_mk)
    message(FATAL_ERROR "ctil's sources differ:\n  only in tools/ctil/CMakeLists.txt (xspe_ctil_sources): ${only_cm}\n"
        "  only in tools/gui/Makefile (CTIL0SRCS): ${only_mk}")
endif()
