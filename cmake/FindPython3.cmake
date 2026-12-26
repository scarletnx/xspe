# SPDX-License-Identifier: GPL-3.0-or-later
# find_package(Python3 COMPONENTS Interpreter) asks the interpreter one time in a configure.
#
# CMake's own module starts the interpreter seven times at each call, and some fifty test folders call it. This file
# is found first (CMAKE_MODULE_PATH, cmake/xccid.cmake) and leaves when the caller already sees the answer:
# its variables, and the target Python3::Interpreter, which no cache keeps, so it was made in this configure and a
# changed Python is noticed at the next one. Every other call (a version, another component) goes to CMake's module.
if(Python3_Interpreter_FOUND AND TARGET Python3::Interpreter
        AND "${Python3_FIND_COMPONENTS}" STREQUAL "Interpreter" AND NOT Python3_FIND_VERSION)
    return()
endif()
include(${CMAKE_ROOT}/Modules/FindPython3.cmake)
