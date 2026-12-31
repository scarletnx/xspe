# SPDX-License-Identifier: GPL-3.0-or-later
# Indirect variadic host calls, static initialisers with host function addresses, and __builtin_X with __asm labels
# in a dynamic link at both -O0 and -O2 (tests/xcc/hostind.c, #6582).
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY "${OUT}")
foreach(opt -O0 -O2)
    string(REPLACE "-" "" tag "${opt}")
    execute_process(COMMAND "${XCC}" ${opt} "${SRC}" -lm -o "${OUT}/hostind_${tag}"
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 300)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "xcc ${opt} ${SRC} failed (${rc}):\n${o}${e}")
    endif()
    execute_process(COMMAND "${OUT}/hostind_${tag}"
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 60)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "hostind_${tag} returned ${rc}:\n${o}${e}")
    endif()
endforeach()
