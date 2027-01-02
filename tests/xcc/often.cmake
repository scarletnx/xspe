# SPDX-License-Identifier: GPL-3.0-or-later
# An object that a loop uses at every turn is in a register, though some arms of the loop call (often.c): from the loop's
# first word to its first branch nothing comes from the frame (r255) in the bitcode listing.
# cmake -DXCC=... -DSRC=<tests/xcc/often.c> -P often.cmake
cmake_minimum_required(VERSION 3.28)
execute_process(COMMAND ${XCC} --bitcode ${SRC} OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "xcc --bitcode ${SRC} ended with ${rc}:\n${err}")
endif()
if(NOT "\n${out}" MATCHES "\nturns:\n(([0-9a-f]+ [^\n]*\n)+)")
    message(FATAL_ERROR "no function turns in the bitcode listing")
endif()
set(text "${CMAKE_MATCH_1}")
# the words behind the load of w[i], the only one of 32 bits, up to the switch's first branch, and those before it from the loop's top
if(NOT text MATCHES " br [^\n]*\n(([0-9a-f]+ [0-9a-f]+  [^b][^\n]*\n)+)[0-9a-f]+ [0-9a-f]+  bn?z ")
    message(FATAL_ERROR "no loop in turns:\n${text}")
endif()
set(top "${CMAKE_MATCH_1}")
if(NOT top MATCHES "ld32 ")
    message(FATAL_ERROR "the loop's first words do not load w[i]:\n${top}")
endif()
if(top MATCHES "\\(r255\\)")
    message(FATAL_ERROR "every turn of the loop reads an object from the frame:\n${top}")
endif()
