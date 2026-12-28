# SPDX-License-Identifier: GPL-3.0-or-later
# What the C toolchain refuses by name:
#   cmake -DXCC=... -DCBCAOT=... -DSRC=betarget.c -DOUT=... -P betarget.cmake
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY "${OUT}")
function(refused what)
    execute_process(COMMAND ${ARGN} OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
    string(FIND "${e}" "${what}" at)
    if(rc EQUAL 0 OR at EQUAL -1)
        message(FATAL_ERROR "${ARGN}: not refused with \"${what}\" (${rc}):\n${e}")
    endif()
endfunction()
# the CDC 6600's char is not a byte of the bitcode's memory
refused("a char of this target is not 8 bits" "${XCC}" -t cdc60-cabi --bitcode "${SRC}")
# the ahead-of-time translator translates little-endian data only
execute_process(COMMAND "${XCC}" -t m68k-sysv --native --exe "${OUT}/be.exe" "${SRC}" RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "xcc -t m68k-sysv --native --exe failed (${rc})")
endif()
refused("the image's data is big-endian" "${CBCAOT}" "${OUT}/be.exe")
