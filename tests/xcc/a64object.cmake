# SPDX-License-Identifier: GPL-3.0-or-later
# objstack.c as an AArch64 object of xcc's (-c --tu-obj), linked by an AArch64 C compiler (XSPE_XCC_A64_CC) and run where
# such programs run (RUN, XSPE_XCC_A64_RUN), prints what the build's compiler's program does. datarel.cmake asks the same
# of an object for the building machine.
# cmake -DXCC=<xcc> -DCBCAOT_A64=<cbcaot_a64> -DCC=<cc> -DA64_CC=<cc and its options> -DRUN=<cmd> -DSRC=objstack.c -DOUT=<dir>
#       -P a64object.cmake
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY "${OUT}")
separate_arguments(A64_CC UNIX_COMMAND "${A64_CC}")
separate_arguments(RUN UNIX_COMMAND "${RUN}")

function(run)
    execute_process(COMMAND ${ARGN} OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        list(JOIN ARGN " " line)
        message(FATAL_ERROR "${line} ended with ${rc}:\n${o}${e}")
    endif()
    string(REPLACE "\r" "" o "${o}")
    set(o "${o}" PARENT_SCOPE)
endfunction()

run("${CC}" -std=gnu11 -O1 -w -o "${OUT}/cc" "${SRC}")
run("${OUT}/cc")
set(want "${o}")
foreach(opt -O0 -O2)
    run("${XCC}" -t aarch64-aapcs --cbcaot-a64 "${CBCAOT_A64}" ${opt} -c --tu-obj -o "${OUT}/stack${opt}.o" "${SRC}")
    run(${A64_CC} -static -o "${OUT}/stack${opt}" "${OUT}/stack${opt}.o")
    run(${RUN} "${OUT}/stack${opt}")
    if(NOT o STREQUAL want)
        message(FATAL_ERROR "xcc ${opt} --tu-obj for AArch64: the program of objstack.c prints\n${o}and the build's compiler's\n${want}")
    endif()
endforeach()
