# SPDX-License-Identifier: GPL-3.0-or-later
# Code that a program wrote into memory, called through a function pointer (tests/xcc/hostcode.c): xcc's kits run
# recompiled blocks this way. Linked static, with no shared library. With TARGET and CBCAOT_A64 for AArch64 from
# another machine; with RUN (XSPE_XCC_A64_RUN) that program runs.
# cmake -DXCC=... -DSRC=hostcode.c [-DXCC_TARGET=aarch64-aapcs -DCBCAOT_A64=... [-DRUN=cmd]] -DOUT=dir -P hostcode.cmake
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY ${OUT})
set(to)
if(XCC_TARGET)
    set(to -t ${XCC_TARGET} --cbcaot-a64 ${CBCAOT_A64})
endif()
execute_process(COMMAND ${XCC} ${to} --syslib -O2 -static ${SRC} -o ${OUT}/hostcode
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 600)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "xcc ${SRC} failed (${rc}):\n${o}${e}")
endif()
# AArch64 does not see stored instructions by itself, and an emulator does: the program's __builtin___clear_cache has to
# hold the instruction cache's invalidation (ic ivau, x6: the word D50B7526)
if(XCC_TARGET MATCHES "^aarch64")
    file(READ ${OUT}/hostcode bytes HEX)
    string(FIND "${bytes}" "26750bd5" at)
    if(at EQUAL -1)
        message(FATAL_ERROR "no ic ivau in ${OUT}/hostcode: __builtin___clear_cache left the instruction cache as it was")
    endif()
endif()
if(RUN OR NOT XCC_TARGET)
    execute_process(COMMAND ${RUN} ${OUT}/hostcode OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
    if(NOT rc EQUAL 0 OR NOT o STREQUAL "42 43 43 35 109 1.75\n")
        message(FATAL_ERROR "hostcode (${rc}), not 42 43 43 35 109 1.75:\n${o}${e}")
    endif()
endif()
