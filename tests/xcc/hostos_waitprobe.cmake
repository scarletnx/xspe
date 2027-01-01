# SPDX-License-Identifier: GPL-3.0-or-later
# Compile and run cmake/hostos_waitprobe.c with xcc (-DXSPE_PROBE_MAIN) and verify @XABI: records.
# cmake -DXCC=... -DCPU=<CMAKE_SYSTEM_PROCESSOR> [-DA64=ON] -DSRC=<source tree> -DOUT=<dir> -P hostos_waitprobe.cmake
cmake_minimum_required(VERSION 3.28)
file(REMOVE_RECURSE ${OUT})
file(MAKE_DIRECTORY ${OUT})
include(${SRC}/cmake/hostos.cmake)

execute_process(COMMAND ${CMAKE_COMMAND} -E env PATH=/nonexistent
    ${XCC} --syslib -DXSPE_PROBE_MAIN -o ${OUT}/waitprobe ${SRC}/cmake/hostos_waitprobe.c
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 60)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "xcc -DXSPE_PROBE_MAIN hostos_waitprobe.c failed (${rc}):\n${o}${e}")
endif()

execute_process(COMMAND ${OUT}/waitprobe
    OUTPUT_VARIABLE ro ERROR_VARIABLE re RESULT_VARIABLE rc TIMEOUT 30)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "${OUT}/waitprobe exited with ${rc}:\n${ro}${re}")
endif()

_xspe_hostos_parse_probe("${OUT}/waitprobe" facts)
foreach(want ":long-bits " ":eagain " ":eintr " ":etimedout ")
    if(NOT facts MATCHES "${want}")
        message(FATAL_ERROR "waitprobe missing ${want} in: ${facts}")
    endif()
endforeach()

if(CPU MATCHES "^(x86_64|amd64|AMD64)$")
    foreach(want ":nr-futex #xCA" ":futex-wait-private #x80" ":futex-wake-private #x81"
                 ":time-size #x10" ":time-sec #x0" ":time-sec-bits #x40" ":time-nsec #x8" ":time-nsec-bits #x40")
        if(NOT facts MATCHES "${want}")
            message(FATAL_ERROR "x86-64 waitprobe missing '${want}' in: ${facts}")
        endif()
    endforeach()
else()
    if(facts MATCHES ":nr-futex ")
        message(FATAL_ERROR "non-x86-64 xcc waitprobe unexpectedly emitted :nr-futex: ${facts}")
    endif()
endif()

if(A64)
    execute_process(COMMAND ${CMAKE_COMMAND} -E env PATH=/nonexistent
        ${XCC} -t aarch64-aapcs --syslib -DXSPE_PROBE_MAIN -o ${OUT}/waitprobe_a64 ${SRC}/cmake/hostos_waitprobe.c
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 60)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "xcc -t aarch64-aapcs -DXSPE_PROBE_MAIN hostos_waitprobe.c failed (${rc}):\n${o}${e}")
    endif()
    _xspe_hostos_parse_probe("${OUT}/waitprobe_a64" facts_a64)
    if(NOT facts_a64 MATCHES ":etimedout ")
        message(FATAL_ERROR "aarch64 waitprobe missing :etimedout in: ${facts_a64}")
    endif()
    if(facts_a64 MATCHES ":nr-futex ")
        message(FATAL_ERROR "aarch64 xcc waitprobe unexpectedly emitted :nr-futex: ${facts_a64}")
    endif()
endif()
