# SPDX-License-Identifier: GPL-3.0-or-later
# The headers that a kit's threads share, built by xcc and run with real threads: the pool of ctilpool.h, whose workers
# each have a number of their own (tests/ctil/pool_nest.c, pool_outside.c, pool_fork.c), and gpu_timeline.h's atomic
# access (tests/core/gpu_timeline.c). xcc says no __GNUC__, so a header that asks for that alone leaves it out.
# CBCAOT is what xcc -o calls: named here, a run of this test alone builds it.
# cmake -DXCC=... -DCBCAOT=... -DTESTS=<tests> -DRT=<tools/ctil/resolute> -DOUT=... -P pool_own.cmake
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY "${OUT}")
foreach(src ctil/pool_nest ctil/pool_outside ctil/pool_fork core/gpu_timeline)
    get_filename_component(name ${src} NAME)
    execute_process(COMMAND ${XCC} --syslib -O2 -I${RT}/common -o ${OUT}/${name} ${TESTS}/${src}.c
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 120)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "xcc -o ${name} failed (${rc}):\n${out}${err}")
    endif()
    execute_process(COMMAND ${OUT}/${name} OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 120)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "${name}, built by xcc, failed (${rc}):\n${out}${err}")
    endif()
endforeach()
