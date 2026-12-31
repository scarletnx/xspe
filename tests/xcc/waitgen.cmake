# SPDX-License-Identifier: GPL-3.0-or-later
# <build>/gen/waitgen.h holds the instructions of the machine that made it. A compiler for another machine, such as the
# one that cross-builds an AArch64 runtime in an x86-64 tree (XSPE_XCC_A64_CC), must read nothing from it and take
# tools/ctil/resolute/unix/waitspin.h's own.
cmake_minimum_required(VERSION 3.28)
if(CMAKE_SCRIPT_MODE_FILE STREQUAL CMAKE_CURRENT_LIST_FILE)
    file(READ ${HEADER} text)
    if(text MATCHES "\n#if defined\\(__x86_64__\\)")
        set(foreign -U__x86_64__ -U__i386__ -D__aarch64__)
    elseif(text MATCHES "\n#if defined\\(__aarch64__\\)")
        set(foreign -U__aarch64__ -D__x86_64__)
    else()
        message(FATAL_ERROR "${HEADER} does not say which machine its instructions are for")
    endif()
    foreach(way native foreign)
        set(flags)
        if(way STREQUAL "foreign")
            set(flags ${foreign})
        endif()
        execute_process(COMMAND ${CC} -E -P ${flags} -x c ${HEADER} OUTPUT_VARIABLE ${way}_out ERROR_VARIABLE e
            RESULT_VARIABLE rc)
        if(NOT rc EQUAL 0)
            message(FATAL_ERROR "${CC} -E ${flags} ${HEADER}: ${e}")
        endif()
    endforeach()
    if(NOT native_out MATCHES "host_step_")
        message(FATAL_ERROR "${HEADER}: no helper for this machine")
    endif()
    if(NOT foreign_out STREQUAL "" AND NOT foreign_out MATCHES "^[ \t\n]*$")
        message(FATAL_ERROR "${HEADER}: a compiler for another machine (${foreign}) reads\n${foreign_out}")
    endif()
    return()
endif()

if(TARGET hosthw_plans AND CMAKE_C_COMPILER_ID MATCHES "Clang|GNU")
    add_test(NAME waitgen_foreign
        COMMAND ${CMAKE_COMMAND} -DCC=${CMAKE_C_COMPILER} -DHEADER=${XSPE_GEN_DIR}/waitgen.h -P ${CMAKE_CURRENT_LIST_FILE})
endif()
# where an AArch64 compiler is configured, the shared runtime itself
if(TARGET cbcaot_a64_shared_runtime)
    add_test(NAME cbcaot_a64_shared_runtime_builds
        COMMAND ${CMAKE_COMMAND} --build ${CMAKE_BINARY_DIR} --target cbcaot_a64_shared_runtime)
    set_tests_properties(cbcaot_a64_shared_runtime_builds PROPERTIES TIMEOUT 900)
endif()
