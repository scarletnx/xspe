# SPDX-License-Identifier: GPL-3.0-or-later
# Build a zero-argument standalone PS3 GameOS/LV2 ELF for declarative CPU micro-benchmarking
# (tests/rec/cpubenchvrlv2.lisp or cpubenchr3klv2.lisp) using clang + ld.lld + codelv2.c,
# validated with tools/lv2/lv2pack.py check so it can be packed straight into a PS3 .self/.pkg.
#
# Usage:
#   cmake -DCTIL=... [-DCTIL_OPTS=@file] -DCC=clang -DLLD=ld.lld -DSRC=... -DOUT=<dir>
#         -DNAME=<elf-stem> -DPARTS="{0x0u,8u}" -DINPUT="a;b;..." -P cpubench_lv2.cmake
cmake_minimum_required(VERSION 3.28)
include(${CMAKE_CURRENT_LIST_DIR}/../caches.cmake)
include(${SRC}/tools/lv2/lv2prog.cmake)

file(MAKE_DIRECTORY ${OUT})
set(rt ${SRC}/tools/ctil/resolute)

file(WRITE ${OUT}/lv2parts.h
    "#define CTIL_LV2_PARTS {0x0u,${MIB}u}\n#define CTIL_LV2_CODE_MIB 4\n")

set(ctil_cmd ${CTIL})
if(CTIL_OPTS)
    list(APPEND ctil_cmd ${CTIL_OPTS})
endif()

execute_process(
    COMMAND ${ctil_cmd} --emit ${OUT}/${NAME}.c --emit-host-h ${OUT}/${NAME}_host.h
            ${ctil_cache_args} -R lv2 ${INPUT}
    ERROR_VARIABLE err
    RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "cpubench_lv2: ctil --emit failed (${rc}): ${err}")
endif()

xspe_lv2_program(${OUT}/${NAME}.elf ${CTIL} "${CTIL_OPTS}" ${CC} ${LLD} ${SRC}
    -I${OUT} -I${rt}/lv2 -I${rt}/console -I${rt}/common -I${rt}/unix -I${rt}/screen
    -include ${CMAKE_CURRENT_LIST_DIR}/benchpmu.h -fno-builtin
    -Wno-unused-variable -Wno-unused-label -Wno-unused-parameter -Wno-unused-function
    -Wno-unused-but-set-variable
    -DCTIL_PREFIX=kit "-DCTIL_ENV_PREFIX=\"KIT_\"" "-DCTIL_HOST_H=\"${NAME}_host.h\""
    -DCTIL_TLS= -DCTIL_ONE_THREAD -DCTIL_WINDOW_NO_VULKAN
    -DCTIL_AUDIO_HOST=\"none\" -DCTIL_AUDIO_NONE -DCTIL_INPUT_NONE -DCTIL_FILE_LV2_FS
    -DCTIL_MEM_WINDOW=0x40000000u
    -- ${rt}/lv2/lv2.c ${rt}/lv2/lv2rt.c ${rt}/lv2/mathlv2.c ${rt}/lv2/scrlv2.c
       ${rt}/lv2/codelv2.c ${CMAKE_CURRENT_LIST_DIR}/benchpmu.c ${OUT}/${NAME}.c)

message(STATUS "cpubench_lv2: built console-checked ${OUT}/${NAME}.elf")
