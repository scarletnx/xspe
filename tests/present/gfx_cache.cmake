# SPDX-License-Identifier: GPL-3.0-or-later
# gfx_cache.c: unified growable DOA cache & retire-queue table (tools/ctil/resolute/common/gfx_cache.h)
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY ${OUT})
execute_process(COMMAND ${CC} -std=c99 -O2 -ffp-contract=off -Wall -Wextra -Werror -I${RT}/common
        ${T}/gfx_cache.c -o ${OUT}/gfx_cache
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "gfx_cache.c: ${err}")
endif()
execute_process(COMMAND ${OUT}/gfx_cache OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0 OR NOT out STREQUAL "gfx_cache ok\n")
    message(FATAL_ERROR "gfx_cache (${rc}): ${out} ${err}")
endif()
