# SPDX-License-Identifier: GPL-3.0-or-later
# capacity.c: the resource plan (tools/ctil/resolute/vulkan/capacity.h) among stand-in devices, built with the
# warnings of the kit; no device is opened.
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY ${OUT})
execute_process(COMMAND ${CC} -std=c99 -O2 -Wall -Wextra -Werror -I${RT}/vulkan ${T}/capacity.c -o ${OUT}/capacity
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "capacity.c: ${err}")
endif()
execute_process(COMMAND ${OUT}/capacity OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
message("${out}${err}")
if(NOT rc EQUAL 0 OR out MATCHES "FAIL")
    message(FATAL_ERROR "capacity (${rc}): the limits differ")
endif()
