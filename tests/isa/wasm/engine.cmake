# SPDX-License-Identifier: GPL-3.0-or-later
# engine.cmake - run what a test under ctil --eval prints in a WebAssembly tool:
#   cmake -DCTIL=... -DOPTS=@... <the caches, tests/caches.cmake> -DINPUT=a|b -DOUT=file [-DHEAD=file]
#         -DTOOL="program|argument..." -P engine.cmake
# The text goes to OUT, after HEAD's; TOOL runs with OUT as its last argument and must succeed.
cmake_minimum_required(VERSION 3.28)
include(${CMAKE_CURRENT_LIST_DIR}/../../caches.cmake)
string(REPLACE "|" ";" input "${INPUT}")
string(REPLACE "|" ";" tool "${TOOL}")
execute_process(COMMAND ${CTIL} ${OPTS} --eval ${ctil_cache_args} ${input} OUTPUT_VARIABLE text ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil: ${rc}\n${err}")
endif()
set(head "")
if(HEAD)
    file(READ ${HEAD} head)
endif()
get_filename_component(dir ${OUT} DIRECTORY)
file(MAKE_DIRECTORY ${dir})
file(WRITE ${OUT} "${head}${text}")
execute_process(COMMAND ${tool} ${OUT} OUTPUT_VARIABLE said ERROR_VARIABLE said RESULT_VARIABLE rc)
message("${said}")
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "${TOOL}: ${rc}")
endif()
