# SPDX-License-Identifier: GPL-3.0-or-later
# cmake -DCTIL=<ctil> "-DINPUT=files..." -DROOT=<source> -DFOUND=<build>/gen/grvfound.lisp -DOUT=<file> -P grvfindcold.cmake: the
# step that finds grv's rules (cmake/grvfound.cmake) with no cache, so that each proof is done and calls what it calls. In a tree
# whose caches have the answers a file that its list lacks (cmake/grvlisp.cmake) is not missed, and the next empty tree does not build.
cmake_minimum_required(VERSION 3.28)
file(REMOVE ${OUT})
execute_process(COMMAND ${CMAKE_COMMAND} -DCTIL=${CTIL} "-DINPUT=${INPUT}" -DSCRIPT=${ROOT}/cmake/grvfind.lisp -DOUT=${OUT}
        -P ${ROOT}/cmake/isplans.cmake RESULT_VARIABLE r)
if(NOT r EQUAL 0)
    message(FATAL_ERROR "the step fails without a cache: ${r}")
endif()
execute_process(COMMAND ${CMAKE_COMMAND} -E compare_files ${OUT} ${FOUND} RESULT_VARIABLE r)
if(NOT r EQUAL 0)
    message(FATAL_ERROR "without a cache the step finds other rules: ${OUT} and ${FOUND}")
endif()
