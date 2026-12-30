# SPDX-License-Identifier: GPL-3.0-or-later
# isel_keynotes: a key does not depend on the searches before it in the same process, whether they ran or the cache
# had them (ctil's %NOTES-MARK, docs/ctil.md "The input digest"), and a search that reads a file of its own is an error. keynotes.lisp searches two instructions of
# AArch32 and two of A64 and prints the keys after them: the same on an empty cache and on a full one, with AArch32
# first and with A64 first, part 0 or part 1 first, and the runs on the full cache search nothing.
# cmake -DCTIL=<ctil> "-DINPUT=files..." -DMAIN=<keynotes.lisp> -DOUT=<dir> -P keynotes.cmake
cmake_minimum_required(VERSION 3.28)
# ctil's options from the test (-DCTIL_OPTS=@<file>, tests/CMakeLists.txt): ctil reads no environment variable
if(CTIL_OPTS)
    list(APPEND CTIL ${CTIL_OPTS})
endif()
file(REMOVE_RECURSE ${OUT})
file(MAKE_DIRECTORY ${OUT}/first ${OUT}/second)

function(run cache order out)
    execute_process(COMMAND ${CTIL} --set search-cache=${OUT}/${cache} --set key-order=${order} --eval ${INPUT} ${MAIN}
        OUTPUT_VARIABLE text ERROR_VARIABLE err RESULT_VARIABLE res)
    if(NOT res EQUAL 0)
        message(FATAL_ERROR "isel_keynotes: ctil ended with ${res}\n${text}${err}")
    endif()
    string(REGEX MATCH "keys [0-9a-f]+ [0-9a-f]+" keys "${text}")
    string(REGEX MATCHALL "searched:[^\n]*" searched "${text}")
    if(keys STREQUAL "" OR searched STREQUAL "")
        message(FATAL_ERROR "isel_keynotes: no keys in the output\n${text}${err}")
    endif()
    set(${out}_keys "${keys}" PARENT_SCOPE)
    set(${out}_searched "${searched}" PARENT_SCOPE)
endfunction()

run(first a32-first cold)
run(first a32-first warm)
run(first a64-first swapped)
run(second a64-first cold_swapped)
foreach(r warm swapped cold_swapped)
    if(NOT ${r}_keys STREQUAL cold_keys)
        message(FATAL_ERROR "isel_keynotes: ${r}: ${${r}_keys}; the first run: ${cold_keys}")
    endif()
endforeach()
foreach(r warm swapped)
    if(NOT "${${r}_searched}" STREQUAL "searched:;searched:;searched:;searched:")
        message(FATAL_ERROR "isel_keynotes: ${r} searched again: ${${r}_searched}")
    endif()
endforeach()
if(NOT cold_searched MATCHES "eor-r-t2" OR NOT cold_searched MATCHES "eor-log-imm-32")
    message(FATAL_ERROR "isel_keynotes: the empty cache searched: ${cold_searched}")
endif()

# a search that reads a file nothing had read: no key has it, so the run ends and names it
file(WRITE ${OUT}/table "(1 2 3)\n")
file(WRITE ${OUT}/read.lisp "(in-package :isel)
(core:kept-search \"probe\" nil (lambda () (with-open-file (s \"${OUT}/table\") (read-line s))))
(format t \"the search went by~%\")\n")
execute_process(COMMAND ${CTIL} --eval ${INPUT} ${OUT}/read.lisp
    OUTPUT_VARIABLE text ERROR_VARIABLE err RESULT_VARIABLE res)
if(res EQUAL 0 OR NOT "${text}${err}" MATCHES "read an input that its key lacks: [^\n]*table")
    message(FATAL_ERROR "isel_keynotes: a search read a file: ctil ended with ${res}\n${text}${err}")
endif()
