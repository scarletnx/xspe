# SPDX-License-Identifier: GPL-3.0-or-later
# isplans.cmake: a pair's instruction selection plans, searched once per
# build (they depend only on the descriptions, the cost model and the build
# CPU) and written as Lisp that the kit's lowering loads instead of
# searching again (src/isel/pair.lisp, DEFINE-PAIR-PLANS).
#
#   cmake -DCTIL=ctil "-DINPUT=files..." (-DSCRIPT=<file> | "-DFORM=(dump-pair-plans \"ppcx86\")") -DOUT=<file>
#       [-DWORKERS=n] [-DCACHE=<folder> [-DCACHE_MAX=<MiB>]] -P isplans.cmake
#
# FORM: one form of the ISEL package that prints the file (cmake/pairplans.cmake), in place of a SCRIPT that
# holds it.
#
# WORKERS: the worker processes of the search (ctil --workers, docs/ctil.md).
# CACHE: ctil's run cache (cmake/ctilcache.cmake): a run that read the same before gives the file, and
# nothing is searched; ctil says on stderr which it was.
cmake_minimum_required(VERSION 3.28)
# ctil's options from the test (-DCTIL_OPTS=@<file>, tests/CMakeLists.txt): ctil reads no environment variable
if(CTIL_OPTS)
    list(APPEND CTIL ${CTIL_OPTS})
endif()
foreach(v CTIL INPUT OUT)
    if(NOT DEFINED ${v})
        message(FATAL_ERROR "isplans.cmake: -D${v}=... is required")
    endif()
endforeach()
if(DEFINED FORM)
    set(SCRIPT ${OUT}.in.lisp)
    file(WRITE ${SCRIPT} "(in-package :isel)\n${FORM}\n")
elseif(NOT DEFINED SCRIPT)
    message(FATAL_ERROR "isplans.cmake: -DSCRIPT=... or -DFORM=... is required")
endif()
set(cache)
if(DEFINED WORKERS)
    set(cache --workers ${WORKERS})
endif()
if(DEFINED CACHE)
    list(APPEND cache --cache ${CACHE})
    if(DEFINED CACHE_MAX)
        list(APPEND cache --cache-max ${CACHE_MAX})
    endif()
endif()
include(${CMAKE_CURRENT_LIST_DIR}/rsp.cmake)
xspe_write_rsp(${OUT}.rsp ${INPUT} ${SCRIPT})
execute_process(COMMAND ${CTIL} --eval ${cache} @${OUT}.rsp
    OUTPUT_FILE ${OUT}.tmp RESULT_VARIABLE rc ERROR_VARIABLE err)
file(REMOVE ${OUT}.rsp)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "isplans: ctil failed: ${err}")
endif()
if(err)
    message(STATUS "${err}")
endif()
file(COPY_FILE ${OUT}.tmp ${OUT} ONLY_IF_DIFFERENT)
file(REMOVE ${OUT}.tmp)
