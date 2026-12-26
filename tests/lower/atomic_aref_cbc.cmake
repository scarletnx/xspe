# SPDX-License-Identifier: GPL-3.0-or-later
# Verify core:atomic-aref / core:atomic-set-aref in ctil --cbc (execution + element-type rejection).
cmake_minimum_required(VERSION 3.28)
include(${CMAKE_CURRENT_LIST_DIR}/../caches.cmake)

if(NOT CTIL OR NOT OUT_DIR OR NOT PROG OR NOT RUNNER)
    message(FATAL_ERROR "atomic_aref_cbc.cmake: missing required -D arguments")
endif()

file(MAKE_DIRECTORY "${OUT_DIR}")
set(out_cbc "${OUT_DIR}/atomic_aref.cbc")

# 1. Lower valid atomic-aref/atomic-set-aref program via ctil --cbc
execute_process(
    COMMAND ${CTIL} --cbc -o "${out_cbc}" ${CORE_MIN} "${PROG}"
    OUTPUT_VARIABLE emit_out
    ERROR_VARIABLE emit_err
    RESULT_VARIABLE emit_rc)
if(NOT emit_rc EQUAL 0)
    message(FATAL_ERROR "ctil --cbc failed (rc=${emit_rc}):\n${emit_out}\n${emit_err}")
endif()

# 2. Execute emitted CBC binary in isa.cbc and check NIL return + signed/unsigned widths
execute_process(
    COMMAND ${CTIL} --set "CBC_BIN=${out_cbc}" --eval ${ctil_cache_args} ${EVAL_INPUT} "${RUNNER}"
    OUTPUT_VARIABLE run_out
    ERROR_VARIABLE run_err
    RESULT_VARIABLE run_rc)
file(REMOVE "${out_cbc}")
if(NOT run_rc EQUAL 0)
    message(FATAL_ERROR "isa.cbc execution failed (rc=${run_rc}):\n${run_out}\n${run_err}")
endif()
if(NOT run_out MATCHES "OK atomic-cbc r0=200100 exc=3")
    message(FATAL_ERROR "unexpected isa.cbc output:\n${run_out}\n${run_err}")
endif()

# 3. Verify ctil --cbc rejects non-integer (float) array on both atomic-aref and atomic-set-aref
set(bad_load "${OUT_DIR}/bad_load.lisp")
file(WRITE "${bad_load}" "(in-package :core)\n(defparameter *f* (make-array 4 :element-type 'single-float :initial-element 0.0))\n(define-entry main \"main\" () (atomic-aref *f* 0))\n")
execute_process(
    COMMAND ${CTIL} --cbc -o "${OUT_DIR}/bad_load.cbc" ${CORE_MIN} "${bad_load}"
    OUTPUT_VARIABLE b1_out
    ERROR_VARIABLE b1_err
    RESULT_VARIABLE b1_rc)
file(REMOVE "${bad_load}" "${OUT_DIR}/bad_load.cbc")
if(b1_rc EQUAL 0)
    message(FATAL_ERROR "ctil --cbc unexpectedly accepted float array in atomic-aref")
endif()

set(bad_store "${OUT_DIR}/bad_store.lisp")
file(WRITE "${bad_store}" "(in-package :core)\n(defparameter *f* (make-array 4 :element-type 'single-float :initial-element 0.0))\n(define-entry main \"main\" () (atomic-set-aref *f* 0 1.0))\n")
execute_process(
    COMMAND ${CTIL} --cbc -o "${OUT_DIR}/bad_store.cbc" ${CORE_MIN} "${bad_store}"
    OUTPUT_VARIABLE b2_out
    ERROR_VARIABLE b2_err
    RESULT_VARIABLE b2_rc)
file(REMOVE "${bad_store}" "${OUT_DIR}/bad_store.cbc")
if(b2_rc EQUAL 0)
    message(FATAL_ERROR "ctil --cbc unexpectedly accepted float array in atomic-set-aref")
endif()
