# SPDX-License-Identifier: GPL-3.0-or-later
# ctil_memory: ctil --memory says what it holds at each step, and the text of a function is let go once it is lowered
# (ctil_text, tools/btil/src/obj.c): the most at one time is less than all of it.
# cmake -DCTIL=<ctil> "-DINPUT=files..." -DOUT=<dir> -P memory.cmake   (no run cache: a kept run has no steps)
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY ${OUT})
execute_process(COMMAND ${CTIL} --memory --set made=0 --emit ${OUT}/out.c ${INPUT} OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil_memory: ctil ended with ${rc}:\n${out}${err}")
endif()
foreach(step "the program is read and evaluated" "it is lowered" "it is written")
    if(NOT err MATCHES "ctil-memory: ${step}: [^\n]*objects; bytes: records [0-9]+, names [0-9]+, texts ([0-9]+) at the most of ([0-9]+)\n")
        message(FATAL_ERROR "ctil_memory: no line for \"${step}\":\n${err}")
    endif()
endforeach()
if(NOT CMAKE_MATCH_1 LESS CMAKE_MATCH_2)
    message(FATAL_ERROR "ctil_memory: no text was let go: ${CMAKE_MATCH_1} bytes at the most of ${CMAKE_MATCH_2}")
endif()

# Verify three memory-reclamation invariants on a self-contained program:
#   1. Dead macro expansions are not retained by stale exp_cache hash tables across GC.
#   2. Scoped ctil_text_release keeps peak text bytes tiny inside a large multi-statement function.
#   3. A sole-caller single-spec function releases its FN_BODY before lowering finishes, and
#      mid-lowering GC stress emits byte-for-byte identical C.
set(_body_lines "")
foreach(_i RANGE 1 2000)
    string(APPEND _body_lines "  (setq *acc* (logand #xFFFFFFFF (+ *acc* (logxor x ${_i}))))\n")
endforeach()
set(_dead_forms "")
foreach(_i RANGE 1 1000)
    string(APPEND _dead_forms "(when nil (+ ${_i} 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20))\n")
endforeach()
set(_scc_lisp "${OUT}/scc_drop.lisp")
file(WRITE "${_scc_lisp}"
    "${_dead_forms}"
    "(defvar *acc* 0)\n"
    "(declaim (type (unsigned-byte 32) *acc*))\n"
    "(defun big-leaf (x)\n"
    "  (declare (type (unsigned-byte 32) x))\n"
    "${_body_lines}"
    "  *acc*)\n"
    "(defun disp (x)\n"
    "  (declare (type (unsigned-byte 32) x))\n"
    "  (big-leaf x))\n"
    "(defvar *ctil-entries* (list (cons 'disp \"disp\")))\n")

execute_process(COMMAND ${CTIL} --memory --emit ${OUT}/scc_a.c ${_scc_lisp}
    OUTPUT_VARIABLE _out_a ERROR_VARIABLE _err_a RESULT_VARIABLE _rc_a)
if(NOT _rc_a EQUAL 0)
    message(FATAL_ERROR "ctil_memory: scc_drop run failed (${_rc_a}):\n${_out_a}${_err_a}")
endif()
if(NOT _err_a MATCHES "ctil-memory: the program is read and evaluated: [^\n]* ([0-9]+) objects;")
    message(FATAL_ERROR "ctil_memory: missing read-and-evaluated object count:\n${_err_a}")
endif()
set(_objs_read "${CMAKE_MATCH_1}")
if(NOT _err_a MATCHES "ctil-memory: it is lowered: [^\n]* ([0-9]+) objects; bytes: records [0-9]+, names [0-9]+, texts ([0-9]+) at the most of ([0-9]+)\n")
    message(FATAL_ERROR "ctil_memory: missing lowered object/text count:\n${_err_a}")
endif()
set(_objs_low "${CMAKE_MATCH_1}")
set(_txt_peak "${CMAKE_MATCH_2}")
set(_txt_tot "${CMAKE_MATCH_3}")
math(EXPR _dropped "${_objs_read} - ${_objs_low}")
if(_dropped LESS 15000)
    message(FATAL_ERROR "ctil_memory: sole-caller body was not released mid-lowering (read=${_objs_read}, lowered=${_objs_low})")
endif()
if(_objs_low GREATER 30000)
    message(FATAL_ERROR "ctil_memory: dead macro expansion was retained across GC (lowered=${_objs_low})")
endif()
if(NOT _txt_peak LESS 8192 OR NOT _txt_tot GREATER 500000)
    message(FATAL_ERROR "ctil_memory: scoped text peak too high (${_txt_peak} of ${_txt_tot})")
endif()

execute_process(COMMAND ${CTIL} --gc-stress 17777 --emit ${OUT}/scc_b.c ${_scc_lisp}
    OUTPUT_VARIABLE _out_b ERROR_VARIABLE _err_b RESULT_VARIABLE _rc_b)
if(NOT _rc_b EQUAL 0)
    message(FATAL_ERROR "ctil_memory: scc_drop --gc-stress run failed (${_rc_b}):\n${_out_b}${_err_b}")
endif()
file(SHA256 "${OUT}/scc_a.c" _sha_a)
file(SHA256 "${OUT}/scc_b.c" _sha_b)
if(NOT _sha_a STREQUAL _sha_b)
    message(FATAL_ERROR "ctil_memory: --gc-stress C output differed (${_sha_a} vs ${_sha_b})")
endif()

# Verify transitive pinning across macro -> helper1 -> helper2 (2+ hops):
# helper2 must remain pinned and evaluate to true so use_2 stores 7u, never 1u.
set(_h_lines "")
foreach(_i RANGE 1 29)
    string(APPEND _h_lines "    (setq r (logand #xFFFFFFFF (+ r (logxor r ${_i}))))\n")
endforeach()
set(_trans_lisp "${OUT}/macro_trans.lisp")
file(WRITE "${_trans_lisp}"
    "(defpackage :core (:use :cl))\n"
    "(in-package :core)\n"
    "(defvar *acc* 0)\n"
    "(declaim (type (unsigned-byte 32) *acc*))\n"
    "(defun helper ()\n"
    "  (let ((r 0))\n"
    "    (declare (type (unsigned-byte 32) r))\n"
    "${_h_lines}"
    "    (setq r (logand #xFFFFFFFF 41))\n"
    "    (< r 100)))\n"
    "(defun bar (x) (declare (type (unsigned-byte 32) x)) (if (helper) 7 x))\n"
    "(defmacro asked () (bar 1))\n"
    "(defun use-1 (x) (declare (type (unsigned-byte 32) x)) (setq *acc* (bar x)) 0)\n"
    "(defun use-2 () (setq *acc* (asked)) 0)\n"
    "(defvar *ctil-engines* (list (cons 'eng (list (cons 'use-1 \"use_1\") (cons 'use-2 \"use_2\")))))\n"
    "(%engine 'eng)\n")
execute_process(COMMAND ${CTIL} --emit ${OUT}/macro_trans.c --engine eng ${_trans_lisp}
    OUTPUT_VARIABLE _out_t ERROR_VARIABLE _err_t RESULT_VARIABLE _rc_t)
if(NOT _rc_t EQUAL 0)
    message(FATAL_ERROR "ctil_memory: transitive macro helper failed (${_rc_t}):\n${_out_t}${_err_t}")
endif()
file(READ "${OUT}/macro_trans.c" _trans_c)
if(NOT _trans_c MATCHES "f_core__use_2_[0-9]+\\(void\\)[^}]*7u")
    message(FATAL_ERROR "ctil_memory: transitive macro helper evaluated wrong value in use_2:\n${_trans_c}")
endif()

# Verify fail-closed error when an indirectly reached function whose body was released
# is evaluated via intern/funcall during a later macro expansion (never silently NIL).
set(_dyn_eval_lisp "${OUT}/dropped_eval.lisp")
file(WRITE "${_dyn_eval_lisp}"
    "(defpackage :core (:use :cl))\n"
    "(in-package :core)\n"
    "(defvar *acc* 0)\n"
    "(declaim (type (unsigned-byte 32) *acc*))\n"
    "(defun dyn-helper (x)\n"
    "  (declare (type (unsigned-byte 32) x))\n"
    "  (let ((r x))\n"
    "    (declare (type (unsigned-byte 32) r))\n"
    "${_h_lines}"
    "    r))\n"
    "(defun use-1 (x) (declare (type (unsigned-byte 32) x)) (setq *acc* (dyn-helper x)) 0)\n"
    "(defmacro call-dyn ()\n"
    "  (let ((sym (intern (concatenate 'string \"DYN-\" \"HELPER\") (find-package :core))))\n"
    "    (funcall (symbol-function sym) 1)))\n"
    "(defun use-2 () (setq *acc* (call-dyn)) 0)\n"
    "(defvar *ctil-engines* (list (cons 'eng (list (cons 'use-1 \"use_1\") (cons 'use-2 \"use_2\")))))\n"
    "(%engine 'eng)\n")
execute_process(COMMAND ${CTIL} --emit ${OUT}/dropped_eval.c --engine eng ${_dyn_eval_lisp}
    OUTPUT_VARIABLE _out_de ERROR_VARIABLE _err_de RESULT_VARIABLE _rc_de)
if(_rc_de EQUAL 0)
    message(FATAL_ERROR "ctil_memory: expected non-zero exit when evaluating dropped function DYN-HELPER")
endif()
if(NOT _err_de MATCHES "DYN-HELPER" OR NOT _err_de MATCHES "released")
    message(FATAL_ERROR "ctil_memory: expected error naming dropped function DYN-HELPER, got:\n${_err_de}")
endif()

# Verify fail-closed error when a macro emits a runtime call to a dropped function from a different caller.
set(_dyn_call_lisp "${OUT}/dropped_call.lisp")
file(WRITE "${_dyn_call_lisp}"
    "(defpackage :core (:use :cl))\n"
    "(in-package :core)\n"
    "(defvar *acc* 0)\n"
    "(declaim (type (unsigned-byte 32) *acc*))\n"
    "(defun dyn-helper (x)\n"
    "  (declare (type (unsigned-byte 32) x))\n"
    "  (let ((r x))\n"
    "    (declare (type (unsigned-byte 32) r))\n"
    "${_h_lines}"
    "    r))\n"
    "(defun use-1 (x) (declare (type (unsigned-byte 32) x)) (setq *acc* (dyn-helper x)) 0)\n"
    "(defmacro call-dyn-lower ()\n"
    "  (list (intern (concatenate 'string \"DYN-\" \"HELPER\") (find-package :core)) 1))\n"
    "(defun use-2 () (setq *acc* (call-dyn-lower)) 0)\n"
    "(defvar *ctil-engines* (list (cons 'eng (list (cons 'use-1 \"use_1\") (cons 'use-2 \"use_2\")))))\n"
    "(%engine 'eng)\n")
execute_process(COMMAND ${CTIL} --emit ${OUT}/dropped_call.c --engine eng ${_dyn_call_lisp}
    OUTPUT_VARIABLE _out_dc ERROR_VARIABLE _err_dc RESULT_VARIABLE _rc_dc)
if(_rc_dc EQUAL 0)
    message(FATAL_ERROR "ctil_memory: expected non-zero exit when calling dropped function DYN-HELPER from USE-2")
endif()
if(NOT _err_dc MATCHES "DYN-HELPER" OR NOT _err_dc MATCHES "released")
    message(FATAL_ERROR "ctil_memory: expected error naming dropped function DYN-HELPER, got:\n${_err_dc}")
endif()
