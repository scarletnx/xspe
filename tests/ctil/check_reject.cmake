# SPDX-License-Identifier: GPL-3.0-or-later
# ctil_check_reject (#5973): ctil --check runs the same global save-state and initialiser checks as ctil --emit
# (pass_in_state and emit_init via check_globals): thread-local globals in define-state (define-tls and
# define-host-var :tls) and malformed global initialisers are refused under --check, while a thread-local
# global excluded via define-run-variables is accepted.
# cmake -DCTIL=<ctil> -DRUN_CACHE=OFF "-DCORE=<core files>" -DREJECT=<tests/reject dir> -DOUT=<dir> -P check_reject.cmake
cmake_minimum_required(VERSION 3.28)
file(REMOVE_RECURSE ${OUT})
file(MAKE_DIRECTORY ${OUT})

function(expect_check_refuse label input_file expected_substr)
    execute_process(COMMAND ${CTIL} --check ${CORE} ${input_file}
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
    set(both "${out}${err}")
    if(rc EQUAL 0)
        message(FATAL_ERROR "${label}: ctil --check unexpectedly succeeded:\n${both}")
    endif()
    string(FIND "${both}" "${expected_substr}" at)
    if(at EQUAL -1)
        message(FATAL_ERROR "${label}: expected \"${expected_substr}\" in ctil --check output (exit ${rc}), got:\n${both}")
    endif()
    message("PASS ${label}: ${expected_substr}")
endfunction()

# 1. define-tls global inside a define-state package
expect_check_refuse("define-tls in define-state"
    "${REJECT}/statetls.lisp"
    "thread-local global *TLS-IN-STATE* cannot be in define-state")

# 2. define-host-var :tls inside a define-state package (even unreferenced by main)
file(WRITE ${OUT}/host_tls_state.lisp
"(defpackage :hosttls-test (:use :common-lisp :core))
(in-package :hosttls-test)
(declaim (type (unsigned-byte 32) *host-tls-in-state*))
(defvar *host-tls-in-state* 0)
(define-host-var *host-tls-in-state* \"host_tls_in_state\" :tls t)
(in-package :core)
(define-state :packages (:hosttls-test))
(define-entry main \"main\" ()
  (host-write-udec 0)
  (host-newline)
  nil)
")
expect_check_refuse("define-host-var :tls in define-state"
    "${OUT}/host_tls_state.lisp"
    "thread-local global *HOST-TLS-IN-STATE* cannot be in define-state")

# 3. Array, struct-slot array, and string global initialiser length mismatches (existing reject cases)
expect_check_refuse("glong under --check"
    "${REJECT}/glong.lisp"
    "array initialiser has 90000 elements, type says 80000")
expect_check_refuse("gslot under --check"
    "${REJECT}/gslot.lisp"
    "array initialiser has 70000 elements, type says 80000")
expect_check_refuse("gstrlong under --check"
    "${REJECT}/gstrlong.lisp"
    "array initialiser has 90000 elements, type says 80000")

# 4. Scalar integer initialiser type mismatch under --check
file(WRITE ${OUT}/bad_int_init.lisp
"(in-package :core)
(declaim (type (unsigned-byte 32) *bad-int*))
(defvar *bad-int* :oops)
(define-entry main \"main\" ()
  (host-write-udec *bad-int*)
  (host-newline)
  nil)
")
expect_check_refuse("bad scalar integer initialiser"
    "${OUT}/bad_int_init.lisp"
    "integer expected in initialiser, got :OOPS")

# 5. Struct global initialiser type mismatch under --check
file(WRITE ${OUT}/bad_struct_init.lisp
"(in-package :core)
(defstruct bad-st (x 0 :type (unsigned-byte 32)))
(declaim (type bad-st *bad-st*))
(defvar *bad-st* 0)
(define-entry main \"main\" ()
  (host-write-udec (bad-st-x *bad-st*))
  (host-newline)
  nil)
")
expect_check_refuse("bad struct initialiser"
    "${OUT}/bad_struct_init.lisp"
    "struct value expected in global initialiser")

# 6. Positive control: thread-local global excluded via define-run-variables passes --check
file(WRITE ${OUT}/tls_run_var_ok.lisp
"(defpackage :tlsok-test (:use :common-lisp :core))
(in-package :tlsok-test)
(declaim (type (unsigned-byte 32) *tls-ok*))
(defvar *tls-ok* 0)
(define-tls *tls-ok*)
(define-run-variables *tls-ok*)
(in-package :core)
(define-state :packages (:tlsok-test))
(define-entry main \"main\" ()
  (host-write-udec tlsok-test::*tls-ok*)
  (host-newline)
  nil)
")
execute_process(COMMAND ${CTIL} --check ${CORE} ${OUT}/tls_run_var_ok.lisp
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "define-run-variables excluded TLS global unexpectedly failed --check (exit ${rc}):\n${out}${err}")
endif()
message("PASS define-run-variables excluded TLS global accepted")
