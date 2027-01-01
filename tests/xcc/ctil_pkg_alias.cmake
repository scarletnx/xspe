# SPDX-License-Identifier: GPL-3.0-or-later
# Regression test for #6776:
# 1. Verify xcc_ctil_kit passes @${kit_rsp} (preserving --package-alias for multi-recompiler kits like nx).
# 2. Verify xcc-built ctil handles @rsp + --package-alias / --package-alias-clear identically to host-CC ctil.
cmake_minimum_required(VERSION 3.28)

list(FIND KIT_ARGS "@${KIT_RSP}" _rsp_at)
if(_rsp_at LESS 0)
    message(FATAL_ERROR "xcc_ctil_kit ARGS must pass @${KIT_RSP} (not raw kit_lisp), got: ${KIT_ARGS}")
endif()

file(MAKE_DIRECTORY "${OUT}")
file(WRITE "${OUT}/pkg.lisp" "(defpackage :rec (:use :cl))\n(in-package :rec)\n(defvar *who* (package-name *package*))\n")
file(WRITE "${OUT}/check.lisp" "(format t \"A=~A B=~A~%\" rec::*who* (symbol-value (find-symbol \"*WHO*\" :rec-second)))\n")
file(WRITE "${OUT}/alias.rsp" "${OUT}/pkg.lisp\n--package-alias\nrec=rec-second\n${OUT}/pkg.lisp\n--package-alias-clear\n${OUT}/check.lisp\n")

execute_process(COMMAND "${CC_CTIL}" --eval "@${OUT}/alias.rsp"
    RESULT_VARIABLE rc_cc OUTPUT_VARIABLE out_cc ERROR_VARIABLE err_cc)
if(NOT rc_cc EQUAL 0)
    message(FATAL_ERROR "host ctil failed on @rsp --package-alias (rc=${rc_cc}):\n${out_cc}${err_cc}")
endif()

execute_process(COMMAND "${XCC_CTIL}" --eval "@${OUT}/alias.rsp"
    RESULT_VARIABLE rc_xcc OUTPUT_VARIABLE out_xcc ERROR_VARIABLE err_xcc)
if(NOT rc_xcc EQUAL 0)
    message(FATAL_ERROR "xcc-built ctil failed on @rsp --package-alias (rc=${rc_xcc}):\n${out_xcc}${err_xcc}")
endif()

if(NOT out_cc STREQUAL "A=REC B=REC-SECOND\n" OR NOT out_xcc STREQUAL out_cc)
    message(FATAL_ERROR "mismatch on @rsp --package-alias:\n  host: [${out_cc}]\n  xcc:  [${out_xcc}]")
endif()
message(STATUS "xcc_ctil_pkg_alias: OK (${out_xcc})")
