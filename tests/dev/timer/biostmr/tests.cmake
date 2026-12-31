# SPDX-License-Identifier: GPL-3.0-or-later
# The BIOS timer (src/dev/timer/biostmr), in every build. dev_biostmr evaluates tests/dev/timer/biostmr/biostmr.lisp.
set(xspe_biostmr_saved ${XSPE_LISP})
set(XSPE_LISP)
include(${PROJECT_SOURCE_DIR}/src/dev/timer/biostmr/files.cmake)
set(xspe_biostmr_files ${XSPE_LISP})
set(XSPE_LISP ${xspe_biostmr_saved})
xspe_eval_test(dev_biostmr ${XSPE_CORE} ${XSPE_LIB} ${xspe_biostmr_files} ${CMAKE_CURRENT_LIST_DIR}/biostmr.lisp)
