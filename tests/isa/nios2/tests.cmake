# SPDX-License-Identifier: GPL-3.0-or-later
# Altera/Intel Nios II (R1 classic and R2/CDX, src/isa/nios2):
# encoding/decoding round-trips against gen/opcodes.lisp, concrete semantics
# across both CPU models (R1 & R2/CDX), and a program evaluated and lowered to C99.
set(nios2_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(nios2_enc ${XSPE_CORE} ${XSPE_NIOS2} ${nios2_t}/enc.lisp)
xspe_eval_test(nios2_sem ${XSPE_CORE} ${XSPE_NIOS2} ${nios2_t}/sem.lisp)
xspe_eval_test(nios2_prog ${XSPE_CORE} ${XSPE_NIOS2} ${nios2_t}/prog.lisp ${nios2_t}/main.lisp)
xspe_nios2_files(nios2_r2_files "r2")
xspe_lower_test(nios2_r2 ${XSPE_CORE} ${nios2_r2_files} ${nios2_t}/prog.lisp)
# gen/opcodes.lisp against a fresh run of tools/isagen/nios2.lisp: nios2_regen (tools/isagen/sources.cmake)
