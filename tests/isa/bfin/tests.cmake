# SPDX-License-Identifier: GPL-3.0-or-later
# Analog Devices Blackfin (src/isa/bfin): encodings against GNU binutils 2.44
# and exhaustive 65,536-word 16-bit decode check, semantics on all 38 formats
# (ALU, DIVS/DIVQ, DAG circular & BREV, DSP MAC/40-bit accumulators, video
# byte ops, hardware loops, 64-bit parallel multi-issue packets), assembled
# program evaluated and lowered to C, and generic CPU cost model.
# gen/opcodes.lisp against tools/isagen/bfin.lisp is bfin_regen (tools/isagen/sources.cmake).
set(bfin_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(bfin_enc ${XSPE_CORE} ${XSPE_BFIN} ${bfin_t}/enc.lisp)
xspe_eval_test(bfin_sem ${XSPE_CORE} ${XSPE_BFIN} ${bfin_t}/sem.lisp)
xspe_eval_test(bfin_prog ${XSPE_CORE} ${XSPE_BFIN} ${bfin_t}/prog.lisp ${bfin_t}/run.lisp)
xspe_lower_test(bfin ${XSPE_CORE} ${XSPE_BFIN} ${bfin_t}/prog.lisp)
xspe_eval_test(bfin_cost ${XSPE_CORE} ${XSPE_BFIN} ${bfin_t}/cost.lisp)
