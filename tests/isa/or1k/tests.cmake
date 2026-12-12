# SPDX-License-Identifier: GPL-3.0-or-later
# OpenRISC 1000 (src/isa/or1k): encoding coverage and encoder round-trips,
# full ORBIS32 integer/MAC/SPR/LL-SC/delay-slot semantics, ORFPX32 + ORFPX64A32
# IEEE 754 FP semantics, assembled program evaluated and lowered to C, no-delay
# model (or32nd) and generic CPU cost model.
# gen/opcodes.lisp against tools/isagen/or1k.lisp is or1k_regen (tools/isagen/sources.cmake).
set(or1k_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(or1k_enc ${XSPE_CORE} ${XSPE_OR1K} ${or1k_t}/enc.lisp)
xspe_eval_test(or1k_sem ${XSPE_CORE} ${XSPE_OR1K} ${or1k_t}/sem.lisp)
xspe_eval_test(or1k_fpu ${XSPE_CORE} ${XSPE_OR1K} ${or1k_t}/fpu.lisp)
xspe_eval_test(or1k_prog ${XSPE_CORE} ${XSPE_OR1K} ${or1k_t}/prog.lisp ${or1k_t}/run.lisp)
xspe_lower_test(or1k ${XSPE_CORE} ${XSPE_OR1K} ${or1k_t}/prog.lisp)
xspe_eval_test(or1k_cost ${XSPE_CORE} ${XSPE_OR1K} ${or1k_t}/cost.lisp)

# no-delay-slot model (or32nd)
xspe_or1k_files(or32nd_files or32nd)
xspe_eval_test(or1k_nd ${XSPE_CORE} ${or32nd_files} ${or1k_t}/modelnd.lisp)
