# SPDX-License-Identifier: GPL-3.0-or-later
# Fujitsu FR-V VLIW (src/isa/frv): all 743 canonical CGEN encodings verified
# round-trip with 100% semantic coverage, semantics across integer/CC/predicated
# ALU, memory/SWAP, branches/LCR loops, IEEE 754 single/dual-single/double FPU,
# and 40-bit media SIMD, assembled VLIW packet program evaluated and lowered
# to C, and generic CPU cost model.
# gen/opcodes.lisp against tools/isagen/frv.lisp is frv_regen (tools/isagen/sources.cmake).
set(frv_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(frv_enc ${XSPE_CORE} ${XSPE_FRV} ${frv_t}/enc.lisp)
xspe_eval_test(frv_sem ${XSPE_CORE} ${XSPE_FRV} ${frv_t}/sem.lisp)
xspe_eval_test(frv_prog ${XSPE_CORE} ${XSPE_FRV} ${frv_t}/prog.lisp ${frv_t}/run.lisp)
xspe_lower_test(frv ${XSPE_CORE} ${XSPE_FRV} ${frv_t}/prog.lisp)
xspe_eval_test(frv_cost ${XSPE_CORE} ${XSPE_FRV} ${frv_t}/cost.lisp)
