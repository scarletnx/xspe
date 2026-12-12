# SPDX-License-Identifier: GPL-3.0-or-later
# Mitsubishi/Renesas M32R (src/isa/m32r): encoding coverage and round-trip checks,
# full semantics across ALU, 56-bit DSP, memory, control flow, traps and parallel
# 16+16 packets, assembled program evaluated and lowered to C, base/m32rx model
# variants and generic CPU cost model.
# gen/opcodes.lisp against tools/isagen/m32r.lisp is m32r_regen (tools/isagen/sources.cmake).
set(m32r_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(m32r_enc ${XSPE_CORE} ${XSPE_M32R} ${m32r_t}/enc.lisp)
xspe_eval_test(m32r_sem ${XSPE_CORE} ${XSPE_M32R} ${m32r_t}/sem.lisp)
xspe_eval_test(m32r_prog ${XSPE_CORE} ${XSPE_M32R} ${m32r_t}/prog.lisp ${m32r_t}/run.lisp)
xspe_lower_test(m32r ${XSPE_CORE} ${XSPE_M32R} ${m32r_t}/prog.lisp)
xspe_eval_test(m32r_cost ${XSPE_CORE} ${XSPE_M32R} ${m32r_t}/cost.lisp)

# base M32R (single accumulator a0) and M32RX (dual accumulator, no M32R2 divb/remb)
xspe_m32r_files(m32r_base_files m32r)
xspe_eval_test(m32r_base_model ${XSPE_CORE} ${m32r_base_files} ${m32r_t}/model_base.lisp)
xspe_m32r_files(m32rx_files m32rx)
xspe_eval_test(m32rx_model ${XSPE_CORE} ${m32rx_files} ${m32r_t}/model_x.lisp)
