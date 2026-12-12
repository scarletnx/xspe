# SPDX-License-Identifier: GPL-3.0-or-later
# TI MSP430 / MSP430X (src/isa/msp430): encoding coverage & round-trips, full
# addressing modes, constant generators, BCD DADD, MSP430X extension words,
# MOVA/ADDA/SUBA/CMPA/CALLA/PUSHM/POPM/RR*M semantics, assembled program
# evaluated and lowered to C, classic 16-bit model (msp430) and generic CPU cost.
# gen/opcodes.lisp against tools/isagen/msp430.lisp is msp430_regen.
set(msp430_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(msp430_enc ${XSPE_CORE} ${XSPE_MSP430} ${msp430_t}/enc.lisp)
xspe_eval_test(msp430_sem ${XSPE_CORE} ${XSPE_MSP430} ${msp430_t}/sem.lisp)
xspe_eval_test(msp430_prog ${XSPE_CORE} ${XSPE_MSP430} ${msp430_t}/prog.lisp ${msp430_t}/run.lisp)
xspe_lower_test(msp430 ${XSPE_CORE} ${XSPE_MSP430} ${msp430_t}/prog.lisp)
xspe_eval_test(msp430_cost ${XSPE_CORE} ${XSPE_MSP430} ${msp430_t}/cost.lisp)

# Classic 16-bit MSP430 model (msp430)
xspe_msp430_files(msp430_16_files msp430)
xspe_eval_test(msp430_16 ${XSPE_CORE} ${msp430_16_files} ${msp430_t}/model16.lisp)
