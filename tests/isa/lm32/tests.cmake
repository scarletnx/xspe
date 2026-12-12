# SPDX-License-Identifier: GPL-3.0-or-later
# LatticeMico32 (src/isa/lm32): all 62 encodings & encoder round-trips, integer
# ALU/compare/mul/div/barrel-shift/signext/memory/branch/CSR/exception semantics,
# assembled program evaluated and lowered to C, minimal model (lm32min) and cost.
# gen/opcodes.lisp against tools/isagen/lm32.lisp is lm32_regen.
set(lm32_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(lm32_enc ${XSPE_CORE} ${XSPE_LM32} ${lm32_t}/enc.lisp)
xspe_eval_test(lm32_sem ${XSPE_CORE} ${XSPE_LM32} ${lm32_t}/sem.lisp)
xspe_eval_test(lm32_prog ${XSPE_CORE} ${XSPE_LM32} ${lm32_t}/prog.lisp ${lm32_t}/run.lisp)
xspe_lower_test(lm32 ${XSPE_CORE} ${XSPE_LM32} ${lm32_t}/prog.lisp)
xspe_eval_test(lm32_cost ${XSPE_CORE} ${XSPE_LM32} ${lm32_t}/cost.lisp)

# Minimal LatticeMico32 model (lm32min)
xspe_lm32_files(lm32min_files lm32min)
xspe_eval_test(lm32_min ${XSPE_CORE} ${lm32min_files} ${lm32_t}/modelmin.lisp)
