# SPDX-License-Identifier: GPL-3.0-or-later
# LoongArch (src/isa/loongarch): encoding coverage and encoder round-trip
# (loongarch_enc), integer/memory/atomic/system semantics (loongarch_sem),
# floating-point semantics (loongarch_fpu; loongarch_fpnan: NaN operands and
# FCSR0), assembled program evaluated and
# lowered to C99 (loongarch_prog, lower_loongarch), cost model (loongarch_cost),
# and LA32 32-bit model (loongarch_la32). Checking gen/opcodes.lisp against
# tools/isagen/loongarch.lisp is loongarch_regen (with -DXSPE_REGEN=ON).
set(la_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(loongarch_enc ${XSPE_CORE} ${XSPE_LOONGARCH} ${la_t}/enc.lisp)
xspe_eval_test(loongarch_sem ${XSPE_CORE} ${XSPE_LOONGARCH} ${la_t}/sem.lisp)
xspe_eval_test(loongarch_fpu ${XSPE_CORE} ${XSPE_LOONGARCH} ${la_t}/fpu.lisp)
xspe_eval_test(loongarch_fpnan ${XSPE_CORE} ${XSPE_LOONGARCH} ${la_t}/fpnan.lisp)
xspe_eval_test(loongarch_prog ${XSPE_CORE} ${XSPE_LOONGARCH} ${la_t}/prog.lisp ${la_t}/run.lisp)
xspe_lower_test(loongarch ${XSPE_CORE} ${XSPE_LOONGARCH} ${la_t}/prog.lisp)
xspe_eval_test(loongarch_cost ${XSPE_CORE} ${XSPE_LOONGARCH} ${la_t}/cost.lisp)

xspe_loongarch_files(la32_files la32)
xspe_eval_test(loongarch_la32 ${XSPE_CORE} ${la32_files} ${la_t}/model32.lisp)
