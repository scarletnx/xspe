# SPDX-License-Identifier: GPL-3.0-or-later
# LoongArch (src/isa/loongarch): encoding coverage and encoder round-trip
# (loongarch_enc), integer/memory/atomic/system semantics (loongarch_sem),
# floating-point semantics (loongarch_fpu; loongarch_fpnan: NaN operands and
# FCSR0), the LSX and LASX vector instructions (loongarch_vec, loongarch_lasx,
# loongarch_vecfp; vectab.lisp is their table for generators and their runner),
# assembled program evaluated and lowered to C99 (loongarch_prog,
# lower_loongarch), cost model (loongarch_cost), LA32 32-bit model (loongarch_la32), and the system build of the la464
# (loongarch_sys: XSPE_LOONGARCH_SYS). Checking gen/opcodes.lisp against
# tools/isagen/loongarch.lisp is loongarch_regen (with -DXSPE_REGEN=ON).
set(la_t ${CMAKE_CURRENT_LIST_DIR})
# the la64 model without the system build, whatever this build's machine takes
set(la_sys_saved ${XSPE_LOONGARCH_SYS})
set(XSPE_LOONGARCH_SYS OFF)
xspe_loongarch_files(la_files la64)
xspe_eval_test(loongarch_enc ${XSPE_CORE} ${la_files} ${la_t}/enc.lisp)
xspe_eval_test(loongarch_sem ${XSPE_CORE} ${la_files} ${la_t}/sem.lisp)
xspe_eval_test(loongarch_fpu ${XSPE_CORE} ${la_files} ${la_t}/fpu.lisp)
xspe_eval_test(loongarch_fpnan ${XSPE_CORE} ${la_files} ${la_t}/fpnan.lisp)
xspe_eval_test(loongarch_vec ${XSPE_CORE} ${la_files} ${la_t}/vectab.lisp ${la_t}/vec.lisp)
xspe_eval_test(loongarch_lasx ${XSPE_CORE} ${la_files} ${la_t}/vectab.lisp ${la_t}/lasx.lisp)
xspe_eval_test(loongarch_vecfp ${XSPE_CORE} ${la_files} ${la_t}/vectab.lisp ${la_t}/vecfp.lisp)
xspe_eval_test(loongarch_prog ${XSPE_CORE} ${la_files} ${la_t}/prog.lisp ${la_t}/run.lisp)
xspe_lower_test(loongarch ${XSPE_CORE} ${la_files} ${la_t}/prog.lisp)
xspe_eval_test(loongarch_cost ${XSPE_CORE} ${la_files} ${la_t}/cost.lisp)

# the la464 with LBT and LVZ (loongarch_lbt)
xspe_loongarch_files(la464bt_files la464bt)
xspe_eval_test(loongarch_lbt ${XSPE_CORE} ${la464bt_files} ${la_t}/lbt.lisp)
xspe_lower_test(loongarch_lbt ${XSPE_CORE} ${la464bt_files} ${la_t}/prog.lisp)

xspe_loongarch_files(la32_files la32)
xspe_eval_test(loongarch_la32 ${XSPE_CORE} ${la32_files} ${la_t}/model32.lisp)

set(XSPE_LOONGARCH_SYS ON)
xspe_loongarch_files(la464_sys_files la464)
set(XSPE_LOONGARCH_SYS ${la_sys_saved})
xspe_eval_test(loongarch_sys ${XSPE_CORE} ${la464_sys_files} ${la_t}/sys.lisp)
