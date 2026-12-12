# SPDX-License-Identifier: GPL-3.0-or-later
# Matsushita/Panasonic MN10300 / AM33 / AM33-2 (src/isa/mn10300):
# encodings & round-trips (mn10300_enc), semantics across integer/MAC/DSP/FPU (mn10300_sem),
# full assembled programme evaluated (mn10300_prog) & lowered to C (lower_mn10300),
# cost model (mn10300_cost), and per-model tests (mn10300_am30_model, mn10300_am33_model).
# gen/opcodes.lisp is cross-checked against tools/isagen/mn10300.lisp by mn10300_regen.
set(mn_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(mn10300_enc ${XSPE_CORE} ${XSPE_MN10300} ${mn_t}/run.lisp ${mn_t}/enc.lisp)
xspe_eval_test(mn10300_sem ${XSPE_CORE} ${XSPE_MN10300} ${mn_t}/run.lisp ${mn_t}/sem.lisp)
xspe_eval_test(mn10300_prog ${XSPE_CORE} ${XSPE_MN10300} ${mn_t}/prog.lisp ${mn_t}/main.lisp)
xspe_lower_test(mn10300 ${XSPE_CORE} ${XSPE_MN10300} ${mn_t}/prog.lisp)
xspe_eval_test(mn10300_cost ${XSPE_CORE} ${XSPE_MN10300} ${mn_t}/cost.lisp)

xspe_mn10300_files(mn_am30_files mn10300)
xspe_eval_test(mn10300_am30_model ${XSPE_CORE} ${mn_am30_files} ${mn_t}/run.lisp ${mn_t}/model_am30.lisp)
xspe_mn10300_files(mn_am33_files am33)
xspe_eval_test(mn10300_am33_model ${XSPE_CORE} ${mn_am33_files} ${mn_t}/run.lisp ${mn_t}/model_am33.lisp)
