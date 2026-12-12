# SPDX-License-Identifier: GPL-3.0-or-later
# Sunplus S+core (src/isa/score): Score7 (424/424) and Score3 (387/387)
# encoding coverage, round-trip decode, semantics, assembled program evaluated
# and lowered to C99, and generic CPU cost model.
# gen/opcodes.lisp against tools/isagen/score.lisp is score_regen (tools/isagen/sources.cmake).
set(score_t ${CMAKE_CURRENT_LIST_DIR})
xspe_score_files(xspe_score3_files score3)
xspe_eval_test(score_enc ${XSPE_CORE} ${XSPE_SCORE} ${score_t}/enc.lisp)
xspe_eval_test(score_sem ${XSPE_CORE} ${XSPE_SCORE} ${score_t}/sem.lisp)
xspe_eval_test(score_prog ${XSPE_CORE} ${XSPE_SCORE} ${score_t}/prog.lisp ${score_t}/run.lisp)
xspe_lower_test(score ${XSPE_CORE} ${XSPE_SCORE} ${score_t}/prog.lisp)
xspe_eval_test(score_cost ${XSPE_CORE} ${XSPE_SCORE} ${score_t}/cost.lisp)
xspe_eval_test(score3_model ${XSPE_CORE} ${xspe_score3_files} ${score_t}/score3.lisp)
