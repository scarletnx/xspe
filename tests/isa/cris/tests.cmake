# SPDX-License-Identifier: GPL-3.0-or-later
# Axis CRIS v10 / v32 (src/isa/cris): encoding coverage, exhaustive 65,536-word
# decode check, full semantics across ALU/multiply/swap/movem/delay-slots/CCS,
# assembled program evaluated and lowered to C, CRISv10 model variant (prefixes,
# PC=r15, descending movem, mstep) and generic CPU cost model.
# gen/opcodes.lisp against tools/isagen/cris.lisp is cris_regen (tools/isagen/sources.cmake).
set(cris_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(cris_enc ${XSPE_CORE} ${XSPE_CRIS} ${cris_t}/enc.lisp)
xspe_eval_test(cris_sem ${XSPE_CORE} ${XSPE_CRIS} ${cris_t}/sem.lisp)
xspe_eval_test(cris_prog ${XSPE_CORE} ${XSPE_CRIS} ${cris_t}/prog.lisp ${cris_t}/run.lisp)
xspe_lower_test(cris ${XSPE_CORE} ${XSPE_CRIS} ${cris_t}/prog.lisp)
xspe_eval_test(cris_cost ${XSPE_CORE} ${XSPE_CRIS} ${cris_t}/cost.lisp)

# CRISv10 (ETRAX 100 LX) model variant: BDAP/BIAP/DIP prefixes, PC in r15, mstep
xspe_cris_files(crisv10_files crisv10)
xspe_eval_test(crisv10_model ${XSPE_CORE} ${crisv10_files} ${cris_t}/model_v10.lisp)
