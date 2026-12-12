# SPDX-License-Identifier: GPL-3.0-or-later
# SPARC v7/v8/v9 (src/isa/sparc): encoding coverage and encoder round-trips,
# full integer/window/ASI/atomic/delay-slot/annulled-branch semantics, IEEE 754
# FPU semantics, assembled program evaluated and lowered to C, 32-bit SPARC v8
# model (sparcv8) and generic CPU cost model.
# gen/opcodes.lisp against tools/isagen/sparc.lisp is sparc_regen (tools/isagen/sources.cmake).
set(sparc_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(sparc_enc ${XSPE_CORE} ${XSPE_SPARC} ${sparc_t}/enc.lisp)
xspe_eval_test(sparc_sem ${XSPE_CORE} ${XSPE_SPARC} ${sparc_t}/sem.lisp)
xspe_eval_test(sparc_fpu ${XSPE_CORE} ${XSPE_SPARC} ${sparc_t}/fpu.lisp)
xspe_eval_test(sparc_prog ${XSPE_CORE} ${XSPE_SPARC} ${sparc_t}/prog.lisp ${sparc_t}/run.lisp)
xspe_lower_test(sparc ${XSPE_CORE} ${XSPE_SPARC} ${sparc_t}/prog.lisp)
xspe_eval_test(sparc_cost ${XSPE_CORE} ${XSPE_SPARC} ${sparc_t}/cost.lisp)

# 32-bit SPARC v8 model (sparcv8)
xspe_sparc_files(sparcv8_files sparcv8)
xspe_eval_test(sparc_v8 ${XSPE_CORE} ${sparcv8_files} ${sparc_t}/modelv8.lisp)
