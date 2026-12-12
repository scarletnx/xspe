# SPDX-License-Identifier: GPL-3.0-or-later
# Infineon TriCore (TC1.3 through TC1.6.2, src/isa/tricore):
# encoding/decoding round-trips against gen/opcodes.lisp and gen/csfr.lisp,
# concrete semantics across all five CPU models, and a program evaluated and lowered to C99.
set(tricore_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(tricore_enc ${XSPE_CORE} ${XSPE_TRICORE} ${tricore_t}/enc.lisp)
xspe_eval_test(tricore_sem ${XSPE_CORE} ${XSPE_TRICORE} ${tricore_t}/sem.lisp)
xspe_eval_test(tricore_prog ${XSPE_CORE} ${XSPE_TRICORE} ${tricore_t}/prog.lisp ${tricore_t}/main.lisp)
xspe_tricore_files(tricore_tc162_files "tc162")
xspe_lower_test(tricore_tc162 ${XSPE_CORE} ${tricore_tc162_files} ${tricore_t}/prog.lisp)
# gen/opcodes.lisp and gen/csfr.lisp against a fresh run of tools/isagen/tricore.lisp:
# tricore_opcodes_regen, tricore_csfr_regen (tools/isagen/sources.cmake)
