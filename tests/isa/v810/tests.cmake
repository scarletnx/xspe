# SPDX-License-Identifier: GPL-3.0-or-later
# NEC V810 / VUE (src/isa/v810): all 91 encodings & encoder round-trips, integer,
# multiply/divide, bit-string, branch/call, memory/I/O/CAXI, system registers,
# IEEE 754 single FPU & VUE extensions (XB/XH/REV/MPYHW), assembled program
# evaluated and lowered to C, base V810 model (v810) and generic CPU cost.
# gen/opcodes.lisp against tools/isagen/v810.lisp is v810_regen.
set(v810_t ${CMAKE_CURRENT_LIST_DIR})
xspe_v810_files(v810_vue_files v810vue)
xspe_eval_test(v810_enc ${XSPE_CORE} ${v810_vue_files} ${v810_t}/enc.lisp)
xspe_eval_test(v810_sem ${XSPE_CORE} ${v810_vue_files} ${v810_t}/sem.lisp)
xspe_eval_test(v810_fpu ${XSPE_CORE} ${v810_vue_files} ${v810_t}/fpu.lisp)
xspe_eval_test(v810_prog ${XSPE_CORE} ${v810_vue_files} ${v810_t}/prog.lisp ${v810_t}/run.lisp)
xspe_lower_test(v810 ${XSPE_CORE} ${v810_vue_files} ${v810_t}/prog.lisp)
xspe_eval_test(v810_cost ${XSPE_CORE} ${v810_vue_files} ${v810_t}/cost.lisp)

# Base NEC V810 model (uPD70732 without VUE extensions)
xspe_v810_files(v810_base_files v810)
xspe_eval_test(v810_base ${XSPE_CORE} ${v810_base_files} ${v810_t}/modelv810.lisp)
