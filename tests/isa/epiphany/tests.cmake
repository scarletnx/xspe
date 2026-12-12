# SPDX-License-Identifier: GPL-3.0-or-later
# Adapteva Epiphany (src/isa/epiphany): encodings & round-trips (epiphany_enc),
# concrete semantics across integer/bitfield/memory/testset/special-regs/FPU/IALU2 (epiphany_sem),
# full assembled programme evaluated (epiphany_prog) & lowered to native C (lower_epiphany),
# and cost model (epiphany_cost). gen/opcodes.lisp is cross-checked by epiphany_regen.
set(ep_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(epiphany_enc ${XSPE_CORE} ${XSPE_EPIPHANY} ${ep_t}/run.lisp ${ep_t}/enc.lisp)
xspe_eval_test(epiphany_sem ${XSPE_CORE} ${XSPE_EPIPHANY} ${ep_t}/run.lisp ${ep_t}/sem.lisp)
xspe_eval_test(epiphany_prog ${XSPE_CORE} ${XSPE_EPIPHANY} ${ep_t}/prog.lisp ${ep_t}/main.lisp)
xspe_lower_test(epiphany ${XSPE_CORE} ${XSPE_EPIPHANY} ${ep_t}/prog.lisp)
xspe_eval_test(epiphany_cost ${XSPE_CORE} ${XSPE_EPIPHANY} ${ep_t}/cost.lisp)
