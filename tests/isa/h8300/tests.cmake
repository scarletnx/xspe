# SPDX-License-Identifier: GPL-3.0-or-later
# The Hitachi/Renesas H8/300 family (src/isa/h8300): decoding and encoders across all
# four models, concrete execution semantics, a program evaluated and lowered to C, and
# gen/opcodes.lisp against a fresh run of tools/isagen/h8300.lisp.
set(h8300_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(h8300_enc ${XSPE_CORE} ${XSPE_H8300} ${h8300_t}/run.lisp ${h8300_t}/enc.lisp)
xspe_eval_test(h8300_sem ${XSPE_CORE} ${XSPE_H8300} ${h8300_t}/run.lisp ${h8300_t}/sem.lisp)
xspe_eval_test(h8300_prog ${XSPE_CORE} ${XSPE_H8300} ${h8300_t}/prog.lisp ${h8300_t}/main.lisp)
xspe_lower_test(h8300 ${XSPE_CORE} ${XSPE_H8300} ${h8300_t}/prog.lisp)

# gen/opcodes.lisp against a fresh run of its generator: h8300_regen (tools/isagen/sources.cmake)
