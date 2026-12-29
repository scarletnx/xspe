# SPDX-License-Identifier: GPL-3.0-or-later
# The TI TMS320C6000 (C6x) family (src/isa/c6x): encoding/decoding round-trips
# for all five models (c62x, c64x, c64xp, c67x, c674x), concrete semantics
# (predication, dual A/B register files + cross-path, .D addressing modes,
# C64x SIMD, C67x/C674x IEEE 754 float, branches & MVC), the examples of the CPU
# manual cycle by cycle (c6x_ex), packets, delay slots, interrupts and exceptions
# (c6x_pipe), the loop buffer (c6x_loop), compact instructions (c6x_compact), programs evaluated and
# lowered to C99, and gen/opcodes.lisp regeneration check (c6x_regen).
set(c6x_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(c6x_enc ${XSPE_CORE} ${XSPE_C6X} ${c6x_t}/run.lisp ${c6x_t}/enc.lisp)
xspe_eval_test(c6x_sem ${XSPE_CORE} ${XSPE_C6X} ${c6x_t}/run.lisp ${c6x_t}/sem.lisp)
xspe_eval_test(c6x_ex ${XSPE_CORE} ${XSPE_C6X} ${c6x_t}/run.lisp ${c6x_t}/ex.lisp)
xspe_eval_test(c6x_pipe ${XSPE_CORE} ${XSPE_C6X} ${c6x_t}/run.lisp ${c6x_t}/pipe.lisp)
xspe_eval_test(c6x_loop ${XSPE_CORE} ${XSPE_C6X} ${c6x_t}/run.lisp ${c6x_t}/pipe.lisp ${c6x_t}/loop.lisp)
xspe_eval_test(c6x_compact ${XSPE_CORE} ${XSPE_C6X} ${c6x_t}/run.lisp ${c6x_t}/pipe.lisp ${c6x_t}/compact.lisp)
xspe_eval_test(c6x_prog ${XSPE_CORE} ${XSPE_C6X} ${c6x_t}/prog.lisp ${c6x_t}/main.lisp)
xspe_lower_test(c6x ${XSPE_CORE} ${XSPE_C6X} ${c6x_t}/prog.lisp)
