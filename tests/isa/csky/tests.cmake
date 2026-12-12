# SPDX-License-Identifier: GPL-3.0-or-later
# The C-SKY family (src/isa/csky): encoding/decoding round-trips for all seven
# models (ck610..ck860), concrete instruction semantics (ABIv1, ABIv2 16/32-bit,
# exceptions and FPUv2/FPUv3), programs evaluated and lowered to C99, and
# gen/opcodes.lisp regeneration check (csky_regen).
set(csky_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(csky_enc ${XSPE_CORE} ${XSPE_CSKY} ${csky_t}/run.lisp ${csky_t}/enc.lisp)
xspe_eval_test(csky_sem ${XSPE_CORE} ${XSPE_CSKY} ${csky_t}/run.lisp ${csky_t}/sem.lisp)
xspe_eval_test(csky_prog ${XSPE_CORE} ${XSPE_CSKY} ${csky_t}/prog.lisp ${csky_t}/main.lisp)
xspe_lower_test(csky ${XSPE_CORE} ${XSPE_CSKY} ${csky_t}/prog.lisp)
