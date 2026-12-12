# SPDX-License-Identifier: GPL-3.0-or-later
# The AMD Am29000 / Am29050 RISC family (src/isa/amd29k): decoding and encoders across both
# models (am29000, am29050), concrete execution semantics, a program evaluated and lowered to C,
# and gen/opcodes.lisp against a fresh run of tools/isagen/amd29k.lisp.
set(amd29k_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(amd29k_enc ${XSPE_CORE} ${XSPE_AMD29K} ${amd29k_t}/run.lisp ${amd29k_t}/enc.lisp)
xspe_eval_test(amd29k_sem ${XSPE_CORE} ${XSPE_AMD29K} ${amd29k_t}/run.lisp ${amd29k_t}/sem.lisp)
xspe_eval_test(amd29k_prog ${XSPE_CORE} ${XSPE_AMD29K} ${amd29k_t}/prog.lisp ${amd29k_t}/main.lisp)
xspe_lower_test(amd29k ${XSPE_CORE} ${XSPE_AMD29K} ${amd29k_t}/prog.lisp)

# gen/opcodes.lisp against a fresh run of its generator: amd29k_regen (tools/isagen/sources.cmake)
