# SPDX-License-Identifier: GPL-3.0-or-later
# The PA-RISC (HPPA) family (src/isa/hppa): encodings & encoders round-trip (hppa_enc),
# concrete semantics across hppa32 and hppa64 (hppa_sem), and a complete PA-RISC
# programme evaluated (hppa_prog) and lowered to C (hppa_lower).
# gen/opcodes.lisp is cross-checked against tools/isagen/hppa.lisp by hppa_regen.
set(hppa_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(hppa_enc ${XSPE_CORE} ${XSPE_HPPA} ${hppa_t}/run.lisp ${hppa_t}/enc.lisp)
xspe_eval_test(hppa_sem ${XSPE_CORE} ${XSPE_HPPA} ${hppa_t}/run.lisp ${hppa_t}/sem.lisp)
xspe_eval_test(hppa_prog ${XSPE_CORE} ${XSPE_HPPA} ${hppa_t}/prog.lisp ${hppa_t}/main.lisp)
xspe_lower_test(hppa_lower ${XSPE_CORE} ${XSPE_HPPA} ${hppa_t}/prog.lisp)
