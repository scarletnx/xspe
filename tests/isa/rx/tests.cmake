# SPDX-License-Identifier: GPL-3.0-or-later
# The Renesas RX family (src/isa/rx): encodings & encoders round-trip (rx_enc),
# concrete semantics across rxv1/rxv2/rxv3 (rx_sem), and a complete RX
# programme evaluated (rx_prog) and lowered to C (lower_rx_lower).
# gen/opcodes.lisp is cross-checked against tools/isagen/rx.lisp by rx_regen.
set(rx_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(rx_enc ${XSPE_CORE} ${XSPE_RX} ${rx_t}/run.lisp ${rx_t}/enc.lisp)
xspe_eval_test(rx_sem ${XSPE_CORE} ${XSPE_RX} ${rx_t}/run.lisp ${rx_t}/sem.lisp)
xspe_eval_test(rx_prog ${XSPE_CORE} ${XSPE_RX} ${rx_t}/prog.lisp ${rx_t}/main.lisp)
xspe_lower_test(rx_lower ${XSPE_CORE} ${XSPE_RX} ${rx_t}/prog.lisp)
