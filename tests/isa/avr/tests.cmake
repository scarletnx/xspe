# SPDX-License-Identifier: GPL-3.0-or-later
# Atmel/Microchip AVR (src/isa/avr): encodings against LLVM 23.1.6 and
# exhaustive 65,536-word decode table check, semantics on every instruction
# (including FIPS 46-3 DES), assembled program evaluated and lowered to C,
# model variants (avr5, avrtiny) and generic CPU cost model.
# gen/opcodes.lisp against tools/isagen/avr.lisp is avr_regen (tools/isagen/sources.cmake).
set(avr_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(avr_enc ${XSPE_CORE} ${XSPE_AVR} ${avr_t}/enc.lisp)
xspe_eval_test(avr_sem ${XSPE_CORE} ${XSPE_AVR} ${avr_t}/sem.lisp)
xspe_eval_test(avr_prog ${XSPE_CORE} ${XSPE_AVR} ${avr_t}/prog.lisp ${avr_t}/run.lisp)
xspe_lower_test(avr ${XSPE_CORE} ${XSPE_AVR} ${avr_t}/prog.lisp)
xspe_eval_test(avr_cost ${XSPE_CORE} ${XSPE_AVR} ${avr_t}/cost.lisp)

# classic enhanced 16-bit PC model (avr5) and reduced core (avrtiny)
xspe_avr_files(avr5_files avr5)
xspe_eval_test(avr5_model ${XSPE_CORE} ${avr5_files} ${avr_t}/model5.lisp)
xspe_avr_files(avrtiny_files avrtiny)
xspe_eval_test(avrtiny_model ${XSPE_CORE} ${avrtiny_files} ${avr_t}/modeltiny.lisp)
