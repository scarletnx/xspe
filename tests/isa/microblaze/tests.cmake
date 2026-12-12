# SPDX-License-Identifier: GPL-3.0-or-later
# Xilinx/AMD MicroBlaze (src/isa/microblaze): encoding coverage and encoder
# round-trips, full integer/IMM/LL-SC/MSR/SPR/FSL/delay-slot semantics,
# IEEE 754 single-precision FPU semantics, assembled program evaluated and
# lowered to C, little-endian model (mbel) and generic CPU cost model.
# gen/opcodes.lisp against tools/isagen/microblaze.lisp is microblaze_regen
# (tools/isagen/sources.cmake).
set(mb_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(microblaze_enc ${XSPE_CORE} ${XSPE_MICROBLAZE} ${mb_t}/enc.lisp)
xspe_eval_test(microblaze_sem ${XSPE_CORE} ${XSPE_MICROBLAZE} ${mb_t}/sem.lisp)
xspe_eval_test(microblaze_fpu ${XSPE_CORE} ${XSPE_MICROBLAZE} ${mb_t}/fpu.lisp)
xspe_eval_test(microblaze_prog ${XSPE_CORE} ${XSPE_MICROBLAZE} ${mb_t}/prog.lisp ${mb_t}/run.lisp)
xspe_lower_test(microblaze ${XSPE_CORE} ${XSPE_MICROBLAZE} ${mb_t}/prog.lisp)
xspe_eval_test(microblaze_cost ${XSPE_CORE} ${XSPE_MICROBLAZE} ${mb_t}/cost.lisp)

# little-endian model (mbel)
xspe_microblaze_files(mbel_files mbel)
xspe_eval_test(microblaze_el ${XSPE_CORE} ${mbel_files} ${mb_t}/modelel.lisp)
