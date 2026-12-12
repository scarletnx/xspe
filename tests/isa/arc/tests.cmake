# SPDX-License-Identifier: GPL-3.0-or-later
# Synopsys ARC (src/isa/arc): encoding coverage and encoder round-trip
# (arc_enc), integer/LIMM/memory/atomic/AUX/delay-slot/LP semantics (arc_sem),
# mixed 16/32-bit program evaluated and lowered to C99 (arc_prog, lower_arc),
# cost model (arc_cost), and ARC 700 model (arc_700). Checking gen/opcodes.lisp
# against tools/isagen/arc.lisp is arc_regen (with -DXSPE_REGEN=ON).
set(arc_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(arc_enc ${XSPE_CORE} ${XSPE_ARC} ${arc_t}/enc.lisp)
xspe_eval_test(arc_sem ${XSPE_CORE} ${XSPE_ARC} ${arc_t}/sem.lisp)
xspe_eval_test(arc_prog ${XSPE_CORE} ${XSPE_ARC} ${arc_t}/prog.lisp ${arc_t}/run.lisp)
xspe_lower_test(arc ${XSPE_CORE} ${XSPE_ARC} ${arc_t}/prog.lisp)
xspe_eval_test(arc_cost ${XSPE_CORE} ${XSPE_ARC} ${arc_t}/cost.lisp)

xspe_arc_files(arc700_files arc700)
xspe_eval_test(arc_700 ${XSPE_CORE} ${arc700_files} ${arc_t}/model700.lisp)
