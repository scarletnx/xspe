# SPDX-License-Identifier: GPL-3.0-or-later
# The PICA200's shader units (src/isa/pica): the decoder against nihstro's opcodes, the float formats, each
# instruction on values; a vertex shader of our own evaluated and lowered (ctil --eval, golden output); the
# command processor on a command list of our own (pica_cmd).
set(pica_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(pica_sem ${XSPE_CORE} ${XSPE_PICA} ${pica_t}/util.lisp ${pica_t}/sem.lisp)
xspe_eval_test(pica_prog ${XSPE_CORE} ${XSPE_PICA} ${pica_t}/prog.lisp ${pica_t}/run.lisp)
xspe_eval_test(pica_cmd ${XSPE_CORE} ${XSPE_PICA} ${pica_t}/util.lisp ${pica_t}/cmd.lisp)
xspe_lower_test(pica ${XSPE_CORE} ${XSPE_PICA} ${pica_t}/prog.lisp)
# the reference PICA200 (src/isa/pica/raster.lisp, frag.lisp): triangles of our own rasterized into memory,
# their pixels against hand-worked values
xspe_eval_test(pica_raster ${XSPE_CORE} ${XSPE_PICA} ${pica_t}/util.lisp ${pica_t}/raster.lisp)
# the state planner (src/isa/pica/splan.lisp): wanted gfx state -> register writes, derived again and compared
xspe_eval_test(pica_splan ${XSPE_CORE} ${XSPE_PICA} ${pica_t}/util.lisp ${pica_t}/splan.lisp)
set_tests_properties(pica_splan PROPERTIES TIMEOUT 600)
# the command list writer (src/isa/pica/list.lisp): a list of our own written, then run by the command processor
xspe_eval_test(pica_list ${XSPE_CORE} ${XSPE_PICA} ${XSPE_PICA_GPU_HOST} ${pica_t}/util.lisp ${pica_t}/list.lisp)
# the reference PICA200's instructions (pixel.lisp) against how the same was written by hand (before.lisp), on random
# states, each instruction left out and spoiled in turn, and reads beside the place
xspe_eval_test(pica_draw ${XSPE_CORE} ${XSPE_PICA} ${pica_t}/draw_few.lisp ${pica_t}/before.lisp ${pica_t}/draw.lisp ${pica_t}/tri.lisp ${pica_t}/run-draw.lisp)
xspe_lower_test(pica_draw ${XSPE_CORE} ${XSPE_PICA} ${pica_t}/before.lisp ${pica_t}/draw.lisp ${pica_t}/tri.lisp)
