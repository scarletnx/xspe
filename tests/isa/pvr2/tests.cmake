# SPDX-License-Identifier: GPL-3.0-or-later
# The PowerVR2's triangles by their programs (src/isa/pvr2) against how they were drawn by hand (before.lisp), on random
# states: every pixel's colour and depth, one texel a state, video memory whole, and each instruction left out in turn. A
# pixel at a time (pvr2_draw), and in lines of pixels by the loops that a kit has (pvr2_lines: loops.lisp, line.lisp).
set(pvr2_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(pvr2_draw ${XSPE_CORE} ${XSPE_PVR2} ${pvr2_t}/before.lisp ${pvr2_t}/few.lisp ${pvr2_t}/draw.lisp ${pvr2_t}/run.lisp)
xspe_lower_test(pvr2_draw ${XSPE_CORE} ${XSPE_PVR2} ${pvr2_t}/before.lisp ${pvr2_t}/draw.lisp)
xspe_lower_test(pvr2_lines ${XSPE_CORE} ${XSPE_PVR2} ${XSPE_ISEL_CORE} ${XSPE_ISEL_GRV} ${XSPE_PIXEL_SEARCH} ${XSPE_PIXEL_LOOPS}
    ${PROJECT_SOURCE_DIR}/src/isa/pvr2/loops.lisp ${PROJECT_SOURCE_DIR}/src/isa/pvr2/line.lisp ${pvr2_t}/before.lisp ${pvr2_t}/draw.lisp)
