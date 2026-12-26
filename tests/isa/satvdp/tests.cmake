# SPDX-License-Identifier: GPL-3.0-or-later
# What the Saturn's VDP1 draws by its programs (src/isa/satvdp/vdp1.lisp) against how it was drawn by hand (before.lisp), on
# random commands: the whole frame buffer, and each instruction left out in turn. A pixel at a time (satvdp_draw), and in lines
# of pixels by the loops that a kit has (satvdp_lines: loops.lisp, line.lisp).
set(satvdp_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(satvdp_draw ${XSPE_CORE} ${XSPE_SATVDP} ${satvdp_t}/before.lisp ${satvdp_t}/few.lisp ${satvdp_t}/draw.lisp ${satvdp_t}/run.lisp)
xspe_lower_test(satvdp_draw ${XSPE_CORE} ${XSPE_SATVDP} ${satvdp_t}/before.lisp ${satvdp_t}/draw.lisp)
xspe_lower_test(satvdp_lines ${XSPE_CORE} ${XSPE_SATVDP} ${XSPE_ISEL_CORE} ${XSPE_ISEL_GRV} ${XSPE_PIXEL_SEARCH} ${XSPE_PIXEL_LOOPS}
    ${PROJECT_SOURCE_DIR}/src/isa/satvdp/loops.lisp ${PROJECT_SOURCE_DIR}/src/isa/satvdp/line.lisp ${satvdp_t}/before.lisp ${satvdp_t}/draw.lisp)
