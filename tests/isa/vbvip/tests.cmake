# SPDX-License-Identifier: GPL-3.0-or-later
# the VB's drawing by its rules (src/isa/vbvip) against the same by hand on random worlds and objects: a pixel at a time,
# and in lines of pixels (loops.lisp, line.lisp)
set(vbvip_t ${xspe_tests}/isa/vbvip)
set(vbvip_draws ${vbvip_t}/before.lisp ${vbvip_t}/pixel.lisp)
xspe_eval_test(vbvip_draw ${XSPE_CORE} ${XSPE_VBVIP} ${vbvip_draws} ${vbvip_t}/run.lisp)
xspe_lower_test(vbvip_draw ${XSPE_CORE} ${XSPE_VBVIP} ${vbvip_draws})
xspe_eval_test(vbvip_lines ${XSPE_CORE} ${XSPE_VBVIP} ${XSPE_ISEL_CORE} ${XSPE_ISEL_GRV} ${XSPE_PIXEL_SEARCH} ${XSPE_PIXEL_LOOPS}
    ${PROJECT_SOURCE_DIR}/src/isa/vbvip/loops.lisp ${PROJECT_SOURCE_DIR}/src/isa/vbvip/line.lisp ${vbvip_draws} ${vbvip_t}/run.lisp)
xspe_lower_test(vbvip_lines ${XSPE_CORE} ${XSPE_VBVIP} ${XSPE_ISEL_CORE} ${XSPE_ISEL_GRV} ${XSPE_PIXEL_SEARCH} ${XSPE_PIXEL_LOOPS}
    ${PROJECT_SOURCE_DIR}/src/isa/vbvip/loops.lisp ${PROJECT_SOURCE_DIR}/src/isa/vbvip/line.lisp ${vbvip_draws})
