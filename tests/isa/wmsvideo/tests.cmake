# SPDX-License-Identifier: GPL-3.0-or-later
# A pixel of the Williams board (src/isa/wmsvideo/pixel.lisp) against the text that drew it before: some lines of 24
# random pictures evaluated, all lines of 64 lowered. The graph's function is made here, with the search.
set(wmsvideo_t ${CMAKE_CURRENT_LIST_DIR})
set(wmsvideo_judge ${XSPE_CORE} ${XSPE_WMSVIDEO} ${XSPE_ISEL_CORE} ${XSPE_ISEL_GRV} ${PROJECT_SOURCE_DIR}/src/isel/grvrun.lisp
    ${PROJECT_SOURCE_DIR}/tests/grv/judge.lisp ${XSPE_PIXEL_SEARCH})
xspe_eval_test(wmsvideo_pixel ${wmsvideo_judge} ${wmsvideo_t}/few.lisp ${wmsvideo_t}/pixel.lisp ${PROJECT_SOURCE_DIR}/tests/grv/run.lisp)
xspe_lower_test(wmsvideo_pixel ${wmsvideo_judge} ${wmsvideo_t}/all.lisp ${wmsvideo_t}/pixel.lisp)
