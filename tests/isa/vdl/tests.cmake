# SPDX-License-Identifier: GPL-3.0-or-later
# A pixel of the 3DO (src/isa/vdl/pixel.lisp) against the text that drew it before: some lines of 24
# random pictures evaluated, all lines of 64 lowered. The graph's function is made here, with the search.
set(vdl_t ${CMAKE_CURRENT_LIST_DIR})
set(vdl_judge ${XSPE_CORE} ${XSPE_VDL} ${XSPE_ISEL_CORE} ${XSPE_ISEL_GRV} ${PROJECT_SOURCE_DIR}/src/isel/grvrun.lisp
    ${PROJECT_SOURCE_DIR}/tests/grv/judge.lisp ${XSPE_PIXEL_SEARCH})
xspe_eval_test(vdl_pixel ${vdl_judge} ${vdl_t}/few.lisp ${vdl_t}/pixel.lisp ${PROJECT_SOURCE_DIR}/tests/grv/run.lisp)
xspe_lower_test(vdl_pixel ${vdl_judge} ${vdl_t}/all.lisp ${vdl_t}/pixel.lisp)
