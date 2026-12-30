# SPDX-License-Identifier: GPL-3.0-or-later
# IBM's Color/Graphics and Monochrome Display Adapters (src/dev/video/cga).
set(xspe_cga_saved ${XSPE_LISP})
set(XSPE_LISP)
include(${PROJECT_SOURCE_DIR}/src/dev/video/cga/files.cmake)
set(xspe_cga_files ${XSPE_LISP})
set(XSPE_LISP ${xspe_cga_saved})
xspe_eval_test(dev_cga ${XSPE_CORE} ${XSPE_LIB} ${xspe_cga_files} ${CMAKE_CURRENT_LIST_DIR}/cga.lisp)
