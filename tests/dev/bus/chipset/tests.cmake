# SPDX-License-Identifier: GPL-3.0-or-later
# PC chipsets and super I/Os as tables (src/dev/bus/chipset, src/dev/io/superio).
set(xspe_chipset_saved ${XSPE_LISP})
set(XSPE_LISP)
include(${PROJECT_SOURCE_DIR}/src/dev/bus/chipset/files.cmake)
set(xspe_chipset_files ${XSPE_LISP})
set(XSPE_LISP ${xspe_chipset_saved})
xspe_eval_test(dev_chipset ${XSPE_CORE} ${XSPE_LIB} ${xspe_chipset_files} ${CMAKE_CURRENT_LIST_DIR}/chipset.lisp)
