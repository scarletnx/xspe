# SPDX-License-Identifier: GPL-3.0-or-later
# The firmware's flash chips (src/dev/storage/romflash), in every build. dev_romflash evaluates
# tests/dev/storage/romflash/romflash.lisp.
set(xspe_romflash_saved ${XSPE_LISP})
set(XSPE_LISP)
include(${PROJECT_SOURCE_DIR}/src/dev/dev/files.cmake)
include(${PROJECT_SOURCE_DIR}/src/dev/storage/romflash/files.cmake)
set(xspe_romflash_files ${XSPE_LISP})
set(XSPE_LISP ${xspe_romflash_saved})
xspe_eval_test(dev_romflash ${XSPE_CORE} ${XSPE_LIB} ${xspe_romflash_files} ${CMAKE_CURRENT_LIST_DIR}/romflash.lisp)
