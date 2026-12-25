# SPDX-License-Identifier: GPL-3.0-or-later
# CDC Cyber 180 Virtual State machine (src/sys/cy180/README.md):
# OpenSIMH CDC peripherals (dev/bus/cdcchan, dev/storage/cdc6681, dev/io/cdccon, dev/io/ttysimh),
# package & hardware revisions, OpenSIMH peripheral channel adapter (simhdev.lisp),
# console/channel I/O and monitor traps (io.lisp), segmented PVA MMU and 4 KiB page tables
# (mem.lisp), hex image loader (loader.lisp), and power-on reset / run loop (loop.lisp).
if(NOT DEFINED XSPE_CY180HW_MODEL_FILES)
    xspe_machine_revisions(cy180hw ${CMAKE_CURRENT_LIST_DIR} cy860)
endif()
include(${CMAKE_CURRENT_LIST_DIR}/../../dev/dev/files.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../../dev/bus/cdcchan/files.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../../dev/storage/cdc6681/files.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../../dev/io/cdccon/files.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../../dev/io/ttysimh/files.cmake)
list(REMOVE_DUPLICATES XSPE_LISP)
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_CY180HW_MODEL_FILES}
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/simhdev.lisp
    ${CMAKE_CURRENT_LIST_DIR}/io.lisp
    ${CMAKE_CURRENT_LIST_DIR}/mem.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loader.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp)
