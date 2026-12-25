# SPDX-License-Identifier: GPL-3.0-or-later
# CDC Cyber 200 Model 205 machine (src/sys/cy205/README.md):
# OpenSIMH CDC peripherals (dev/bus/cdcchan, dev/storage/cdc6681, dev/io/cdccon, dev/io/ttysimh),
# package & hardware revisions, OpenSIMH station peripheral adapter (simhdev.lisp),
# station processor channel/console I/O and monitor EXJ (io.lisp), bit-addressed 64-bit word
# memory and 4 KiB page table (mem.lisp), hex loader (loader.lisp), and reset / run loop (loop.lisp).
if(NOT DEFINED XSPE_CY205HW_MODEL_FILES)
    xspe_machine_revisions(cy205hw ${CMAKE_CURRENT_LIST_DIR} cy205_2p)
endif()
include(${CMAKE_CURRENT_LIST_DIR}/../../dev/dev/files.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../../dev/bus/cdcchan/files.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../../dev/storage/cdc6681/files.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../../dev/io/cdccon/files.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../../dev/io/ttysimh/files.cmake)
list(REMOVE_DUPLICATES XSPE_LISP)
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_CY205HW_MODEL_FILES}
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/simhdev.lisp
    ${CMAKE_CURRENT_LIST_DIR}/io.lisp
    ${CMAKE_CURRENT_LIST_DIR}/mem.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loader.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp)
