# SPDX-License-Identifier: GPL-3.0-or-later
# The CDC 1604 and the 3000 series after it (src/sys/cdc48/README.md), shared by the machines cdc1604, cdc3300 and
# cdc3600 (XSPE_MACHINE_BASE sys/cdc48): OpenSIMH CDC peripherals (dev/bus/cdcchan, dev/storage/cdc6681,
# dev/io/cdccon, dev/io/ttysimh), the package and hardware revisions, the machine's row
# (XSPE_CDC48_MACHINE, its model.lisp), core/console/equipment/channels (io.lisp), OpenSIMH peripheral
# wiring (simhdev.lisp), octal core image loader (loader.lisp), and reset/step/slice (loop.lisp).
if(NOT DEFINED XSPE_CDC48HW_MODEL_FILES)
    xspe_machine_revisions(cdc48hw ${CMAKE_CURRENT_LIST_DIR} m1604)
endif()
include(${CMAKE_CURRENT_LIST_DIR}/../../dev/dev/files.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../../dev/bus/cdcchan/files.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../../dev/storage/cdc6681/files.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../../dev/io/cdccon/files.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../../dev/io/ttysimh/files.cmake)
list(REMOVE_DUPLICATES XSPE_LISP)
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_CDC48HW_MODEL_FILES}
    ${XSPE_CDC48_MACHINE}
    ${CMAKE_CURRENT_LIST_DIR}/io.lisp
    ${CMAKE_CURRENT_LIST_DIR}/simhdev.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loader.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp)
