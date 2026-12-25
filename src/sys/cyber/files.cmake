# SPDX-License-Identifier: GPL-3.0-or-later
# The mainframe of the CDC 6000 and Cyber 170 series (src/sys/cyber/README.md), shared by
# the machines cdc6600, cy175 and cy865 (XSPE_MACHINE_BASE sys/cyber): OpenSIMH CDC
# peripherals (dev/bus/cdcchan, dev/storage/cdc6681, dev/io/cdccon, dev/io/ttysimh),
# the package and hardware revisions, the machine's model file (XSPE_CYBER_MODEL), then
# the channels, the equipment, the deadstart, the barrel, the status and control register,
# and the OpenSIMH peripheral channel adapter (simhdev.lisp).
if(NOT DEFINED XSPE_CYBERHW_MODEL_FILES)
    xspe_machine_revisions(cyberhw ${CMAKE_CURRENT_LIST_DIR} cy175)
endif()
include(${CMAKE_CURRENT_LIST_DIR}/../../dev/dev/files.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../../dev/bus/cdcchan/files.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../../dev/storage/cdc6681/files.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../../dev/io/cdccon/files.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../../dev/io/ttysimh/files.cmake)
list(REMOVE_DUPLICATES XSPE_LISP)
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_CYBERHW_MODEL_FILES}
    ${XSPE_CORE_COMMANDS}
    ${XSPE_CYBER_MODEL}
    ${CMAKE_CURRENT_LIST_DIR}/chan.lisp
    ${CMAKE_CURRENT_LIST_DIR}/console.lisp
    ${CMAKE_CURRENT_LIST_DIR}/mt679.lisp
    ${CMAKE_CURRENT_LIST_DIR}/mt669.lisp
    ${CMAKE_CURRENT_LIST_DIR}/dd844.lisp
    ${CMAKE_CURRENT_LIST_DIR}/dstart.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp
    ${CMAKE_CURRENT_LIST_DIR}/scr.lisp
    ${CMAKE_CURRENT_LIST_DIR}/simhdev.lisp)
