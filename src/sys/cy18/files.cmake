# SPDX-License-Identifier: GPL-3.0-or-later
# CDC Cyber 18 / 1700 machine files (src/sys/cy18/README.md): OpenSIMH CDC
# peripherals (dev/bus/cdcchan, dev/storage/cdc6681, dev/io/cdccon, dev/io/ttysimh),
# package & hardware revisions, and A/Q channel OpenSIMH adapter (simhdev.lisp).
if(NOT DEFINED XSPE_CY18HW_MODEL_FILES)
    xspe_machine_revisions(cy18hw ${CMAKE_CURRENT_LIST_DIR} cy18_20)
endif()
include(${CMAKE_CURRENT_LIST_DIR}/../../dev/dev/files.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../../dev/bus/cdcchan/files.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../../dev/storage/cdc6681/files.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../../dev/io/cdccon/files.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../../dev/io/ttysimh/files.cmake)
list(REMOVE_DUPLICATES XSPE_LISP)
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_CY18HW_MODEL_FILES}
    ${CMAKE_CURRENT_LIST_DIR}/simhdev.lisp)
