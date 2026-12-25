# SPDX-License-Identifier: GPL-3.0-or-later
# Raspberry Pi (BCM2835/2836/2837/2711) hardware description.
if(NOT DEFINED XSPE_RASPI_MODEL_FILES)
    xspe_machine_revisions(raspi ${CMAKE_CURRENT_LIST_DIR} raspi3b)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_RASPI_MODEL_FILES}
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/soc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/boot.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp)
