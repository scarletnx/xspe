# SPDX-License-Identifier: GPL-3.0-or-later
# Arduino (AVR) board family file list (src/sys/avr/arduino/README.md).
if(NOT DEFINED XSPE_ARDUINO_MODEL_FILES)
    xspe_machine_revisions(arduino ${CMAKE_CURRENT_LIST_DIR} uno)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_ARDUINO_MODEL_FILES}
    ${CMAKE_CURRENT_LIST_DIR}/dev.lisp
    ${CMAKE_CURRENT_LIST_DIR}/mem.lisp
    ${CMAKE_CURRENT_LIST_DIR}/load.lisp)
