# SPDX-License-Identifier: GPL-3.0-or-later
# A Joy-Con attached to a console's rail (joycon.lisp): the packets of its
# UART, the HID reports in them, its flash's calibration and colours, its
# buttons and stick. On a serial line (src/dev/io/serial).
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_CORE_COMMANDS}
    ${CMAKE_CURRENT_LIST_DIR}/joycon.lisp)
