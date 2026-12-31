# SPDX-License-Identifier: GPL-3.0-or-later
# Hardware monitors of PC boards (hwmon.lisp). A machine lists dev/dev before it.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/hwmon.lisp)
