# SPDX-License-Identifier: GPL-3.0-or-later
# DEC TM11/TU10 and TS11/TSV05/TS05 magnetic tape controllers with SIMH .tap framing.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/tm11.lisp)
