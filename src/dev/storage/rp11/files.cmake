# SPDX-License-Identifier: GPL-3.0-or-later
# DEC RP11 (RP02/RP03) and MASSBUS RP04/05/06/07/RM02/03/05/80 disk controllers.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/rp11.lisp)
