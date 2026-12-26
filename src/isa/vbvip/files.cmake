# SPDX-License-Identifier: GPL-3.0-or-later
# What the VB's video processor draws (src/isa/vbvip/README.md), as instructions.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/pixel.lisp
    ${CMAKE_CURRENT_LIST_DIR}/prim.lisp
    ${CMAKE_CURRENT_LIST_DIR}/draw.lisp)
