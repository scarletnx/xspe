# SPDX-License-Identifier: GPL-3.0-or-later
# The Williams 6809 board's video (src/isa/wmsvideo/README.md): a pixel of its picture as instructions.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/pixel.lisp)
