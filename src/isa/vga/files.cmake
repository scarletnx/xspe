# SPDX-License-Identifier: GPL-3.0-or-later
# The std VGA's picture (src/isa/vga/README.md): a pixel as instructions.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/pixel.lisp)
