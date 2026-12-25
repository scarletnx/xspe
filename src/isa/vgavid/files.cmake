# SPDX-License-Identifier: GPL-3.0-or-later
# Standard VGA and Bochs VBE picture (src/isa/vgavid/README.md).
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/pixel.lisp)
