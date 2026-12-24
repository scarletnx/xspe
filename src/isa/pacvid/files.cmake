# SPDX-License-Identifier: GPL-3.0-or-later
# The picture of the 224 x 288 Z80 board (src/isa/pacvid/README.md): a pixel as instructions.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/screen.lisp)
