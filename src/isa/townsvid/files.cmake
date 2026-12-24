# SPDX-License-Identifier: GPL-3.0-or-later
# The picture of the board with two bitmaps and 1024 sprites (src/isa/townsvid/README.md): a pixel as instructions.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/screen.lisp)
