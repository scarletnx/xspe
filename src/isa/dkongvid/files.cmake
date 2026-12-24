# SPDX-License-Identifier: GPL-3.0-or-later
# The picture of the TKG4 board (src/isa/dkongvid/README.md): a pixel as instructions.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/screen.lisp)
