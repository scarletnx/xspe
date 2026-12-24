# SPDX-License-Identifier: GPL-3.0-or-later
# The picture of the board with a star field (src/isa/galaxvid/README.md): a pixel as instructions.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/screen.lisp)
