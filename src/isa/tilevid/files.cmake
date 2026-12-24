# SPDX-License-Identifier: GPL-3.0-or-later
# The pictures of arcade boards of tile maps and sprites (src/isa/tilevid/README.md): a pixel as instructions.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/tilevid.lisp
    ${CMAKE_CURRENT_LIST_DIR}/boards.lisp)
