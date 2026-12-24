# SPDX-License-Identifier: GPL-3.0-or-later
# The 3DO's video display list hardware (src/isa/vdl/README.md): a pixel of a line as instructions.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/pixel.lisp)
