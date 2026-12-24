# SPDX-License-Identifier: GPL-3.0-or-later
# The Atari 800's ANTIC and GTIA (src/isa/antic/README.md): a pixel of a line of their picture as instructions.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/pixel.lisp)
