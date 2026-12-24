# SPDX-License-Identifier: GPL-3.0-or-later
# The picture of Sega's System 16B (src/isa/s16vid/README.md): a pixel as instructions.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/s16.lisp)
