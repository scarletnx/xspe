# SPDX-License-Identifier: GPL-3.0-or-later
# The picture of MOS's VIC-II (src/isa/vic2/README.md): a pixel as instructions.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/vic.lisp)
