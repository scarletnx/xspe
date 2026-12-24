# SPDX-License-Identifier: GPL-3.0-or-later
# The picture of Capcom's CPS-A and CPS-B (src/isa/cpsa/README.md): a pixel as instructions.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cps1.lisp)
