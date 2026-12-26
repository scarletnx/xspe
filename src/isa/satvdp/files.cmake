# SPDX-License-Identifier: GPL-3.0-or-later
# What the Saturn's VDP1 and VDP2 draw (src/isa/satvdp/README.md): a pixel as instructions.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/vdp1.lisp
    ${CMAKE_CURRENT_LIST_DIR}/vdp2.lisp)
