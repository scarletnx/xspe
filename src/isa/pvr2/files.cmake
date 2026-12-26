# SPDX-License-Identifier: GPL-3.0-or-later
# The drawing of the PowerVR2 (CLX2) as instructions at three rates
# (src/isa/pvr2/README.md): a triangle's set-up, its rows, its pixels.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/state.lisp
    ${CMAKE_CURRENT_LIST_DIR}/pixel.lisp
    ${CMAKE_CURRENT_LIST_DIR}/prim.lisp)
