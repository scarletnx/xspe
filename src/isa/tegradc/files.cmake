# SPDX-License-Identifier: GPL-3.0-or-later
# The Tegra display controller's picture (src/isa/tegradc/README.md): a pixel of its windows as instructions.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/pixel.lisp)
