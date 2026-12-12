# SPDX-License-Identifier: GPL-3.0-or-later
# The CDC 3600's hardware around its 48-bit banked central processor (src/sys/cdc3600/README.md):
# package (package.lisp), 262K banked core, bank/bounds control, six buffered 18-bit data channels,
# console typewriter, paper tape and card reader (io.lisp), multi-bank octal core image loader
# (loader.lisp), and reset / run loop (loop.lisp).
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/io.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loader.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp)
