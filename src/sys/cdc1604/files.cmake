# SPDX-License-Identifier: GPL-3.0-or-later
# The CDC 1604's hardware around its 48-bit central processor (src/sys/cdc1604/README.md):
# package (package.lisp), six buffered I/O channels, console typewriter and paper tape
# reader/punch (io.lisp), octal core image loader (loader.lisp), and reset / run loop
# (loop.lisp).
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/io.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loader.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp)
