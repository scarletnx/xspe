# SPDX-License-Identifier: GPL-3.0-or-later
# The CDC 3300's hardware around its 24-bit central processor (src/sys/cdc3300/README.md):
# package (package.lisp), 262K 24-bit core, Page Index File relocation and bank control,
# six buffered 18-bit data channels, console typewriter, paper tape and card reader (io.lisp),
# 24-bit octal core image loader (loader.lisp), and reset / run loop (loop.lisp).
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/io.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loader.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp)
