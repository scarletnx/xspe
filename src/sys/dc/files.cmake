# SPDX-License-Identifier: GPL-3.0-or-later
# The Dreamcast's hardware around its SH-4 (src/sys/dc/README.md): clocks and memory layout
# (sched.lisp), picture hashing (present.lisp), Holly System Bus and SH-4 P4 peripherals
# (holly.lisp), PowerVR2 registers and framebuffer scan-out (pvr.lisp), 29-bit physical + P4
# memory map and SH-4 bus hooks (bus.lisp), 1ST_READ.BIN / ELF32 loader (loader.lisp), and
# power-on reset / run loop (loop.lisp).
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sched.lisp
    ${CMAKE_CURRENT_LIST_DIR}/present.lisp
    ${CMAKE_CURRENT_LIST_DIR}/holly.lisp
    ${CMAKE_CURRENT_LIST_DIR}/pvr.lisp
    ${CMAKE_CURRENT_LIST_DIR}/bus.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loader.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp)
