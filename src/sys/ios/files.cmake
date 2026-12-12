# SPDX-License-Identifier: GPL-3.0-or-later
# Apple iOS AArch64 EL0 HLE machine (src/sys/ios/README.md):
# 24 MHz counter & 39-bit wide guest memory (sched.lisp), 320x240 display scan-out (present.lisp),
# Darwin/XNU ARM64 svc #0x80 BSD/Mach syscalls, TLS & libSystem stubs (darwin.lisp),
# Mach-O 64-bit & chained-fixup loader (loader.lisp), and EL0 exception/frame run loop (loop.lisp).
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sched.lisp
    ${CMAKE_CURRENT_LIST_DIR}/present.lisp
    ${CMAKE_CURRENT_LIST_DIR}/darwin.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loader.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp)
