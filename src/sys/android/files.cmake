# SPDX-License-Identifier: GPL-3.0-or-later
# Android arm64 HLE machine around AArch64 EL0 (src/sys/android/README.md):
# clocks and CPU state (sched.lisp), 39-bit wide address space with bionic TLS and heap/mmap
# allocators (mem.lisp), display surface scan-out and hashing (present.lisp), Linux AArch64
# SVC table and bionic HLE hooks (svc.lisp), ELF64 / ET_DYN dynamic loader (loader.lisp),
# and reset / run loop (loop.lisp).
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sched.lisp
    ${CMAKE_CURRENT_LIST_DIR}/mem.lisp
    ${CMAKE_CURRENT_LIST_DIR}/present.lisp
    ${CMAKE_CURRENT_LIST_DIR}/svc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loader.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp)
