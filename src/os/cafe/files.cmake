# SPDX-License-Identifier: GPL-3.0-or-later
# Cafe OS, the Wii U's operating system (README.md), in load order: the shared thread
# machinery (src/core/sched), the package, every call declared once, the thread scheduler
# state, and the calls that are implemented. The board gives its hooks after them
# (src/sys/wiiu/cafehw.lisp).
include(${CMAKE_CURRENT_LIST_DIR}/../../core/sched/files.cmake)
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/../svcdef.lisp
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/svc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/thread.lisp
    ${CMAKE_CURRENT_LIST_DIR}/fs.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gx2.lisp
    ${CMAKE_CURRENT_LIST_DIR}/snd.lisp
    ${CMAKE_CURRENT_LIST_DIR}/hle.lisp)
