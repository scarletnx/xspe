# SPDX-License-Identifier: GPL-3.0-or-later
# Atari Lynx / Lynx II (src/sys/lynx/README.md, package SYS.LYNX).
if(NOT DEFINED XSPE_LYNX_MODEL_FILES)
    xspe_machine_revisions(lynx ${CMAKE_CURRENT_LIST_DIR} lynx2)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_LYNX_MODEL_FILES}
    ${CMAKE_CURRENT_LIST_DIR}/sched.lisp
    ${CMAKE_CURRENT_LIST_DIR}/suzy.lisp
    ${CMAKE_CURRENT_LIST_DIR}/mikey.lisp
    ${XSPE_CORE_BUSMAP}
    ${CMAKE_CURRENT_LIST_DIR}/bus.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loader.lisp
    ${CMAKE_CURRENT_LIST_DIR}/present.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp)
list(REMOVE_DUPLICATES XSPE_LISP)
