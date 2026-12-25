# SPDX-License-Identifier: GPL-3.0-or-later
# Atari 7800 ProSystem (src/sys/a7800/README.md).
if(NOT DEFINED XSPE_A7800HW_MODEL_FILES)
    xspe_machine_revisions(a7800hw ${CMAKE_CURRENT_LIST_DIR} a7800_ntsc)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_A7800HW_MODEL_FILES}
    ${CMAKE_CURRENT_LIST_DIR}/sched.lisp
    ${CMAKE_CURRENT_LIST_DIR}/audio.lisp
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/riot.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cart.lisp
    ${XSPE_CORE_BUSMAP}
    ${CMAKE_CURRENT_LIST_DIR}/mem.lisp
    ${CMAKE_CURRENT_LIST_DIR}/present.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp)
