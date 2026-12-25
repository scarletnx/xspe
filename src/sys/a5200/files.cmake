# SPDX-License-Identifier: GPL-3.0-or-later
# Atari 5200 SuperSystem (src/sys/a5200/README.md).
if(NOT DEFINED XSPE_A5200HW_MODEL_FILES)
    xspe_machine_revisions(a5200hw ${CMAKE_CURRENT_LIST_DIR} a5200_4port)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_A5200HW_MODEL_FILES}
    ${CMAKE_CURRENT_LIST_DIR}/sched.lisp
    ${CMAKE_CURRENT_LIST_DIR}/audio.lisp
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/antic.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cart.lisp
    ${XSPE_CORE_BUSMAP}
    ${CMAKE_CURRENT_LIST_DIR}/mem.lisp
    ${CMAKE_CURRENT_LIST_DIR}/present.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp)
