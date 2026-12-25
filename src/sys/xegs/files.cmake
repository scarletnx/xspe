# SPDX-License-Identifier: GPL-3.0-or-later
# Atari XE Game System (XEGS) (src/sys/xegs/README.md).
if(NOT DEFINED XSPE_XEGSHW_MODEL_FILES)
    xspe_machine_revisions(xegshw ${CMAKE_CURRENT_LIST_DIR} xegs_ntsc)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_XEGSHW_MODEL_FILES}
    ${CMAKE_CURRENT_LIST_DIR}/sched.lisp
    ${CMAKE_CURRENT_LIST_DIR}/audio.lisp
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/antic.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loader.lisp
    ${XSPE_CORE_BUSMAP}
    ${CMAKE_CURRENT_LIST_DIR}/mem.lisp
    ${CMAKE_CURRENT_LIST_DIR}/present.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp)
