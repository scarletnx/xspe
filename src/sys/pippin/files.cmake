# SPDX-License-Identifier: GPL-3.0-or-later
# Apple Bandai Pippin file list (src/sys/pippin/README.md).
if(NOT DEFINED XSPE_PIPPIN_MODEL_FILES)
    xspe_machine_revisions(pippin ${CMAKE_CURRENT_LIST_DIR} pippin-atmark)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_PIPPIN_MODEL_FILES}
    ${CMAKE_CURRENT_LIST_DIR}/sched.lisp
    ${CMAKE_CURRENT_LIST_DIR}/taos.lisp
    ${CMAKE_CURRENT_LIST_DIR}/audio.lisp
    ${CMAKE_CURRENT_LIST_DIR}/io.lisp
    ${CMAKE_CURRENT_LIST_DIR}/bus.lisp
    ${CMAKE_CURRENT_LIST_DIR}/present.lisp
    ${CMAKE_CURRENT_LIST_DIR}/boot.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp)
