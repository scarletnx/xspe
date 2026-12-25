# SPDX-License-Identifier: GPL-3.0-or-later
# DEC PDP-11 machine family files in load order (src/sys/pdp11/README.md).
if(NOT DEFINED XSPE_PDP11SYS_MODEL_FILES)
    xspe_machine_revisions(pdp11sys ${CMAKE_CURRENT_LIST_DIR} 1170)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_PDP11SYS_MODEL_FILES}
    ${CMAKE_CURRENT_LIST_DIR}/model.lisp
    ${XSPE_CORE_BUSMAP}
    ${CMAKE_CURRENT_LIST_DIR}/board.lisp
    ${CMAKE_CURRENT_LIST_DIR}/bus.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp)
