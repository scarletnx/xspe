# SPDX-License-Identifier: GPL-3.0-or-later
# DEC VAX machine family files in load order (src/sys/vax/README.md).
if(NOT DEFINED XSPE_VAXSYS_MODEL_FILES)
    xspe_machine_revisions(vaxsys ${CMAKE_CURRENT_LIST_DIR} uvax3900)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_VAXSYS_MODEL_FILES}
    ${CMAKE_CURRENT_LIST_DIR}/model.lisp
    ${XSPE_CORE_BUSMAP}
    ${CMAKE_CURRENT_LIST_DIR}/board.lisp
    ${CMAKE_CURRENT_LIST_DIR}/bus.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp)
