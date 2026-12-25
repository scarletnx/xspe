# SPDX-License-Identifier: GPL-3.0-or-later
# Tiger Game.com (src/sys/gamecom/README.md, package SYS.GAMECOM).
if(NOT DEFINED XSPE_GAMECOM_MODEL_FILES)
    xspe_machine_revisions(gamecom ${CMAKE_CURRENT_LIST_DIR} gamecom)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_GAMECOM_MODEL_FILES}
    ${CMAKE_CURRENT_LIST_DIR}/sched.lisp
    ${CMAKE_CURRENT_LIST_DIR}/lcd.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sound.lisp
    ${XSPE_CORE_BUSMAP}
    ${CMAKE_CURRENT_LIST_DIR}/bus.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loader.lisp
    ${CMAKE_CURRENT_LIST_DIR}/present.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp)
list(REMOVE_DUPLICATES XSPE_LISP)
