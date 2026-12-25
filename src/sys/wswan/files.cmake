# SPDX-License-Identifier: GPL-3.0-or-later
# Bandai WonderSwan / WonderSwan Color / SwanCrystal (src/sys/wswan/README.md, package SYS.WSWAN).
if(NOT DEFINED XSPE_WSWAN_MODEL_FILES)
    xspe_machine_revisions(wswan ${CMAKE_CURRENT_LIST_DIR} wscolor)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_WSWAN_MODEL_FILES}
    ${CMAKE_CURRENT_LIST_DIR}/sched.lisp
    ${CMAKE_CURRENT_LIST_DIR}/ppu.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sound.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cart.lisp
    ${CMAKE_CURRENT_LIST_DIR}/bus.lisp
    ${CMAKE_CURRENT_LIST_DIR}/present.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp)
list(REMOVE_DUPLICATES XSPE_LISP)
