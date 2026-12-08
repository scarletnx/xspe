# SPDX-License-Identifier: GPL-3.0-or-later
# The Mii (package LIB.MII), in load order: the machines with Miis load it after LIB.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/db.lisp
    ${CMAKE_CURRENT_LIST_DIR}/model.lisp
    ${CMAKE_CURRENT_LIST_DIR}/tex.lisp
    ${CMAKE_CURRENT_LIST_DIR}/file.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cfl.lisp)
