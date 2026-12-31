# SPDX-License-Identifier: GPL-3.0-or-later
# PC chipsets: the form (chip.lisp), the tables (one file a maker), the super I/Os', the run-time engine.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/chip.lisp)
foreach(v intel sis via ali opti umc misc ide)
    list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/${v}.lisp)
endforeach()
include(${CMAKE_CURRENT_LIST_DIR}/../../io/superio/files.cmake)
list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/engine.lisp)
