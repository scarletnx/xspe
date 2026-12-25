# SPDX-License-Identifier: GPL-3.0-or-later
# MicroBlaze board family file list (src/sys/mblaze/boards/README.md).
if(NOT DEFINED XSPE_MBLAZE_MODEL_FILES)
    xspe_machine_revisions(mblaze ${CMAKE_CURRENT_LIST_DIR} s3adsp)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_MBLAZE_MODEL_FILES}
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/dev.lisp
    ${XSPE_CORE_BUSMAP}
    ${CMAKE_CURRENT_LIST_DIR}/mem.lisp
    ${CMAKE_CURRENT_LIST_DIR}/load.lisp)
