# SPDX-License-Identifier: GPL-3.0-or-later
# NeXTcube / NeXTstation file list (src/sys/next/README.md).
if(NOT DEFINED XSPE_NEXT_MODEL_FILES)
    xspe_machine_revisions(next ${CMAKE_CURRENT_LIST_DIR} next-cube040)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_NEXT_MODEL_FILES}
    ${CMAKE_CURRENT_LIST_DIR}/sched.lisp
    ${CMAKE_CURRENT_LIST_DIR}/dma.lisp
    ${CMAKE_CURRENT_LIST_DIR}/dsp56k.lisp
    ${CMAKE_CURRENT_LIST_DIR}/io.lisp
    ${CMAKE_CURRENT_LIST_DIR}/video.lisp
    ${XSPE_CORE_BUSMAP}
    ${CMAKE_CURRENT_LIST_DIR}/bus.lisp
    ${CMAKE_CURRENT_LIST_DIR}/present.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loader.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp)
