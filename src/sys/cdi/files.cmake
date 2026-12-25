# SPDX-License-Identifier: GPL-3.0-or-later
# Philips CD-i file list (src/sys/cdi/README.md).
if(NOT DEFINED XSPE_CDI_MODEL_FILES)
    xspe_machine_revisions(cdi ${CMAKE_CURRENT_LIST_DIR} cdi220)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_CDI_MODEL_FILES}
    ${CMAKE_CURRENT_LIST_DIR}/sched.lisp
    ${CMAKE_CURRENT_LIST_DIR}/scc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/mcd212.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cdic.lisp
    ${CMAKE_CURRENT_LIST_DIR}/slave.lisp
    ${XSPE_CORE_BUSMAP}
    ${CMAKE_CURRENT_LIST_DIR}/bus.lisp
    ${CMAKE_CURRENT_LIST_DIR}/present.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loader.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp)
