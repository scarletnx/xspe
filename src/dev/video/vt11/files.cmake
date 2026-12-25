# SPDX-License-Identifier: GPL-3.0-or-later
# DEC VT11 / VS60 vector display processor, VAXstation QVSS (VCB01), and QDSS (VCB02).
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/vt11.lisp
    ${CMAKE_CURRENT_LIST_DIR}/qvss.lisp
    ${CMAKE_CURRENT_LIST_DIR}/qdss.lisp)
