# SPDX-License-Identifier: GPL-3.0-or-later
# DEC VAX system bus adapters (SBI / CMI / VAXBI / XMI / CQBIC).
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/sbi.lisp)
