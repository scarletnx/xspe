# SPDX-License-Identifier: GPL-3.0-or-later
# S-100 (88-DCDD, 88-HDSK, Tarbell), Intel iSBC 201/202, and DEC RK8E/RF08/RP10/RH20 storage controllers.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/simhdisk.lisp)
