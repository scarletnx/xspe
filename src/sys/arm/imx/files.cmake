# SPDX-License-Identifier: GPL-3.0-or-later
# NXP/Freescale i.MX board family hardware description.
if(NOT DEFINED XSPE_IMX_MODEL_FILES)
    xspe_machine_revisions(imx ${CMAKE_CURRENT_LIST_DIR} sabrelt)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_IMX_MODEL_FILES}
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/soc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/boot.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp)
