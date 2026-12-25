# SPDX-License-Identifier: GPL-3.0-or-later
# ASPEED & Nuvoton BMC family hardware description.
if(NOT DEFINED XSPE_ASPEED_MODEL_FILES)
    xspe_machine_revisions(aspeed ${CMAKE_CURRENT_LIST_DIR} ast2600)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_ASPEED_MODEL_FILES}
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/soc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/boot.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp)
