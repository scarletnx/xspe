# SPDX-License-Identifier: GPL-3.0-or-later
# AMD/Xilinx Zynq / ZynqMP / Versal board family hardware description.
if(NOT DEFINED XSPE_XILINX_MODEL_FILES)
    xspe_machine_revisions(xilinx ${CMAKE_CURRENT_LIST_DIR} zcu102)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_XILINX_MODEL_FILES}
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/soc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/boot.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp)
