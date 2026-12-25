# SPDX-License-Identifier: GPL-3.0-or-later
# Classic minicomputer Teletype ASR-33, paper-tape reader/punch, line printer & card reader block.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/ttysimh.lisp)
