# SPDX-License-Identifier: GPL-3.0-or-later
if(XSPE_MACHINE STREQUAL "hyperscan")
    xspe_eval_test(hyperscan_dev ${XSPE_LISP} ${CMAKE_CURRENT_LIST_DIR}/dev.lisp)
endif()
