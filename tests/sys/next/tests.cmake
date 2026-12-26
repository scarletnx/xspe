# SPDX-License-Identifier: GPL-3.0-or-later
if(XSPE_MACHINE STREQUAL "next")
    xspe_eval_test(next_dev ${XSPE_LISP} ${CMAKE_CURRENT_LIST_DIR}/dev.lisp)
endif()
