# SPDX-License-Identifier: GPL-3.0-or-later
if(XSPE_MACHINE STREQUAL "cdi")
    xspe_eval_test(cdi_dev ${XSPE_LISP} ${CMAKE_CURRENT_LIST_DIR}/dev.lisp)
endif()
