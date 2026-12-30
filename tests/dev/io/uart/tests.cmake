# SPDX-License-Identifier: GPL-3.0-or-later
# National Semiconductor 16550 UART tests (src/dev/io/uart).
set(xspe_uart_saved ${XSPE_LISP})
set(XSPE_LISP)
include(${PROJECT_SOURCE_DIR}/src/dev/dev/files.cmake)
include(${PROJECT_SOURCE_DIR}/src/dev/io/uart/files.cmake)
set(xspe_uart_files ${XSPE_LISP})
set(XSPE_LISP ${xspe_uart_saved})
xspe_eval_test(dev_io_uart ${XSPE_CORE} ${XSPE_LIB} ${xspe_uart_files} ${CMAKE_CURRENT_LIST_DIR}/uart.lisp)
