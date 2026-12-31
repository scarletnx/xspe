# SPDX-License-Identifier: GPL-3.0-or-later
# The PC's timer, interrupt controller and clock (src/dev/timer/i8254, src/dev/irq/i8259, src/dev/timer/rtc), in every
# build. dev_i8254 evaluates tests/dev/timer/i8254/i8254.lisp.
set(xspe_i8254_saved ${XSPE_LISP})
set(XSPE_LISP)
foreach(d dev/dev dev/timer/i8254 dev/irq/i8259 dev/timer/rtc)
    include(${PROJECT_SOURCE_DIR}/src/${d}/files.cmake)
endforeach()
set(xspe_i8254_files ${XSPE_LISP})
set(XSPE_LISP ${xspe_i8254_saved})
xspe_eval_test(dev_i8254 ${XSPE_CORE} ${XSPE_LIB} ${xspe_i8254_files} ${CMAKE_CURRENT_LIST_DIR}/i8254.lisp)
