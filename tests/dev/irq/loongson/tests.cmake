# SPDX-License-Identifier: GPL-3.0-or-later
# The Loongson board devices: EIOINTC, PCH-PIC, IPI, the LS7A clock, ACPI GED (src/dev/irq, src/dev/timer, src/dev/misc).
set(xspe_loongson_saved ${XSPE_LISP})
set(XSPE_LISP)
include(${PROJECT_SOURCE_DIR}/src/dev/dev/files.cmake)
foreach(device irq/eiointc irq/pchpic irq/laipi timer/ls7artc misc/ged)
    include(${PROJECT_SOURCE_DIR}/src/dev/${device}/files.cmake)
endforeach()
set(xspe_loongson_files ${XSPE_LISP})
set(XSPE_LISP ${xspe_loongson_saved})
xspe_eval_test(dev_loongson ${XSPE_CORE} ${XSPE_LIB} ${xspe_loongson_files} ${CMAKE_CURRENT_LIST_DIR}/loongson.lisp)
