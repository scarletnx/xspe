# SPDX-License-Identifier: GPL-3.0-or-later
# The Commodore 64 machine (src/sys/c64), in a build of it (XSPE_MACHINE=c64):
# - c64_dev: 6510 $00/$01 PLA banking, CIA1/CIA2 timers & IRQ/NMI, VIC-II bank select and text/bitmap modes;
# - c64_low / lower_c64_low: boots a real 6502 .prg (BASIC SYS 2064 stub), draws text + raster-split border via VIC-II IRQ;
# - c64_kit: runs a generated .prg file through the c64 binary and checks --peek and --frame-hash.
if(XSPE_MACHINE STREQUAL "c64")
    set(c64_t ${CMAKE_CURRENT_LIST_DIR})
    set(c64_lisp ${XSPE_CORE} ${XSPE_BUILD_LISP} ${XSPE_LIB} ${XSPE_M6502} ${XSPE_VIC2} ${XSPE_C64})
    xspe_picture_tests(c64 ${c64_lisp})
    xspe_eval_test(c64_dev ${c64_lisp} ${c64_t}/dev.lisp)
    xspe_eval_test(c64_low ${c64_lisp} ${c64_t}/low.lisp ${c64_t}/run.lisp)
    xspe_lower_test(c64_low ${c64_lisp} ${c64_t}/low.lisp)
endif()
if(XSPE_MACHINE STREQUAL "c64" AND TARGET ${XSPE_PREFIX} AND XSPE_KIT_RUNS)
    find_package(Python3 COMPONENTS Interpreter QUIET)
    if(Python3_Interpreter_FOUND)
        set(c64_out ${CMAKE_CURRENT_BINARY_DIR}/c64)
        add_test(NAME c64_mkprg
            COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_LIST_DIR}/mkprg.py ${c64_out}/test.prg)
        set_tests_properties(c64_mkprg PROPERTIES FIXTURES_SETUP c64_mkprg)
        add_test(NAME c64_kit
            COMMAND $<TARGET_FILE:${XSPE_PREFIX}> --headless --no-gpu --deterministic --frames 2
                --frame-hash 1 --peek 0x0200 ${c64_out}/test.prg)
        set_tests_properties(c64_kit PROPERTIES FIXTURES_REQUIRED c64_mkprg
            PASS_REGULAR_EXPRESSION "frame 2 hash A69CF4C4378E972A size 384x272.*peek 00000200 00000342")
    endif()
endif()
