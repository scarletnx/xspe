# SPDX-License-Identifier: GPL-3.0-or-later
# The Dreamcast machine (src/sys/dc), in a build of it (XSPE_MACHINE=dc):
# - dc_dev: Main RAM/VRAM mirrors, Holly SB_SBREV & IRQ routing, PVR DMA, Store Queues, P4 TMU/SCIF, PVR2 scanout;
# - dc_low / lower_dc_low: executes real assembled SH-4 1ST_READ.BIN code rendering 4 RGB565 bars in VRAM and handling Holly VBlank IRQs;
# - dc_kit_bin / dc_kit_elf: runs generated 1ST_READ.BIN and SH-4 ELF32 images through the dc binary.
if(XSPE_MACHINE STREQUAL "dc")
    set(dc_t ${CMAKE_CURRENT_LIST_DIR})
    set(dc_lisp ${XSPE_CORE} ${XSPE_BUILD_LISP} ${XSPE_LIB} ${XSPE_SH_MACHINE} ${XSPE_DC})
    xspe_eval_test(dc_dev ${dc_lisp} ${dc_t}/dev.lisp)
    xspe_eval_test(dc_low ${dc_lisp} ${dc_t}/low.lisp ${dc_t}/run.lisp)
    xspe_lower_test(dc_low ${dc_lisp} ${dc_t}/low.lisp)
endif()
if(XSPE_MACHINE STREQUAL "dc" AND TARGET ${XSPE_PREFIX} AND XSPE_KIT_RUNS)
    find_package(Python3 COMPONENTS Interpreter QUIET)
    if(Python3_Interpreter_FOUND)
        set(dc_out ${CMAKE_CURRENT_BINARY_DIR}/dc)
        add_test(NAME dc_mkimg
            COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_LIST_DIR}/mkdc.py ${dc_out}/1st_read.bin ${dc_out}/test.elf)
        set_tests_properties(dc_mkimg PROPERTIES FIXTURES_SETUP dc_mkimg)
        add_test(NAME dc_kit_bin
            COMMAND $<TARGET_FILE:${XSPE_PREFIX}> --headless --no-gpu --deterministic --frames 2
                --frame-hash 1 --peek 0x0C200000 ${dc_out}/1st_read.bin)
        set_tests_properties(dc_kit_bin PROPERTIES FIXTURES_REQUIRED dc_mkimg
            PASS_REGULAR_EXPRESSION "peek 0C200000 17FD11DB\npeek 0C200004 0000000B\npeek 0C200008 600D600D")
        add_test(NAME dc_kit_elf
            COMMAND $<TARGET_FILE:${XSPE_PREFIX}> --headless --no-gpu --deterministic --frames 2
                --frame-hash 1 --peek 0x0C200000 ${dc_out}/test.elf)
        set_tests_properties(dc_kit_elf PROPERTIES FIXTURES_REQUIRED dc_mkimg
            PASS_REGULAR_EXPRESSION "peek 0C200000 17FD11DB\npeek 0C200004 0000000B\npeek 0C200008 600D600D")
    endif()
endif()
