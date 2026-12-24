# SPDX-License-Identifier: GPL-3.0-or-later
# The Neo Geo (MVS / AES) machine (src/sys/neogeo), in a build of it (XSPE_MACHINE=neogeo):
# - neogeo_picture, neogeo_graph: random states of the picture, the processor's and the graph's;
# - neogeo_dev: memory map, backup RAM lock/unlock, palette banks/shadow, watchdog, LSPC2 VRAM/IRQs, Z80 sound latch;
# - neogeo_low / lower_neogeo_low: real 68000 + Z80 machine code rendering Fix and Sprite tiles and handling VBlank/NMI;
# - neogeo_kit: runs a generated .neo container through the neogeo binary and checks --peek and --frame-hash.
if(XSPE_MACHINE STREQUAL "neogeo")
    set(ng_t ${CMAKE_CURRENT_LIST_DIR})
    set(ng_lisp ${XSPE_CORE} ${XSPE_BUILD_LISP} ${XSPE_LIB} ${XSPE_M68K} ${XSPE_Z80} ${XSPE_NEOLSPC} ${XSPE_NEOGEO})
    xspe_picture_tests(neogeo ${ng_lisp})
    xspe_eval_test(neogeo_dev ${ng_lisp} ${ng_t}/dev.lisp)
    xspe_eval_test(neogeo_low ${ng_lisp} ${ng_t}/low.lisp ${ng_t}/run.lisp)
    xspe_lower_test(neogeo_low ${ng_lisp} ${ng_t}/low.lisp)
endif()
if(XSPE_MACHINE STREQUAL "neogeo" AND TARGET ${XSPE_PREFIX} AND XSPE_KIT_RUNS)
    find_package(Python3 COMPONENTS Interpreter QUIET)
    if(Python3_Interpreter_FOUND)
        set(ng_out ${CMAKE_CURRENT_BINARY_DIR}/neogeo)
        add_test(NAME neogeo_mkneo
            COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_LIST_DIR}/mkneo.py ${ng_out}/test.neo)
        set_tests_properties(neogeo_mkneo PROPERTIES FIXTURES_SETUP neogeo_mkneo)
        add_test(NAME neogeo_kit
            COMMAND $<TARGET_FILE:${XSPE_PREFIX}> --headless --no-gpu --deterministic --frames 3
                --frame-hash 1 --peek 0x100000 ${ng_out}/test.neo)
        set_tests_properties(neogeo_kit PROPERTIES FIXTURES_REQUIRED neogeo_mkneo
            PASS_REGULAR_EXPRESSION "frame 3 hash C33B0A2B6851DCA5 size 320x224.*peek 00100000 00023500\npeek 00100004 CAFE600D")
    endif()
endif()
