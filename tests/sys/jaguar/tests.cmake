# SPDX-License-Identifier: GPL-3.0-or-later
# The Atari Jaguar machine (src/sys/jaguar), in a build of it (XSPE_MACHINE=jaguar):
# - jaguar_dev: 2 MiB DRAM, Cart/Boot ROM overlay, Tom OLP/RGB16/CRY16/OP/Blitter/INT1,
#               Jerry JPIT/JOYBUTS/J_INT cascade, GPU/DSP SRAM & JRISC clean refusals, loaders;
# - jaguar_low / lower_jaguar_low: real MC68000 program runs Tom Blitter fills, builds an Object
#               Processor list (Branch + CRY16 Bitmap + RGB16 Bitmap + Stop), handles VI VBlank IRQ
#               at vector $40, and verifies deterministic RGB16/CRY16 pixels and frame hash;
# - jaguar_mkbin / jaguar_kit: boots a generated Jaguar Cartridge ROM (.j64) in kit.jaguar.m68000.hle.
if(XSPE_MACHINE STREQUAL "jaguar")
    set(jag_t ${CMAKE_CURRENT_LIST_DIR})
    set(jag_lisp ${XSPE_CORE} ${XSPE_BUILD_LISP} ${XSPE_LIB} ${XSPE_M68K} ${XSPE_JAGTOM} ${XSPE_JAGUAR})
    xspe_eval_test(jaguar_dev ${jag_lisp} ${jag_t}/dev.lisp)
    xspe_eval_test(jaguar_low ${jag_lisp} ${jag_t}/low.lisp ${jag_t}/run.lisp)
    xspe_lower_test(jaguar_low ${jag_lisp} ${jag_t}/low.lisp)
    # the pictures of random object lists and blits (tests/grv/picstates.lisp); the goldens are the hand-written text's
    set(jag_grv ${CMAKE_CURRENT_LIST_DIR}/../../grv)
    xspe_eval_test(jaguar_picture ${jag_lisp} ${jag_grv}/picstates.lisp ${jag_t}/picture.lisp ${jag_grv}/sums.lisp)
    xspe_eval_test(jaguar_blit ${jag_lisp} ${jag_grv}/picstates.lisp ${jag_t}/blit.lisp ${jag_grv}/sums.lisp)
endif()
if(XSPE_MACHINE STREQUAL "jaguar" AND TARGET ${XSPE_PREFIX} AND XSPE_KIT_RUNS)
    find_package(Python3 COMPONENTS Interpreter QUIET)
    if(Python3_Interpreter_FOUND)
        set(jag_out ${CMAKE_CURRENT_BINARY_DIR}/jaguar)
        add_test(NAME jaguar_mkbin
            COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_LIST_DIR}/mkbin.py ${jag_out}/test.j64)
        set_tests_properties(jaguar_mkbin PROPERTIES FIXTURES_SETUP jaguar_mkbin)
        add_test(NAME jaguar_kit
            COMMAND $<TARGET_FILE:${XSPE_PREFIX}> --headless --no-gpu --deterministic --frames 2
                --frame-hash 1 --peek 0x010000 ${jag_out}/test.j64)
        set_tests_properties(jaguar_kit PROPERTIES FIXTURES_REQUIRED jaguar_mkbin
            PASS_REGULAR_EXPRESSION "frame 1 hash 7E31FA73E24F9325 size 320x240\nframe 2 hash 7E31FA73E24F9325 size 320x240.*peek 00010000 00000002\npeek 00010004 4A414731\npeek 00010008 600D600D")
        if(XSPE_MACHINE_REC_PAIRS AND NOT XSPE_MACHINE_INTERP)
            add_test(NAME jaguar_rec COMMAND ${Python3_EXECUTABLE} ${jag_t}/rec.py $<TARGET_FILE:${XSPE_PREFIX}>)
        endif()
    endif()
endif()
