# SPDX-License-Identifier: GPL-3.0-or-later
# The Saturn machine (src/sys/saturn), in a build of it (XSPE_MACHINE=saturn):
# - saturn_dev: dual SH-2 mirrors, SH7604 DIVU/FRT, SMPC SSHON/INTBACK, SCU DMA & VDP1/VDP2;
# - saturn_low / lower_saturn_low: assembled SH-2 program uses DIVU, SCU DMA into VDP1 VRAM,
#   VDP2 back screen + VDP1 polygons and SCU VBlank-in IRQs;
# - saturn_kit_bin / saturn_kit_elf: runs generated .bin and big-endian SH-2 ELF32 through kit.saturn.sh2.hle.
if(XSPE_MACHINE STREQUAL "saturn")
    set(sat_t ${CMAKE_CURRENT_LIST_DIR})
    set(sat_lisp ${XSPE_CORE} ${XSPE_BUILD_LISP} ${XSPE_LIB} ${XSPE_SH_MACHINE} ${XSPE_M68K} ${XSPE_SATVDP} ${XSPE_SYS_SATURN})
    xspe_picture_tests(saturn ${sat_lisp})
    xspe_eval_test(saturn_vdp2 ${sat_lisp} ${xspe_tests}/grv/picstates.lisp ${sat_t}/picture.lisp ${sat_t}/vdp2_before.lisp ${sat_t}/vdp2.lisp ${sat_t}/vdp2_run.lisp)
    xspe_lower_test(saturn_vdp2 ${sat_lisp} ${xspe_tests}/grv/picstates.lisp ${sat_t}/picture.lisp ${sat_t}/vdp2_before.lisp ${sat_t}/vdp2.lisp)
    xspe_eval_test(saturn_concplan ${XSPE_CORE} ${PROJECT_SOURCE_DIR}/src/core/cputopo.lisp
        ${PROJECT_SOURCE_DIR}/src/isel/package.lisp ${XSPE_CORE_GRV} ${PROJECT_SOURCE_DIR}/src/isel/hostisa.lisp
        ${PROJECT_SOURCE_DIR}/src/hostisa/cpu.lisp
        ${PROJECT_SOURCE_DIR}/src/hostisa/platform/unix.lisp
        ${PROJECT_SOURCE_DIR}/src/hostisa/platform/dos.lisp
        ${PROJECT_SOURCE_DIR}/src/hostisa/platform/lv2.lisp
        ${PROJECT_SOURCE_DIR}/src/hostisa/conc.lisp
        ${XSPE_BUILD_LISP} ${XSPE_LIB} ${XSPE_SH_MACHINE} ${XSPE_M68K} ${XSPE_SATVDP} ${XSPE_SYS_SATURN}
        ${sat_t}/concplan.lisp)
    xspe_lower_test(saturn_concplan WORD_WAIT ${sat_lisp} ${sat_t}/concrun.lisp)
    xspe_eval_test(saturn_dev ${sat_lisp} ${sat_t}/dev.lisp)
    xspe_eval_test(saturn_dmacscsp ${sat_lisp} ${sat_t}/dmacscsp.lisp ${sat_t}/run.lisp)
    xspe_lower_test(saturn_dmacscsp ${sat_lisp} ${sat_t}/dmacscsp.lisp)
    xspe_eval_test(saturn_scudsp ${sat_lisp} ${sat_t}/scudsp.lisp ${sat_t}/run.lisp)
    xspe_lower_test(saturn_scudsp ${sat_lisp} ${sat_t}/scudsp.lisp)
    xspe_eval_test(saturn_low ${sat_lisp} ${sat_t}/low.lisp ${sat_t}/run.lisp)
    xspe_lower_test(saturn_low ${sat_lisp} ${sat_t}/low.lisp)
endif()
if(XSPE_MACHINE STREQUAL "saturn" AND TARGET ${XSPE_PREFIX} AND XSPE_KIT_RUNS)
    find_package(Python3 COMPONENTS Interpreter QUIET)
    if(Python3_Interpreter_FOUND)
        set(sat_out ${CMAKE_CURRENT_BINARY_DIR}/saturn)
        add_test(NAME saturn_mkimg
            COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_LIST_DIR}/mksaturn.py
                ${sat_out}/test.bin ${sat_out}/test.elf ${sat_out}/test.cue ${sat_out}/test_rec.bin ${sat_out}/test_wram.bin)
        set_tests_properties(saturn_mkimg PROPERTIES FIXTURES_SETUP saturn_mkimg)
        add_test(NAME saturn_kit_bin
            COMMAND $<TARGET_FILE:${XSPE_PREFIX}> --headless --no-gpu --deterministic --frames 2
                --frame-hash 1 --peek 0x06020000 ${sat_out}/test.bin)
        set_tests_properties(saturn_kit_bin PROPERTIES FIXTURES_REQUIRED saturn_mkimg
            PASS_REGULAR_EXPRESSION "frame 2 hash 01260BC675DBE426 size 320x224.*peek 06020000 00000004\npeek 06020004 0000000E\npeek 06020008 00000002\npeek 0602000C 600D600D")
        add_test(NAME saturn_kit_elf
            COMMAND $<TARGET_FILE:${XSPE_PREFIX}> --headless --no-gpu --deterministic --frames 2
                --frame-hash 1 --peek 0x06020000 ${sat_out}/test.elf)
        set_tests_properties(saturn_kit_elf PROPERTIES FIXTURES_REQUIRED saturn_mkimg
            PASS_REGULAR_EXPRESSION "frame 2 hash 01260BC675DBE426 size 320x224.*peek 06020000 00000004\npeek 06020004 0000000E\npeek 06020008 00000002\npeek 0602000C 600D600D")
        add_test(NAME saturn_kit_disc
            COMMAND $<TARGET_FILE:${XSPE_PREFIX}> --headless --no-gpu --deterministic --frames 2
                --frame-hash 1 --peek 0x06020000 ${sat_out}/test.cue)
        set_tests_properties(saturn_kit_disc PROPERTIES FIXTURES_REQUIRED saturn_mkimg
            PASS_REGULAR_EXPRESSION "frame 2 hash 01260BC675DBE426 size 320x224.*peek 06020000 00000004\npeek 06020004 0000000E\npeek 06020008 00000002\npeek 0602000C 600D600D")
        if(NOT XSPE_MACHINE_INTERP AND XSPE_MACHINE_REC_PAIRS)
            add_test(NAME saturn_kit_rec
                COMMAND $<TARGET_FILE:${XSPE_PREFIX}> --headless --no-gpu --deterministic --insns 50000
                    --peek 0x06020000 ${sat_out}/test_rec.bin)
            set_tests_properties(saturn_kit_rec PROPERTIES FIXTURES_REQUIRED saturn_mkimg
                PASS_REGULAR_EXPRESSION "rec: blocks [1-9].*ran [1-9][0-9]* instructions \\([1-9][0-9]* native\\), stepped [0-9].*peek 06020000 0000A006\npeek 06020004 00000011\npeek 06020008 0000005A\npeek 0602000C 000016BA")
            add_test(NAME saturn_kit_wram
                COMMAND $<TARGET_FILE:${XSPE_PREFIX}> --headless --no-gpu --deterministic --insns 20000
                    --peek 0x06020000 ${sat_out}/test_wram.bin)
            set_tests_properties(saturn_kit_wram PROPERTIES FIXTURES_REQUIRED saturn_mkimg
                PASS_REGULAR_EXPRESSION "rec: blocks [1-9].*ran [1-9][0-9]* instructions \\([1-9][0-9]* native\\), stepped [0-9].*peek 06020000 FFFFFF81\npeek 06020004 FFFF8002\npeek 06020008 CAFEBABE\npeek 0602000C FFFFFF83\npeek 06020010 FFFF8004\npeek 06020014 12345678\npeek 06020018 00080000\npeek 0602001C 00000075\npeek 06020020 00000104\npeek 06020024 55AA33CC\npeek 06020028 4541FEBA\npeek 0602002C 00112233\npeek 06020030 00000044\npeek 06020034 00000077")
        endif()
        add_test(NAME saturn_kit_rec_interp
            COMMAND $<TARGET_FILE:${XSPE_PREFIX}> --interp --headless --no-gpu --deterministic --insns 50000
                --peek 0x06020000 ${sat_out}/test_rec.bin)
        set_tests_properties(saturn_kit_rec_interp PROPERTIES FIXTURES_REQUIRED saturn_mkimg
            PASS_REGULAR_EXPRESSION "peek 06020000 0000A006\npeek 06020004 00000011\npeek 06020008 0000005A\npeek 0602000C 000016BA")
        add_test(NAME saturn_kit_wram_interp
            COMMAND $<TARGET_FILE:${XSPE_PREFIX}> --interp --headless --no-gpu --deterministic --insns 20000
                --peek 0x06020000 ${sat_out}/test_wram.bin)
        set_tests_properties(saturn_kit_wram_interp PROPERTIES FIXTURES_REQUIRED saturn_mkimg
            PASS_REGULAR_EXPRESSION "peek 06020000 FFFFFF81\npeek 06020004 FFFF8002\npeek 06020008 CAFEBABE\npeek 0602000C FFFFFF83\npeek 06020010 FFFF8004\npeek 06020014 12345678\npeek 06020018 00080000\npeek 0602001C 00000075\npeek 06020020 00000104\npeek 06020024 55AA33CC\npeek 06020028 4541FEBA\npeek 0602002C 00112233\npeek 06020030 00000044\npeek 06020034 00000077")
    endif()
endif()
