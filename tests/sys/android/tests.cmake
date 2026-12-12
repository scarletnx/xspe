# SPDX-License-Identifier: GPL-3.0-or-later
# The Android arm64 HLE machine (src/sys/android), in a build of it (XSPE_MACHINE=android):
# - android_dev: bionic TPIDR_EL0 TLS layout, brk/mmap/malloc allocators, Linux AArch64 SVC
#   syscalls, bionic HLE hooks and RGBA8888/RGB565 display pixel scan-out;
# - android_low / lower_android_low: AArch64 EL0 program reads TPIDR_EL0 TLS, invokes Linux
#   AArch64 SVCs and bionic HLE thunks, presents a 64x48 RGBA8888 surface and exits cleanly;
# - android_kit_dyn / android_kit_exec: runs a synthetic ET_DYN shared library (with DT_RELA
#   R_AARCH64_RELATIVE/GLOB_DAT/JUMP_SLOT bionic relocations) and an ET_EXEC static ELF64
#   through the compiled kit.android.el0.hle binary.
if(XSPE_MACHINE STREQUAL "android")
    set(android_t ${CMAKE_CURRENT_LIST_DIR})
    set(android_lisp ${XSPE_CORE} ${XSPE_BUILD_LISP} ${XSPE_LIB} ${XSPE_A64} ${XSPE_ANDROID})
    xspe_eval_test(android_dev ${android_lisp} ${android_t}/dev.lisp)
    xspe_eval_test(android_low ${android_lisp} ${android_t}/low.lisp ${android_t}/run.lisp)
    xspe_lower_test(android_low ${android_lisp} ${android_t}/low.lisp)
endif()
if(XSPE_MACHINE STREQUAL "android" AND TARGET ${XSPE_PREFIX} AND XSPE_KIT_RUNS)
    find_package(Python3 COMPONENTS Interpreter QUIET)
    if(Python3_Interpreter_FOUND)
        set(android_out ${CMAKE_CURRENT_BINARY_DIR}/android)
        add_test(NAME android_mkbin
            COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_LIST_DIR}/mkbin.py
                ${android_out}/test_dyn.so ${android_out}/test_exec.elf)
        set_tests_properties(android_mkbin PROPERTIES FIXTURES_SETUP android_mkbin)
        add_test(NAME android_kit_dyn
            COMMAND $<TARGET_FILE:${XSPE_PREFIX}> --headless --no-gpu --deterministic --frames 2
                --frame-hash 1 --peek 0x00100000 ${android_out}/test_dyn.so)
        set_tests_properties(android_kit_dyn PROPERTIES FIXTURES_REQUIRED android_mkbin
            PASS_REGULAR_EXPRESSION "size 64x48.*peek 00100000 01000000\npeek 00100004 D4E5F600\npeek 00100008 000003E8\npeek 0010000C 10000000\npeek 00100010 40000000\npeek 00100014 20000000\npeek 00100018 00401000\npeek 0010001C 600DA640")
        add_test(NAME android_kit_exec
            COMMAND $<TARGET_FILE:${XSPE_PREFIX}> --headless --no-gpu --deterministic --frames 2
                --peek 0x00100000 ${android_out}/test_exec.elf)
        set_tests_properties(android_kit_exec PROPERTIES FIXTURES_REQUIRED android_mkbin
            PASS_REGULAR_EXPRESSION "run: the program ended.*peek 00100000 01000000\npeek 00100004 D4E5F600\npeek 00100008 000003E8\npeek 0010000C 10000000\npeek 00100010 40000000\npeek 00100014 600DA640")
    endif()
endif()
