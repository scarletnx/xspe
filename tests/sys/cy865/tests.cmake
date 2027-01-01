# SPDX-License-Identifier: GPL-3.0-or-later
# The CDC Cyber 170-865 model of src/sys/cyber, in a build of cyber (XSPE_MACHINE=cyber):
# - cy865_dev: 865 SCR model/memory bits (words 16/17/20), maintenance channel 17, and cyber865 CP exchange;
# - cy865_low / lower_cy865_low: deadstarts PP 0 to read 865 SCR, probe ch 17, draw "CY865" on 6612 console,
#   and EXN-launch the cyber865 CP to compute a 60-bit sum into central memory;
# - cy865_kit: generates a 679 TAP deadstart tape and boots the cyber kit binary (--model cy865), verifying console text output.
if(XSPE_MACHINE STREQUAL "cyber")
    set(cy865_t ${CMAKE_CURRENT_LIST_DIR})
    set(cy865_lisp ${XSPE_CORE} ${XSPE_BUILD_LISP} ${XSPE_LIB} ${XSPE_CDC12} ${XSPE_CDC60} ${XSPE_CYBER})
    xspe_eval_test(cy865_dev ${cy865_lisp} ${cy865_t}/dev.lisp)
    xspe_eval_test(cy865_low ${cy865_lisp} ${cy865_t}/low.lisp ${cy865_t}/run.lisp)
    xspe_lower_test(cy865_low ${cy865_lisp} ${cy865_t}/low.lisp)
endif()
if(XSPE_MACHINE STREQUAL "cyber" AND TARGET ${XSPE_PREFIX} AND XSPE_KIT_RUNS)
    find_package(Python3 COMPONENTS Interpreter QUIET)
    if(Python3_Interpreter_FOUND)
        set(cy865_out ${CMAKE_CURRENT_BINARY_DIR}/cy865)
        add_test(NAME cy865_mktap
            COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_LIST_DIR}/mktap.py ${cy865_out}/ds.tap)
        set_tests_properties(cy865_mktap PROPERTIES FIXTURES_SETUP cy865_mktap)
        add_test(NAME cy865_kit
            COMMAND $<TARGET_FILE:${XSPE_PREFIX}> --model cy865 --no-gpu --deterministic --frames 2
                --text-every 2 ${cy865_out}/ds.tap)
        set_tests_properties(cy865_kit PROPERTIES FIXTURES_REQUIRED cy865_mktap
            PASS_REGULAR_EXPRESSION "CY865")
    endif()
endif()
