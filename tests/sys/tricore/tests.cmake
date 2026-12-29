# SPDX-License-Identifier: GPL-3.0-or-later
# The TriCore boards (src/sys/tricore/triboard), in a build of the testboard (XSPE_MACHINE=tricore/triboard): the
# kit runs the ELF files that tricore_elf writes (tests/isa/tricore/tests.cmake) and must end with the status
# that qemu-system-tricore -M tricore_testboard -cpu tc37x ends with: 0, and 3 for status.elf.
if(XSPE_MACHINE STREQUAL "tricore/triboard" AND TARGET ${XSPE_PREFIX} AND "testbrd" IN_LIST XSPE_TRIBRD_MODELS)
    list(FIND XSPE_TRIBRD_MODELS testbrd tb_model)
    set(tb_elf ${CMAKE_CURRENT_BINARY_DIR}/tricore_elf)
    set_tests_properties(tricore_elf PROPERTIES FIXTURES_SETUP tricore_elf)
    foreach(x abs bmerge clz crcn dextr dvstep fadd fmul ftohp ftoi ftou hptof imask insert ld-bu ld-h madd msub muls
            packed bits arith dsp float context status)
        set(rc 0)
        if(x STREQUAL "status")
            set(rc 3)
        endif()
        add_test(NAME tribrd_kit_${x} COMMAND ${CMAKE_COMMAND}
            "-DKIT=$<TARGET_FILE:${XSPE_PREFIX}>;--no-gpu;--deterministic;--model;${tb_model}"
            "-DARGS=${tb_elf}/${x}.elf" -DWANT= -DRC=${rc} -P ${PROJECT_SOURCE_DIR}/tests/sys/wasm/kit.cmake)
        set_tests_properties(tribrd_kit_${x} PROPERTIES FIXTURES_REQUIRED tricore_elf TIMEOUT 60)
    endforeach()
endif()
