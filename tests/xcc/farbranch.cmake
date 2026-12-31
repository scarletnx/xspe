# SPDX-License-Identifier: GPL-3.0-or-later
# A loop whose conditional branch back goes further than an A64 one reaches (1 MiB): cbcaot_a64 puts a jump
# of its own within reach. With RUN (XSPE_XCC_A64_RUN) the program runs too.
# cmake -DXCC=... -DCBCAOT_A64=... [-DRUN=cmd] -DOUT=dir -P farbranch.cmake
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY ${OUT})
# 2^16 lines of two statements are some 2 MiB of code
set(line "    v = v * 5u + 1u; v ^= v >> 7;\n")
foreach(i RANGE 1 16)
    string(APPEND line "${line}")
endforeach()
file(WRITE ${OUT}/far.c "#include <stdio.h>
__attribute__((noinline)) static unsigned f(unsigned v) {
    unsigned n = 0;
    do {
${line}    } while (++n < 3u);
    return v;
}
int main(int argc, char **argv) {
    (void)argv;
    printf(\"%u\\n\", f((unsigned)argc));
    return 0;
}
")
execute_process(COMMAND ${XCC} -t aarch64-aapcs --cbcaot-a64 ${CBCAOT_A64} -O2 -static ${OUT}/far.c -o ${OUT}/far
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 600)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "xcc far.c failed (${rc}):\n${o}${e}")
endif()
if(RUN)
    execute_process(COMMAND ${RUN} ${OUT}/far OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
    if(NOT rc EQUAL 0 OR NOT o STREQUAL "2105381464\n")
        message(FATAL_ERROR "far (${rc}), not 2105381464:\n${o}${e}")
    endif()
endif()
