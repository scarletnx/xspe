# lv2_wait_pause: what a wait does between two looks, in the code of a kit for LV2 and of one for a POWER: on the Cell
# or 27,27,27 is a plain nop, on a POWER or 31,31,31 is a priority (tools/ctil/resolute/common/waitword.h). And
# waitloop.c on this machine with the Cell's looks to a read of the clock (src/os/lv2/wait.lisp).
#   cmake -DCTIL=<ctil> [-DCTIL_OPTS=@<file>] -DCC=<clang> -DSRC=<source> -DOUT=<dir> -P pause.cmake
# SPDX-License-Identifier: GPL-3.0-or-later
cmake_minimum_required(VERSION 3.28)

include(${SRC}/tools/lv2/lv2prog.cmake)
file(MAKE_DIRECTORY ${OUT})
xspe_lv2_nums(input ${SRC})
xspe_lv2_generate(${OUT}/lv2nums.h "${CTIL}" "${CTIL_OPTS}" ${SRC} "" "" "${input}")
execute_process(COMMAND ${CC} -std=c99 -O2 -Wall -Wextra -Werror -DCTIL_CELL_PPE -I${SRC}/tools/ctil/resolute/common
    -I${OUT} ${CMAKE_CURRENT_LIST_DIR}/waitloop.c -o ${OUT}/waitloop RESULT_VARIABLE rc ERROR_VARIABLE err)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "waitloop.c does not compile with the Cell's looks (${rc}): ${err}")
endif()
execute_process(COMMAND ${OUT}/waitloop RESULT_VARIABLE rc OUTPUT_VARIABLE loop)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "the loop with the Cell's looks (${rc}):\n${loop}")
endif()
file(WRITE ${OUT}/pause.c "#include \"waitword.h\"
uint8_t watch(const uint32_t *p, uint32_t was, uint64_t end, uint64_t (*now)(void))
{
	return ctil_wait_loop(ctil_wait_word_changed, p, was, end, now);
}
")
# the flags of a POWER are the kit's but for the CPU and for what says that it is a Cell
set(power ${XSPE_LV2_CFLAGS})
list(REMOVE_ITEM power -DCTIL_CELL_PPE -mcpu=970)
foreach(t cell power)
    if(t STREQUAL "cell")
        set(flags ${XSPE_LV2_CFLAGS})
    else()
        set(flags ${power} -mcpu=pwr8)
    endif()
    execute_process(COMMAND ${CC} ${flags} -std=c99 -O2 -Wall -Wextra -Werror -I${SRC}/tools/ctil/resolute/common
        -I${OUT} -S ${OUT}/pause.c -o ${OUT}/${t}.s RESULT_VARIABLE rc ERROR_VARIABLE err)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "waitword.h does not compile for ${t} (${rc}): ${err}")
    endif()
    file(READ ${OUT}/${t}.s asm)
    # clang writes or N,N,N as mr N, N
    string(REGEX MATCHALL "[\t ](mr|or)[\t ]+[0-9]+, *[0-9]+(, *[0-9]+)?" moves "${asm}")
    set(${t})
    foreach(m ${moves})
        string(REGEX MATCHALL "[0-9]+" regs "${m}")
        list(REMOVE_DUPLICATES regs)
        list(LENGTH regs n)
        if(n EQUAL 1)
            list(APPEND ${t} ${regs})
        endif()
    endforeach()
    list(LENGTH ${t} n_${t})
    set(all_${t} ${${t}})
    list(REMOVE_DUPLICATES ${t})
    if(asm MATCHES "[\t ]div[dw]")
        message(FATAL_ERROR "${t}: the loop divides")
    endif()
endforeach()
math(EXPR rest "${n_cell} % 4")
if(NOT cell STREQUAL "31" OR NOT rest EQUAL 0)
    message(FATAL_ERROR "a kit for LV2 waits with or N,N,N of \"${all_cell}\", not with four or 31,31,31 a look alone")
endif()
if(NOT power STREQUAL "27;2")
    message(FATAL_ERROR "a POWER waits with or N,N,N of \"${all_power}\", not with 27, its hint, and 2 after it")
endif()
# verify linestripe.h derives CTIL_LINE_SPINS from lv2nums.h (LV2_LINE_SPINS = 60u) under CTIL_CELL_PPE
file(WRITE ${OUT}/stripe_check.c "#define CTIL_N(x) stripe_chk_##x
#define CTIL_LINE_YIELD() ((void)0)
#include \"linestripe.h\"
typedef char chk_wait_looks[(LV2_WAIT_LOOKS == 15 && CTIL_WAIT_LOOKS == LV2_WAIT_LOOKS) ? 1 : -1];
typedef char chk_line_spins[(LV2_LINE_SPINS == 60u && CTIL_LINE_SPINS == LV2_LINE_SPINS) ? 1 : -1];
")
execute_process(COMMAND ${CC} ${XSPE_LV2_CFLAGS} -std=c99 -O2 -Wall -Wextra -Werror
    -I${SRC}/tools/ctil/resolute/common -I${OUT} -fsyntax-only ${OUT}/stripe_check.c
    RESULT_VARIABLE rc ERROR_VARIABLE err)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "linestripe.h LV2_LINE_SPINS check failed (${rc}): ${err}")
endif()
string(STRIP "${loop}" loop)
message(STATUS "${loop}")
message(STATUS "lv2_wait_pause: PASS (Cell: ${n_cell} times or 31,31,31; POWER: or ${all_power})")
