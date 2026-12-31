# SPDX-License-Identifier: GPL-3.0-or-later
# A function of the image called as an exception handler (runtime.c, cbc_aot_on_handler) where a fault
# interrupted the image's code leaves that code's state as it was.
# cmake -DXCC=... -DCBCAOT=... -DLIB=libcbcaot_lib.a -DCC=... -DSRC=<repo> -DOUT=base -P handler_state.cmake
cmake_minimum_required(VERSION 3.28)
function(run)
    execute_process(COMMAND ${ARGN} OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 120)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "handler_state: ${ARGN}\nfailed (${rc}):\n${out}${err}")
    endif()
endfunction()
run(${XCC} --native --exe ${OUT}.exe ${SRC}/tests/xcc/handler_state.c)
execute_process(COMMAND ${CBCAOT} ${OUT}.exe OUTPUT_FILE ${OUT}.o ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "handler_state: cbcaot failed (${rc}):\n${err}")
endif()
run(${CC} ${SRC}/tests/xcc/handler_state_host.c ${OUT}.o ${LIB} -lm -pthread -o ${OUT})
run(${OUT})
