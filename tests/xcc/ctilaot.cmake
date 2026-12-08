# SPDX-License-Identifier: GPL-3.0-or-later
# ctil built by xcc ahead of time (#967): the ctil target's C (SRCS, with DEFS and INCS) and tools/xcc/libc (LIBC) by
# xcc --native --exe into an image, cbcaot's object of it, linked with the runtime (RT) by the build's C compiler into
# OUT. Each step's failure stops it with the step's status and what it said.
# cmake -DXCC=... -DCBCAOT=... -DRT=libcbcaot_rt.a -DCC=... "-DDEFS=a;b" "-DINCS=a;b" "-DSRCS=a;b" "-DLIBC=a;b"
#       -DOUT=file -P ctilaot.cmake
set(args)
foreach(d ${DEFS})
    list(APPEND args "-D${d}")
endforeach()
foreach(i ${INCS})
    list(APPEND args "-I${i}")
endforeach()
execute_process(COMMAND ${XCC} --native --exe ${OUT}.img ${args} ${SRCS} ${LIBC}
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "xcc --native --exe of ctil's C ended with ${rc}:\n${out}${err}")
endif()
execute_process(COMMAND ${CBCAOT} ${OUT}.img OUTPUT_FILE ${OUT}.o ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "cbcaot ended with ${rc} on ${OUT}.img:\n${err}")
endif()
execute_process(COMMAND ${CC} ${OUT}.o ${RT} -lm -pthread -o ${OUT}
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "linking ${OUT}.o with the runtime failed (${rc}):\n${out}${err}")
endif()
