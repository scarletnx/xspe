# SPDX-License-Identifier: GPL-3.0-or-later
# decls.c, by the link from the file and from its object: what it prints and its status.
# cmake -DXCC=... -DSRC=tests/xcc/decls.c -DOUT=... -P decls.cmake
cmake_minimum_required(VERSION 3.28)
execute_process(COMMAND ${XCC} -c ${SRC} -o ${OUT}.o COMMAND_ERROR_IS_FATAL ANY)
foreach(in ${SRC} ${OUT}.o)
    execute_process(COMMAND ${XCC} ${in} -o ${OUT} COMMAND_ERROR_IS_FATAL ANY)
    execute_process(COMMAND ${OUT} OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
    if(NOT rc EQUAL 34 OR NOT o STREQUAL "7 in the table\ntext\n" OR e)
        message(FATAL_ERROR "${in}: the program ended with ${rc} (want 34), and printed:\n${o}${e}")
    endif()
endforeach()
