# SPDX-License-Identifier: GPL-3.0-or-later
# Verify __attribute__((weak)) (undefined weak symbol == NULL, weak def, strong override) and getifaddrs under xcc -o;
# and the inline definitions of a header in several files, with an external one in a file of theirs and without.
# cmake -DXCC=... -DSRC=... -DOUT=... -P weak.cmake
cmake_minimum_required(VERSION 3.28)
execute_process(COMMAND ${CMAKE_COMMAND} -E env PATH=/nonexistent
    ${XCC} --syslib -o ${OUT} ${SRC}/weak.c ${SRC}/weak_override.c
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "xcc -o ${OUT} weak.c weak_override.c failed (${rc}):\n${out}${err}")
endif()
execute_process(COMMAND ${OUT}
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 60)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "${OUT} failed (${rc}):\n${out}${err}")
endif()
if(NOT out MATCHES "^weak ok lo=[01]\n$")
    message(FATAL_ERROR "unexpected output from ${OUT}: '${out}'")
endif()

# C23 6.7.5: each file may have the inline definition; the external one, where a file has it, is the one of the program.
# one that is not called needs nothing that it names
file(WRITE ${OUT}.h "int ext(void);\ninline int f(void) { return 1; }\ninline int g(void) { return 2; }\n\
inline int unused(void) { return no_such(); }\n")
file(WRITE ${OUT}_a.c "int no_such(void);\n#include \"${OUT}.h\"\nint a(void) { return f() + g(); }\n")
file(WRITE ${OUT}_b.c "int no_such(void);\n#include \"${OUT}.h\"\nextern inline int g(void);\n\
int a(void);\nint (*volatile p)(void) = f;\nint main(void) { return a() * 10 + p() + g() - 33; }\n")
foreach(o a b)
    execute_process(COMMAND ${XCC} -c ${OUT}_${o}.c -o ${OUT}_${o}.o ERROR_VARIABLE err RESULT_VARIABLE rc)
endforeach()
foreach(x c o)
    execute_process(COMMAND ${XCC} ${OUT}_a.${x} ${OUT}_b.${x} -o ${OUT}_${x}.exe ERROR_VARIABLE err RESULT_VARIABLE rc)
    execute_process(COMMAND ${OUT}_${x}.exe RESULT_VARIABLE run)
    if(NOT rc EQUAL 0 OR NOT run EQUAL 0)
        message(FATAL_ERROR "inline definitions in two files (.${x}): ${rc}, ${run}\n${err}")
    endif()
endforeach()
# two external ones are still two
file(WRITE ${OUT}_c.c "int a(void) { return 0; }\n")
execute_process(COMMAND ${XCC} ${OUT}_a.c ${OUT}_b.c ${OUT}_c.c -o ${OUT}_c.exe ERROR_VARIABLE err RESULT_VARIABLE rc)
if(rc EQUAL 0 OR NOT err MATCHES "a is defined here and in")
    message(FATAL_ERROR "two definitions of a gave ${rc}:\n${err}")
endif()
