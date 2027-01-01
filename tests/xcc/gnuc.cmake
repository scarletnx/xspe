# SPDX-License-Identifier: GPL-3.0-or-later
# -fgnuc-version= (tools/xcc/README.md, "GNU C"): the macros of it in C and in C++, over what the target's system
# says, and what GNU code may then ask that xcc refuses, each with an error that names it.
# cmake -DXCC=... -DOUT=<a directory> -P gnuc.cmake
cmake_minimum_required(VERSION 3.28)
file(REMOVE_RECURSE ${OUT})
file(MAKE_DIRECTORY ${OUT})
set(bad)
set(body "#ifdef __GNUC__\n__GNUC__\n__GNUC_MINOR__\n__GNUC_PATCHLEVEL__\n#else\n0\n#endif\n")
string(APPEND body "#ifdef __GNUG__\n__GNUG__\n#endif\n")
file(WRITE ${OUT}/v.c "${body}")
file(WRITE ${OUT}/v.cpp "${body}")
# FILE|ARGUMENTS|the numbers that -E writes: the version of C, then that of C++; 0 for none
foreach(c "v.c||0" "v.c|-fgnuc-version=4.2.1|4.2.1" "v.c|-fgnuc-version=14.2|14.2.0" "v.c|-fgnuc-version=14|14.0.0"
        "v.c|-fgnuc-version=0|0" "v.c|-fgnuc-version=14 -fgnuc-version=0|0" "v.c|-fgnuc-version=5 -D__GNUC_MINOR__=9|5.9.0"
        "v.cpp|--os=none|0" "v.cpp|--os=none -fgnuc-version=4.2.1|4.2.1.4" "v.cpp|--os=linux|13.0.0.13"
        "v.cpp|--os=linux -fgnuc-version=15.1|15.1.0.15" "v.cpp|--os=linux -fgnuc-version=0|0"
        "v.c|--os=linux|0" "v.c|--os=windows -fgnuc-version=4.9|4.9.0" "v.c|--os=windows -fgnuc-version=0|0")
    string(REPLACE "|" ";" c "${c}")
    list(GET c 0 file)
    list(GET c 1 flags)
    list(GET c 2 want)
    separate_arguments(flags)
    execute_process(COMMAND ${XCC} -t x86_64-sysv ${flags} -E -P ${file} WORKING_DIRECTORY ${OUT} OUTPUT_VARIABLE o
        ERROR_VARIABLE e RESULT_VARIABLE rc)
    string(REGEX REPLACE "[ \n]+" "." o "${o}")
    string(REGEX REPLACE "^\\.|\\.$" "" o "${o}")
    if(NOT rc EQUAL 0 OR NOT o STREQUAL want OR e)
        string(APPEND bad "${file} ${flags} gave ${rc}, '${o}', not '${want}'\n${e}\n")
    endif()
endforeach()
# the meaning of inline, which GNU code asks for beside the version
file(WRITE ${OUT}/i.c "#if defined __GNUC_STDC_INLINE__ && !defined __GNUC_GNU_INLINE__\nstdc\n#elif defined __GNUC_GNU_INLINE__\ngnu\n\
#else\nnone\n#endif\n")
foreach(c "|none" "-fgnuc-version=4.2.1|stdc" "-fgnuc-version=4.2.1 -fgnu89-inline|gnu" "-fgnuc-version=4.2.1 -std=gnu89|gnu"
        "-fgnuc-version=4.2.1 -std=c11|stdc" "-fgnuc-version=0|none")
    string(REPLACE "|" ";" c "${c}")
    list(GET c 0 flags)
    list(GET c 1 want)
    separate_arguments(flags)
    execute_process(COMMAND ${XCC} ${flags} -E -P ${OUT}/i.c OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
    string(STRIP "${o}" o)
    if(NOT rc EQUAL 0 OR NOT o STREQUAL want)
        string(APPEND bad "i.c ${flags} gave ${rc}, '${o}', not '${want}'\n${e}\n")
    endif()
endforeach()
foreach(v "" "4." ".4" "a" "1.2.3.4" "1234567")
    execute_process(COMMAND ${XCC} -fgnuc-version=${v} -E v.c WORKING_DIRECTORY ${OUT} OUTPUT_QUIET ERROR_VARIABLE e
        RESULT_VARIABLE rc)
    if(rc EQUAL 0 OR NOT e MATCHES "^xcc: -fgnuc-version=${v} is not taken: ")
        string(APPEND bad "-fgnuc-version=${v} gave ${rc}:\n${e}\n")
    endif()
endforeach()

# CODE|what the error says
set(n 0)
foreach(c
        "int f(int x) { __asm__(\"incl %0\" : \"+r\"(x)) @ return x @ }|inline assembly other than"
        "__asm__(\".globl f\") @|an asm outside a function is not taken"
        "register void *sp __asm__(\"rsp\") @|a register variable with an asm label"
        "int f(int x) { char *p = __builtin_alloca(x) @ return p[0] @ }|'__builtin_alloca' is a word of GNU C that xcc does not have"
        "void *f(void) { return __builtin_return_address(0) @ }|'__builtin_return_address' is a word of GNU C"
        "int f(void) { __auto_type x = 1 @ return x @ }|'__auto_type' is a word of GNU C"
        "int f(void) { return sizeof(__float128) @ }|'__float128' is a word of GNU C"
        "int f(void) { __label__ a @ goto a @ a: return 0 @ }|'__label__' is a word of GNU C"
        "typedef int v4 __attribute__((vector_size(16))) @|the attribute vector_size"
        "int g(void) @ int f(void) __attribute__((alias(\"g\"))) @|the attribute alias"
        "typedef int s __attribute__((mode(HI))) @|the attribute mode")
    math(EXPR n "${n} + 1")
    string(REPLACE "|" ";" c "${c}")
    list(GET c 0 code)
    list(GET c 1 want)
    string(REPLACE " @" ";" code "${code}")
    file(WRITE ${OUT}/r${n}.c "${code}\n")
    execute_process(COMMAND ${XCC} -t x86_64-sysv -fgnuc-version=14.2 --bitcode -nostdlib r${n}.c WORKING_DIRECTORY ${OUT}
        OUTPUT_QUIET ERROR_VARIABLE e RESULT_VARIABLE rc)
    string(FIND "${e}" "${want}" at)
    if(rc EQUAL 0 OR at EQUAL -1)
        string(APPEND bad "${code}\ngave ${rc}, not '${want}':\n${e}\n")
    endif()
endforeach()
if(bad)
    message(FATAL_ERROR "${bad}")
endif()
