# SPDX-License-Identifier: GPL-3.0-or-later
# The options of GCC and Clang that xcc takes (tools/xcc/src/optab.lisp, tools/xcc/README.md, "The options of GCC
# and Clang"):
# - each class as a configure script sees it, by the exit status and whether stderr is empty;
# - of a set of options that cancel one another the last one counts;
# - the options that change the program's meaning or its ABI, by what the program says (opts.c);
# - what the driver does: @FILE, -, -E with -P, -dM and -dD, -save-temps, -fsyntax-only, -print-, the environment;
# - tools/xcc/options.md is what the table writes;
# - where GCC is installed (-DGCC=), the same exit status and the same silence for the same command line.
# cmake -DXCC=... -DSRC=<the source tree> -DOUT=<a directory> [-DGCC=...] -P opts.cmake
cmake_minimum_required(VERSION 3.28)
set(t ${SRC}/tests/xcc)
file(REMOVE_RECURSE ${OUT})
file(MAKE_DIRECTORY ${OUT})
set(bad)
# what the host has set of these is not the test's
foreach(v CPATH C_INCLUDE_PATH CPLUS_INCLUDE_PATH LIBRARY_PATH SOURCE_DATE_EPOCH)
    unset(ENV{${v}})
endforeach()
file(WRITE ${OUT}/m.c "int main(void) { return 0; }\n")

# KIND|ARGUMENTS of -c m.c: quiet (0, nothing said), warn (0, and a message that names the option), error (not 0)
set(cases
    "quiet|-O2 -O0 -O -O3 -Os -Oz -Og -Ofast -O9" "quiet|-Wall -Wextra -W -pedantic -Wpedantic -Wshadow -Wno-sign-compare"
    "quiet|-Wformat=2 -Wno-format-security -Wstrict-overflow=5 -Wcast-align=strict -Wimplicit-fallthrough=3"
    "quiet|-fPIC -fpic -fPIE -fno-plt -fno-common -fvisibility=hidden -fomit-frame-pointer -fno-strict-aliasing"
    "quiet|-fwrapv -fno-strict-overflow -fstrict-overflow -ffast-math -fno-math-errno -flto -fno-lto -flto=auto"
    "quiet|-ffunction-sections -fdata-sections -fno-asynchronous-unwind-tables -fno-stack-protector"
    "quiet|-pipe -g -g3 -ggdb -gdwarf-4 -gsplit-dwarf -g0" "quiet|-ansi" "quiet|-std=c89" "quiet|-std=iso9899:1999"
    "quiet|-std=gnu2x" "quiet|-Wno-no-such-warning" "quiet|-Wa,--noexecstack" "quiet|-Wl,--as-needed -Wl,-z,relro,-z,now"
    "quiet|-lm -L/nowhere -shared -pie -rdynamic -static" "quiet|-fdiagnostics-color=auto -fcf-protection=none"
    "quiet|-m64 -msse2 -mavx2 -mno-avx -mfpmath=sse" "quiet|-pthread -fno-builtin -fno-builtin-printf -ffreestanding"
    # GCC's own old options, of 2.95 to 4.9
    "quiet|-fforce-mem -fforce-addr -fstrength-reduce -funroll-all-loops -fno-gcse -fdelayed-branch"
    # Clang's
    "quiet|-Qunused-arguments -fcolor-diagnostics -Wno-unknown-warning-option -Weverything -Wno-everything"
    "warn|-fstack-protector-strong" "warn|-fstack-protector-all" "warn|-fcf-protection" "warn|-fcf-protection=full"
    "warn|-fstack-clash-protection" "warn|-fprofile-arcs" "warn|-ftest-coverage"
    "quiet|-w -fstack-protector-strong" "quiet|-fstack-protector-strong -fno-stack-protector"
    "error|-Werror -fstack-protector-strong" "error|-fno-stack-protector -Werror -fstack-protector"
    "error|-mregparm=3" "error|-ftrapv" "error|-fsanitize=address" "error|-fsanitize=undefined,leak"
    "error|-fsanitize=no-such-check" "error|-fshort-wchar" "error|-fopenmp" "error|-finstrument-functions"
    "error|-fpcc-struct-return" "error|-S" "error|-mno-sse2"
    "quiet|-fsanitize=address -fno-sanitize=all" "quiet|-fsanitize=thread -fno-sanitize=thread" "quiet|-ftrapv -fno-trapv"
    "error|-fsanitize=address,thread -fno-sanitize=thread"
    "error|-fno-such-option" "error|-mno-such-option" "error|-Wno-such=3 -Wsuch" "error|-zzz" "error|--no-such-option"
    "error|-std=c55" "error|-Werror=no-such-warning" "error|-Wno-error=no-such-warning" "error|-Wa,--no-such-option"
    "error|-fvisibility=sometimes" "error|-Ono" "error|-x fortran")
foreach(c ${cases})
    string(REGEX MATCH "^([a-z]+)\\|(.*)$" _ "${c}")
    set(kind ${CMAKE_MATCH_1})
    separate_arguments(flags UNIX_COMMAND "${CMAKE_MATCH_2}")
    execute_process(COMMAND ${XCC} -t x86_64-sysv ${flags} -c ${OUT}/m.c -o ${OUT}/m.o OUTPUT_VARIABLE o ERROR_VARIABLE e
        RESULT_VARIABLE rc)
    if(rc EQUAL 0 AND e STREQUAL "")
        set(got quiet)
    elseif(rc EQUAL 0 AND e MATCHES "^xcc: warning: -[^ ]* has no effect: ")
        set(got warn)
    elseif(rc EQUAL 1 AND e MATCHES "^xcc: ")
        set(got error)
    else()
        set(got "status ${rc}")
    endif()
    if(NOT got STREQUAL kind OR NOT o STREQUAL "")
        string(APPEND bad "${flags}: ${got}, not ${kind}:\n${o}${e}\n")
    endif()
endforeach()

# an unknown -Wno-NAME is named beside another message, or with -Wunknown-warning-option
file(WRITE ${OUT}/err.c "int main(void) { return no_such_name; }\n")
execute_process(COMMAND ${XCC} -Wno-bogus -c ${OUT}/err.c -o ${OUT}/m.o ERROR_VARIABLE e RESULT_VARIABLE rc)
if(rc EQUAL 0 OR NOT e MATCHES "no_such_name" OR NOT e MATCHES "warning: -Wno-bogus has no effect")
    string(APPEND bad "-Wno-bogus beside an error gave ${rc}:\n${e}\n")
endif()
execute_process(COMMAND ${XCC} -Wunknown-warning-option -Wno-bogus -c ${OUT}/m.c -o ${OUT}/m.o ERROR_VARIABLE e
    RESULT_VARIABLE rc)
if(NOT rc EQUAL 0 OR NOT e MATCHES "^xcc: warning: -Wno-bogus has no effect")
    string(APPEND bad "-Wunknown-warning-option -Wno-bogus gave ${rc}:\n${e}\n")
endif()

# NAME WANT ARGUMENTS...: xcc of the arguments writes WANT, and says nothing
function(says name want)
    execute_process(COMMAND ${XCC} ${ARGN} OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc
        WORKING_DIRECTORY ${OUT})
    if(NOT rc EQUAL 0 OR NOT o MATCHES "${want}" OR NOT e STREQUAL "")
        set(bad "${bad}${name}: ${rc}, not '${want}':\n${o}${e}\n" PARENT_SCOPE)
    endif()
endfunction()
says(dumpmachine "^x86_64-xspe-linux\n$" -t x86_64-sysv --os=linux -dumpmachine)
says(dumpversion "^1\n$" -dumpversion)
says(dumpfullversion "^1\n$" -dumpfullversion)
says(progname "^ld\n$" -print-prog-name=ld)
says(filename "^libnone.a\n$" -print-file-name=libnone.a)
says(multiarch "^\n$" -print-multiarch)
says(libgcc "^libgcc.a\n$" -print-libgcc-file-name)
says(searchdirs "libraries: =" -print-search-dirs)
says(help "-fshort-enums" --help)
execute_process(COMMAND ${XCC} ERROR_VARIABLE e RESULT_VARIABLE rc)
if(NOT rc EQUAL 1 OR NOT e STREQUAL "xcc: no input files\n")
    string(APPEND bad "no arguments gave ${rc}:\n${e}\n")
endif()

# -std=: the last counts; the strict versions of C alone have __STRICT_ANSI__
foreach(c "-std=c99 -std=gnu11|201112L s0" "-std=gnu11 -std=c99|199901L s1" "-std=iso9899:199409|199409L s1"
        "-std=c89|none s1" "-std=gnu90|none s0" "-ansi|none s1")
    string(REPLACE "|" ";" c "${c}")
    list(GET c 0 flags)
    list(GET c 1 want)
    separate_arguments(flags)
    file(WRITE ${OUT}/std.c "#ifndef __STDC_VERSION__\n#define __STDC_VERSION__ none\n#endif\n#ifdef __STRICT_ANSI__\n\
__STDC_VERSION__ s1\n#else\n__STDC_VERSION__ s0\n#endif\n")
    says("${flags}" "^${want}\n$" ${flags} -E -P std.c)
endforeach()

# -E's kinds
file(WRITE ${OUT}/mac.c "#define ONE 1\n#define ADD(a, b) ((a) + (b))\n#define GONE 2\n#undef GONE\nint x = ADD(ONE, 2);\n")
says(P "^int x = \\( ?\\( ?1 ?\\) ?\\+ ?\\( ?2 ?\\) ?\\) ?;\n$" -E -P mac.c)
says(dM "#define ADD\\(a,b\\) \\(\\(a\\) \\+ \\(b\\)\\)\n" -E -dM mac.c)
says(dD "#define ONE 1\n.*int x" -E -dD mac.c)
execute_process(COMMAND ${XCC} -E -dM mac.c WORKING_DIRECTORY ${OUT} OUTPUT_VARIABLE o)
if(o MATCHES "GONE" OR o MATCHES "int x" OR o MATCHES "#pragma")
    string(APPEND bad "-dM writes more than the macros that stand:\n${o}\n")
endif()

file(WRITE ${OUT}/lines.c "#define M three\nint one;\nM four;\nM\n__LINE__ five;\n")
says(lines "^int one ?;\nthree four ?;\nthree\n5 five ?;\n$" -E -P lines.c)

# C++'s text is whole too
file(WRITE ${OUT}/mac.cpp "#define ADD(a, b) a + b\nclass c { int x = ADD(1, 2)@ }@\nconst char *s = \"s\"@\n")
file(READ ${OUT}/mac.cpp text)
string(REPLACE "@" ";" text "${text}")
file(WRITE ${OUT}/mac.cpp "${text}")
says(cxx "^class c { int x = 1 \\+ 2 ?. }.\nconst char [*]s = \"s\".\n$" -E -P mac.cpp)

# a file of arguments, in which a '\' takes the next byte; a file that is not there is an argument
file(WRITE ${OUT}/args.rsp "-DA=3 '-DB=4 5'\n-DC=\\\"q\\\" -E -P")
file(WRITE ${OUT}/rsp.c "A B C\n")
if(NOT CMAKE_HOST_WIN32)
    says(rsp "^3 4 5 \"q\"\n$" @args.rsp rsp.c)
endif()

# the standard input; -x gives its language
execute_process(COMMAND ${XCC} -E -P -DN=7 - INPUT_FILE ${OUT}/std.c OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
if(NOT rc EQUAL 0 OR NOT o MATCHES "s0" OR e)
    string(APPEND bad "-E - gave ${rc}:\n${o}${e}\n")
endif()

# -save-temps and -fsyntax-only
execute_process(COMMAND ${XCC} -save-temps -c m.c -o st.o WORKING_DIRECTORY ${OUT} RESULT_VARIABLE rc)
if(NOT rc EQUAL 0 OR NOT EXISTS ${OUT}/m.i OR NOT EXISTS ${OUT}/st.o)
    string(APPEND bad "-save-temps (${rc}) wrote no m.i\n")
endif()
execute_process(COMMAND ${XCC} -fsyntax-only m.c -o so.o WORKING_DIRECTORY ${OUT} RESULT_VARIABLE rc)
if(NOT rc EQUAL 0 OR EXISTS ${OUT}/so.o)
    string(APPEND bad "-fsyntax-only (${rc}) wrote an object\n")
endif()

# the environment: the directories after the command line's, and the date
file(MAKE_DIRECTORY ${OUT}/d1 ${OUT}/d2)
file(WRITE ${OUT}/d1/which.h "one\n")
file(WRITE ${OUT}/d2/which.h "two\n")
file(WRITE ${OUT}/env.c "#include <which.h>\n__DATE__ __TIME__\n")
set(ENV{SOURCE_DATE_EPOCH} 86399)
set(ENV{CPATH} ${OUT}/d1)
says(CPATH "^one\n\"Jan  1 1970\" \"23:59:59\"\n$" -E -P env.c)
says(CPATH_I "^two\n" -E -P -Id2 env.c)
unset(ENV{CPATH})
set(ENV{C_INCLUDE_PATH} ${OUT}/d1)
says(C_INCLUDE_PATH "^one\n" -E -P env.c)
says(C_INCLUDE_PATH_isystem "^two\n" -E -P -isystem d2 env.c)
unset(ENV{C_INCLUDE_PATH})
says(idirafter "^two\n" -E -P -idirafter d1 -isystem d2 env.c)
set(ENV{SOURCE_DATE_EPOCH} soon)
execute_process(COMMAND ${XCC} -E -P -Id1 ${OUT}/env.c WORKING_DIRECTORY ${OUT} ERROR_VARIABLE e RESULT_VARIABLE rc)
if(rc EQUAL 0 OR NOT e MATCHES "SOURCE_DATE_EPOCH")
    string(APPEND bad "SOURCE_DATE_EPOCH=soon gave ${rc}:\n${e}\n")
endif()
unset(ENV{SOURCE_DATE_EPOCH})

# a machine-independent view of the meaning: _Static_assert in opts.c, each case a macro. The object keeps the sign of char
foreach(c "-DCHAR=255 -funsigned-char" "-DCHAR=-1 -fsigned-char" "-DCHAR=-1 -fno-unsigned-char"
        "-DCHAR=-1 -funsigned-char -fsigned-char" "-DENUMS=1 -fshort-enums" "-DENUMS=4" "-DENUMS=4 -fshort-enums -fno-short-enums"
        "-DPACK=5 -fpack-struct" "-DPACK=6 -fpack-struct=2" "-DPACK=8")
    separate_arguments(flags UNIX_COMMAND "${c}")
    execute_process(COMMAND ${XCC} -t x86_64-sysv ${flags} -c ${t}/opts.c -o ${OUT}/mean.o ERROR_VARIABLE e RESULT_VARIABLE rc)
    execute_process(COMMAND ${XCC} -t x86_64-sysv --bitcode ${OUT}/mean.o -nostdlib OUTPUT_QUIET ERROR_VARIABLE e2
        RESULT_VARIABLE r2)
    if(NOT rc EQUAL 0 OR NOT r2 EQUAL 0 OR e)
        string(APPEND bad "${c}: opts.c gave ${rc}, its object ${r2}:\n${e}${e2}\n")
    endif()
endforeach()

# the linker's options, in a run that links: one it does not know, and the kinds of a program that xcc does not make
foreach(c "-shared|-shared is not taken: a shared library" "-Wl,-shared|-shared is not taken"
        "-Wl,--no-such-option|-Wl,--no-such-option is not taken" "-r|-r is not taken: a relocatable object")
    string(REPLACE "|" ";" c "${c}")
    list(GET c 0 flag)
    list(GET c 1 want)
    execute_process(COMMAND ${XCC} -t x86_64-sysv ${flag} ${OUT}/m.c -o ${OUT}/no ERROR_VARIABLE e RESULT_VARIABLE rc)
    string(FIND "${e}" "${want}" at)
    if(NOT rc EQUAL 1 OR at EQUAL -1)
        string(APPEND bad "${flag} at a link gave ${rc}, not '${want}':\n${e}\n")
    endif()
endforeach()

# the document is the table's
execute_process(COMMAND ${XCC} --help=options OUTPUT_FILE ${OUT}/options.md RESULT_VARIABLE rc)
execute_process(COMMAND ${CMAKE_COMMAND} -E compare_files --ignore-eol ${OUT}/options.md ${SRC}/tools/xcc/options.md
    RESULT_VARIABLE same)
if(NOT rc EQUAL 0 OR NOT same EQUAL 0)
    string(APPEND bad "tools/xcc/options.md is not what the table writes: xcc --help=options > tools/xcc/options.md\n")
endif()

# GCC beside xcc: the lines that a configure script tries, one option each
if(GCC)
    execute_process(COMMAND ${GCC} --version OUTPUT_VARIABLE o ERROR_QUIET)
    execute_process(COMMAND ${GCC} -dumpmachine OUTPUT_VARIABLE machine ERROR_QUIET)
    if(o MATCHES "Free Software Foundation" AND machine MATCHES "^x86_64")
        set(n 0)
        foreach(f -O2 -O9 -Wall -Wextra -Wno-bogus -Wbogus -Werror -Werror=bogus -Wshadow -Wformat=2 -fPIC -fno-common
                -fbogus -fno-bogus -mbogus -mno-bogus -fvisibility=hidden -fvisibility=bogus -fno-strict-aliasing -fwrapv
                -std=c99 -std=gnu11 -std=c55 -ansi -pedantic -pipe -g -ggdb3 -m64 -msse4.2 -mavx2 -fomit-frame-pointer
                -ffunction-sections -fdata-sections -fno-exceptions -fstrict-overflow -fshort-enums
                -fpack-struct -funsigned-char -fexcess-precision=standard -ffast-math -fno-math-errno
                -fsanitize=bogus -ftls-model=initial-exec -ftls-model=bogus -fdiagnostics-color=never -flto -fno-lto
                -Wl,-bogus -Wl,-z,now -shared -static -rdynamic -qbogus --bogus -Wa,--noexecstack -fforce-addr
                -Wno-error -Wno-error=unused -Werror=implicit-function-declaration -Wdeclaration-after-statement)
            foreach(cc XCC GCC)
                execute_process(COMMAND ${${cc}} ${f} -c ${OUT}/m.c -o ${OUT}/cmp.o OUTPUT_VARIABLE o ERROR_VARIABLE e
                    RESULT_VARIABLE rc)
                if(NOT rc EQUAL 0)
                    set(${cc}_got refused)
                elseif(e STREQUAL "")
                    set(${cc}_got quiet)
                else()
                    set(${cc}_got said)
                endif()
            endforeach()
            math(EXPR n "${n} + 1")
            if(NOT XCC_got STREQUAL GCC_got)
                string(APPEND bad "${f}: xcc ${XCC_got}, ${GCC} ${GCC_got}\n")
            endif()
        endforeach()
        message(STATUS "xcc as ${GCC} for ${n} options")
    endif()
endif()

if(bad)
    message(FATAL_ERROR "${bad}")
endif()
