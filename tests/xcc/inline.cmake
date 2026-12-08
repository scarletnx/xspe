# SPDX-License-Identifier: GPL-3.0-or-later
# xcc's inlining in its listing (tools/xcc/lower.c, "inlining"): inline_list.c's caller holds no call of
# twice, which is always_inline, and its call of never, noinline, stays; recursive's fact, always_inline and
# calling itself, is lowered in place to its depth, then stays a call, which a note says.
# cmake -DXCC=... -DSRC=<tests/xcc> -P inline.cmake
execute_process(COMMAND ${XCC} --bitcode ${SRC}/inline_list.c OUTPUT_VARIABLE out ERROR_VARIABLE err
    RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "xcc --bitcode inline_list.c ended with ${rc}:\n${err}")
endif()
# each function's address: the word after its name's line
string(REGEX MATCHALL "\n[a-z_]+:\n[0-9a-f]+ " heads "\n${out}")
set(bad)
foreach(h ${heads})
    string(REGEX MATCH "([a-z_]+):\n([0-9a-f]+)" m "${h}")
    set(at_${CMAKE_MATCH_1} ${CMAKE_MATCH_2})
endforeach()
foreach(f twice never caller fact)
    if(NOT at_${f})
        string(APPEND bad "no function ${f} in the listing\n")
    endif()
endforeach()
string(REGEX MATCH "\ncaller:\n[^:]*" body "\n${out}")
if(body MATCHES "call ${at_twice}")
    string(APPEND bad "caller still calls twice (at ${at_twice}), which is always_inline:\n${body}\n")
endif()
if(NOT body MATCHES "call ${at_never}")
    string(APPEND bad "caller no longer calls never (at ${at_never}), which is noinline:\n${body}\n")
endif()
if(NOT err MATCHES "in recursive, the call of fact stays a call: it is in its own bodies 2 deep")
    string(APPEND bad "no note of recursive's fact cut at its depth; xcc said:\n${err}\n")
endif()
if(bad)
    message(FATAL_ERROR "${bad}")
endif()
