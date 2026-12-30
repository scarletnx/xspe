# SPDX-License-Identifier: GPL-3.0-or-later
# Calls of the host (tools/xcc/README.md, "Calls of the host"): with --native,
# hostcall_a.c's calls of functions no file defines are hcall 0, 1, 2 and the
# listing names each entry with its signature; with hostcall_b.c too, the
# second signature of host_put is refused by name; hostcall_v.c's call with
# variable arguments has their classes, and a second shape has an entry of its
# own; without --native, a call of
# a function no file defines is refused as before. hostobj.c's object no file
# defines is the host's, an entry of signature *; a thread-local is refused, while a static
# pointer to the host object is populated by the initializer.
# cmake -DXCC=... -DSRC=<the source tree> -P hostcall.cmake
cmake_minimum_required(VERSION 3.28)
set(t ${SRC}/tests/xcc)
set(bad)
execute_process(COMMAND ${XCC} --native --bitcode ${t}/hostcall_a.c OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
foreach(want "hcall 0" "hcall 1" "hcall 2" "host 0 host_note v:," "host 1 host_put w:ii," "host 2 host_sqrt d:d,")
    if(NOT rc EQUAL 0 OR NOT o MATCHES "${want}")
        string(APPEND bad "--native --bitcode hostcall_a.c (${rc}): no '${want}' in\n${o}${e}\n")
    endif()
endforeach()
execute_process(COMMAND ${XCC} --native --bitcode ${t}/hostcall_a.c ${t}/hostcall_b.c
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
if(rc EQUAL 0 OR NOT e MATCHES "the host function host_put is called as i:i here and as w:ii before: one host function, one signature")
    string(APPEND bad "two signatures of host_put gave ${rc}:\n${o}${e}\n")
endif()
execute_process(COMMAND ${XCC} --bitcode ${t}/hostcall_a.c OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
if(rc EQUAL 0 OR NOT e MATCHES "the function host_note, which no file defines")
    string(APPEND bad "a call of the host without --native gave ${rc}:\n${o}${e}\n")
endif()
foreach(case "|host 0 host_sys i:iiii," "FLT|host 1 host_sys i:id," "TWO|host 1 host_sys i:ii,")
    string(REPLACE "|" ";" case "${case}")
    list(POP_FRONT case def want)
    if(def)
        set(def -D${def})
    endif()
    execute_process(COMMAND ${XCC} --native --bitcode ${def} ${t}/hostcall_v.c OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0 OR NOT o MATCHES "${want}" OR (def AND NOT o MATCHES "hcall 1"))
        string(APPEND bad "--native --bitcode ${def} hostcall_v.c (${rc}): no '${want}' in\n${o}${e}\n")
    endif()
endforeach()
execute_process(COMMAND ${XCC} --native --bitcode ${t}/hostobj.c OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
if(NOT rc EQUAL 0 OR NOT o MATCHES "host 0 host_count \\*,")
    string(APPEND bad "--native --bitcode hostobj.c (${rc}): no 'host 0 host_count *' in\n${o}${e}\n")
endif()
execute_process(COMMAND ${XCC} --native --bitcode -DTLS ${t}/hostobj.c OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
if(rc EQUAL 0 OR NOT e MATCHES "the host's thread-local object host_tls: each host thread has its own")
    string(APPEND bad "a host thread-local gave ${rc}:\n${o}${e}\n")
endif()
execute_process(COMMAND ${XCC} --native --bitcode -DINIT ${t}/hostobj.c OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
foreach(want "object where " "host 0 host_count \\*," "function __xcc_c_host_init " "st(32|64) ")
    if(NOT rc EQUAL 0 OR NOT o MATCHES "${want}")
        string(APPEND bad "host address initializer (${rc}): missing '${want}' in\n${o}${e}\n")
    endif()
endforeach()
if(bad)
    message(FATAL_ERROR "${bad}")
endif()
