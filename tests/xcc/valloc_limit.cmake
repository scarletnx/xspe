# SPDX-License-Identifier: GPL-3.0-or-later
# valloc_limit.cmake: verify that xcc's virtual-reserved pools keep explicit capacity bounds
# and stop cleanly with a diagnostic naming the pool and its limit (#6392).
#   cmake -DXCC=<xcc> -DOUT=<dir> -P valloc_limit.cmake
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY ${OUT})
set(bad "")

# 1. Reach xcc-tok-m (524288) in the virtual-reserved token pool (*tk*):
#    macro bodies filling region M past +tk-m+ -> explicit capacity diagnostic, exit 1.
string(REPEAT "1 " 1024 body_1k)
set(tokm_lines "")
set(chunk "")
foreach(i RANGE 0 515)
    string(APPEND chunk "#define M${i} ${body_1k}\n")
    if(i EQUAL 127 OR i EQUAL 255 OR i EQUAL 383 OR i EQUAL 515)
        string(APPEND tokm_lines "${chunk}")
        set(chunk "")
    endif()
endforeach()
string(APPEND tokm_lines "int x = 0;\n")
file(WRITE ${OUT}/tokm_limit.c "${tokm_lines}")
execute_process(COMMAND ${XCC} -w -c -o ${OUT}/tokm_limit.o ${OUT}/tokm_limit.c
    WORKING_DIRECTORY ${OUT} TIMEOUT 120
    OUTPUT_QUIET ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 1 OR NOT err MATCHES "xcc: a capacity is full \\(8, xcc-tok-m \\([0-9]+\\)\\)")
    string(APPEND bad "tokm_limit: expected rc=1 and 'xcc: a capacity is full (8, xcc-tok-m (...))', got rc=${rc}: ${err}\n")
endif()

# 2. Reach xcc-funcs (65536) in the virtual-reserved lowering store (*lw*):
#    65536 function definitions -> explicit capacity diagnostic, exit 1.
set(funcs_lines "")
set(chunk "")
foreach(i RANGE 0 65535)
    string(APPEND chunk "void f${i}(void){}\n")
    if(i EQUAL 8191 OR i EQUAL 16383 OR i EQUAL 24575 OR i EQUAL 32767
       OR i EQUAL 40959 OR i EQUAL 49151 OR i EQUAL 57343 OR i EQUAL 65535)
        string(APPEND funcs_lines "${chunk}")
        set(chunk "")
    endif()
endforeach()
file(WRITE ${OUT}/funcs_limit.c "${funcs_lines}")
execute_process(COMMAND ${XCC} -w --bitcode ${OUT}/funcs_limit.c
    WORKING_DIRECTORY ${OUT} TIMEOUT 120
    OUTPUT_QUIET ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 1 OR NOT err MATCHES "xcc: a capacity is full \\(15, xcc-funcs \\([0-9]+\\)\\)")
    string(APPEND bad "funcs_limit: expected rc=1 and 'xcc: a capacity is full (15, xcc-funcs (...))', got rc=${rc}: ${err}\n")
endif()

# 3. A limit that is no pool's says its own name, not the lowering's (they had one number): 65 pushes, 64 kept.
string(REPEAT "#pragma pack(push)\n" 65 pushes)
file(WRITE ${OUT}/pack_limit.c "${pushes}int x;\n")
execute_process(COMMAND ${XCC} -w --bitcode ${OUT}/pack_limit.c
    WORKING_DIRECTORY ${OUT} TIMEOUT 120
    OUTPUT_QUIET ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 1 OR NOT err MATCHES "xcc: a capacity is full \\(19, #pragma pack\\(push\\) stack \\(64\\)\\)")
    string(APPEND bad "pack_limit: expected rc=1 and 'xcc: a capacity is full (19, #pragma pack(push) stack (64))', got rc=${rc}: ${err}\n")
endif()

if(bad)
    message(FATAL_ERROR "${bad}")
endif()
