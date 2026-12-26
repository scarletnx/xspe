# SPDX-License-Identifier: GPL-3.0-or-later
# Regression test: cbcaot must preserve volatile local stores/loads and volatile
# local SP-derived pointer loads (no mem2reg promotion, dead-store elimination,
# store-forwarding, or aot-fold-sp-addr rewriting).
# cmake -DXCC=... -DCBCAOT=... [-DOBJDUMP=...] -DLIBC=... -DSRC=... -DOUT=... -P vol_local.cmake
cmake_minimum_required(VERSION 3.28)
file(REMOVE_RECURSE "${OUT}")
file(MAKE_DIRECTORY "${OUT}")

set(ENV{PATH} "/nonexistent")

# 1. Standalone execution at -O2
execute_process(COMMAND "${XCC}" -O2 --standalone "${SRC}" -o "${OUT}/vol_local"
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "xcc -O2 --standalone vol_local.c failed (${rc}):\n${o}${e}")
endif()
execute_process(COMMAND "${OUT}/vol_local"
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 30)
if(NOT rc EQUAL 0 OR NOT o STREQUAL "vol_local ok\n")
    message(FATAL_ERROR "vol_local failed (${rc}):\n${o}${e}")
endif()

if(NOT CBCAOT OR NOT LIBC)
    return()
endif()

set(lib)
foreach(f start.c sys.c malloc.c)
    list(APPEND lib "${LIBC}/${f}")
endforeach()

# 2. Native --exe + cbcaot + disassembly check
execute_process(COMMAND "${XCC}" -O2 --native --exe "${OUT}/vol_local.cbc" "${SRC}" ${lib}
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "xcc -O2 --native --exe vol_local.c failed (${rc}):\n${o}${e}")
endif()
execute_process(COMMAND "${CBCAOT}" "${OUT}/vol_local.cbc"
    OUTPUT_FILE "${OUT}/vol_local.o" ERROR_VARIABLE e RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "cbcaot failed on vol_local.cbc (${rc}):\n${e}")
endif()
if(NOT OBJDUMP OR NOT CMAKE_HOST_SYSTEM_PROCESSOR MATCHES "^(x86_64|AMD64|amd64)$")
    return()
endif()
execute_process(COMMAND "${OBJDUMP}" -d --no-show-raw-insn "${OUT}/vol_local.o"
    OUTPUT_VARIABLE dis ERROR_VARIABLE de RESULT_VARIABLE drc)
if(NOT drc EQUAL 0)
    message(FATAL_ERROR "${OBJDUMP} failed on vol_local.o (${drc}):\n${de}")
endif()

function(extract_fn fn out_var)
    string(FIND "${dis}" "<${fn}.cbc>:\n" at)
    if(at LESS 0)
        message(FATAL_ERROR "vol_local.o missing function <${fn}.cbc>")
    endif()
    string(SUBSTRING "${dis}" ${at} -1 body)
    string(FIND "${body}" "\n\n" end)
    if(end GREATER 0)
        string(SUBSTRING "${body}" 0 ${end} body)
    endif()
    set(${out_var} "${body}" PARENT_SCOPE)
endfunction()

# Count guest-memory loads/stores (excluding %rbp/%rsp host-frame/guest-state spills)
function(count_mem_ops body mnem is_store out_var)
    string(REPLACE "\n" ";" lines "${body}")
    set(n 0)
    foreach(line IN LISTS lines)
        if(line MATCHES "[ \t]${mnem}[ \t]+" AND line MATCHES "\\(%r" AND NOT line MATCHES "\\(%rbp\\)" AND NOT line MATCHES "\\(%rsp\\)")
            if(is_store)
                if(line MATCHES ",[^,]*\\(%r")
                    math(EXPR n "${n} + 1")
                endif()
            else()
                if(line MATCHES "\\(%r[^,]*,")
                    math(EXPR n "${n} + 1")
                endif()
            endif()
        endif()
    endforeach()
    set(${out_var} ${n} PARENT_SCOPE)
endfunction()

extract_fn(vol_local_rw body_rw)
# Must keep at least 2 volatile stores and 2 volatile loads on the guest stack (not promoted/forwarded)
count_mem_ops("${body_rw}" "movl" 1 n_rw_st)
count_mem_ops("${body_rw}" "movl" 0 n_rw_ld)
if(n_rw_st LESS 2 OR n_rw_ld LESS 2)
    message(FATAL_ERROR "vol_local_rw lost volatile accesses (st=${n_rw_st}, ld=${n_rw_ld}):\n${body_rw}")
endif()

extract_fn(vol_local_dead_store body_ds)
# Must keep both volatile stores (neither killed by dead-frame-store or mem2reg Pass A)
count_mem_ops("${body_ds}" "movl" 1 n_ds_st)
if(n_ds_st LESS 2)
    message(FATAL_ERROR "vol_local_dead_store lost volatile stores (st=${n_ds_st}):\n${body_ds}")
endif()

extract_fn(vol_sp_ptr body_sp)
# Must keep the 64-bit volatile store & 64-bit volatile load of vp (not folded to addi)
count_mem_ops("${body_sp}" "movq" 1 n_sp_st)
count_mem_ops("${body_sp}" "movq" 0 n_sp_ld)
if(n_sp_st LESS 1 OR n_sp_ld LESS 1)
    message(FATAL_ERROR "vol_sp_ptr folded/eliminated volatile pointer (st64=${n_sp_st}, ld64=${n_sp_ld}):\n${body_sp}")
endif()
