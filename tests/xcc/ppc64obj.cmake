# SPDX-License-Identifier: GPL-3.0-or-later
# cbcaot_ppc64 end-to-end smoke test: xcc --native --exe lowers a C program to a CBC image,
# cbcaot_ppc64 translates it to an ELF64 big-endian PowerPC64 object (zero cbcppc pair file; derived from
# src/isa/ppc DEFPPU + src/isel/guest-cbc.lisp + host-neutral src/rec/aot.lisp), and this
# script checks the ELF64 header (ET_REL, ELFDATA2MSB, EM_PPC64=21) and the presence of the AOT symbols.
# cmake -DXCC=... -DCBCAOT_PPC64=... -DSRC=<source tree> -DOUT=<dir> -P ppc64obj.cmake
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY "${OUT}")
set(lib)
foreach(f start.c sys.c malloc.c)
    list(APPEND lib "${SRC}/tools/xcc/libc/${f}")
endforeach()
set(img "${OUT}/ppc64obj.exe")
set(obj "${OUT}/ppc64obj.o")
execute_process(COMMAND "${XCC}" -t ppc64-elf --native --exe "${img}" "${SRC}/tests/xcc/exe.c" ${lib}
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "xcc --native --exe failed (${rc}):\n${out}${err}")
endif()
execute_process(COMMAND "${CBCAOT_PPC64}" "${img}"
    OUTPUT_FILE "${obj}" ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "cbcaot_ppc64 failed (${rc}):\n${err}")
endif()
file(SIZE "${obj}" sz)
if(sz LESS 64)
    message(FATAL_ERROR "cbcaot_ppc64 produced a truncated object (${sz} bytes)")
endif()
file(READ "${obj}" hdr LIMIT 64 HEX)
string(SUBSTRING "${hdr}" 0 12 ident)
string(SUBSTRING "${hdr}" 32 4 etype)
string(SUBSTRING "${hdr}" 36 4 emachine)
set(bad)
if(NOT ident STREQUAL "7f454c460202")
    string(APPEND bad "e_ident is ${ident}, expected 7f454c460202 (ELF64 big-endian)\n")
endif()
if(NOT etype STREQUAL "0001")
    string(APPEND bad "e_type is ${etype}, expected 0001 (ET_REL)\n")
endif()
if(NOT emachine STREQUAL "0015")
    string(APPEND bad "e_machine is ${emachine}, expected 0015 (EM_PPC64 = 21)\n")
endif()
file(STRINGS "${obj}" syms REGEX "cbc_aot_(text|table|image|desc|fns)")
foreach(sym cbc_aot_text cbc_aot_table cbc_aot_image cbc_aot_desc cbc_aot_fns)
    if(NOT "${syms}" MATCHES "${sym}")
        string(APPEND bad "missing symbol ${sym} in ${obj}\n")
    endif()
endforeach()
if(bad)
    message(FATAL_ERROR "cbcaot_ppc64 ELF64 check failed:\n${bad}")
endif()
# Verify PPC64 unified param-slot hcall compiles, a ninth argument goes to its place on the stack, past the links' 48
# bytes and the eight registers' (std r11,112(r1)), and little-endian images and ELFv1 thunks refuse by name
file(WRITE "${OUT}/ppc_hcall_ok.c"
    "extern int host_di(double x, int y);\nint main(void) { return host_di(1.5, 42); }\n")
execute_process(COMMAND "${XCC}" -t ppc64-elf --native --exe "${OUT}/ppc_hcall_ok.exe" "${OUT}/ppc_hcall_ok.c" ${lib}
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "xcc ppc_hcall_ok.c failed (${rc}):\n${o}${e}")
endif()
execute_process(COMMAND "${CBCAOT_PPC64}" "${OUT}/ppc_hcall_ok.exe"
    OUTPUT_FILE "${OUT}/ppc_hcall_ok.o" ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "cbcaot_ppc64 unexpectedly refused host_di (${rc}):\n${e}")
endif()
function(check_ppc_refuse tag target sym code extra_lib)
    file(WRITE "${OUT}/${tag}.c" "${code}\n")
    execute_process(COMMAND "${XCC}" ${target} --native --exe "${OUT}/${tag}.exe" "${OUT}/${tag}.c" ${extra_lib}
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "xcc ${tag}.c failed (${rc}):\n${o}${e}")
    endif()
    execute_process(COMMAND "${CBCAOT_PPC64}" "${OUT}/${tag}.exe"
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
    if(rc EQUAL 0 OR NOT "${o}${e}" MATCHES "${sym}")
        message(FATAL_ERROR "cbcaot_ppc64 failed to refuse ${tag} by name (rc=${rc}):\n${o}${e}")
    endif()
endfunction()
function(check_ppc_ninth tag code)
    file(WRITE "${OUT}/${tag}.c" "${code}\n")
    foreach(step "${XCC};-t;ppc64-elf;--native;--exe;${OUT}/${tag}.exe;${OUT}/${tag}.c;${lib}" "${CBCAOT_PPC64};${OUT}/${tag}.exe")
        execute_process(COMMAND ${step} OUTPUT_FILE "${OUT}/${tag}.o" ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
        if(NOT rc EQUAL 0)
            list(JOIN step " " line)
            message(FATAL_ERROR "${line}\nended with ${rc}:\n${e}")
        endif()
    endforeach()
    file(READ "${OUT}/${tag}.o" hex HEX)
    if(NOT hex MATCHES "f9610070")
        message(FATAL_ERROR "${tag}: no store of the ninth argument at 112(r1)")
    endif()
endfunction()
check_ppc_ninth(ppc_over9
    "extern int host_over9(int a,int b,int c,int d,int e,int f,int g,int h,int i); int main(void) { return host_over9(1,2,3,4,5,6,7,8,9); }")
check_ppc_ninth(ppc_fp_slot_over
    "extern int host_d8i(double a,double b,double c,double d,double e,double f,double g,double h,int i); int main(void) { return host_d8i(1,2,3,4,5,6,7,8,9); }")
check_ppc_refuse(ppc_le_image "" "data is little-endian"
    "extern int host_be_var; int main(void) { return host_be_var; }" "${lib}")
check_ppc_refuse(ppc_elfv1_thunk "-t;ppc64-elf" exp_elfv1_fn
    "int exp_elfv1_fn(int x) { return x + 1; }" "")
# Verify 1/2/4/8-byte atomics compile cleanly
file(WRITE "${OUT}/ppc_atomics.c"
    "static unsigned char a8; static unsigned short a16; static unsigned int a32; static unsigned long long a64;\n"
    "int main(void) {\n"
    "  unsigned char e8 = 0; unsigned short e16 = 0; unsigned int e32 = 0; unsigned long long e64 = 0;\n"
    "  __atomic_compare_exchange_n(&a8, &e8, 1, 0, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST);\n"
    "  __atomic_compare_exchange_n(&a16, &e16, 2, 0, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST);\n"
    "  __atomic_compare_exchange_n(&a32, &e32, 3, 0, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST);\n"
    "  __atomic_compare_exchange_n(&a64, &e64, 4, 0, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST);\n"
    "  return (int)(__atomic_fetch_add(&a8, 1, __ATOMIC_SEQ_CST) + __atomic_fetch_add(&a16, 1, __ATOMIC_SEQ_CST) +\n"
    "               __atomic_fetch_and(&a32, 3, __ATOMIC_SEQ_CST) + __atomic_fetch_add(&a64, 1, __ATOMIC_SEQ_CST));\n"
    "}\n")
execute_process(COMMAND "${XCC}" -t ppc64-elf --native --exe "${OUT}/ppc_atomics.exe" "${OUT}/ppc_atomics.c" ${lib}
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "xcc ppc_atomics.c failed (${rc}):\n${o}${e}")
endif()
execute_process(COMMAND "${CBCAOT_PPC64}" "${OUT}/ppc_atomics.exe"
    OUTPUT_FILE "${OUT}/ppc_atomics.o" ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "cbcaot_ppc64 failed on PPC64 1/2/4/8-byte atomics (${rc}):\n${e}")
endif()

# A comparison as a value is the condition register's bit moved to a register, not a 1 and a 0 with a choice between them,
# which takes a mask where the host has no conditional move: no LI, NEG or ANDC in the functions of compare.c
if(NOT OBJDUMP)
    message(STATUS "ppc64obj: no llvm-objdump, the code of a comparison is not checked")
    return()
endif()
file(WRITE "${OUT}/compare.c" "int compare_less(int a, int b) { return a < b; }
int compare_sum(unsigned a, unsigned b, unsigned c) { return (a < b) + (b == c); }
long compare_long(long a, long b) { return a <= b; }
int compare_not(int a, int b) { return a != b; }
int main(int n, char **v) { return compare_less(n, 5) + compare_sum(n, 3, 3) + (int)compare_long(n, 9) + compare_not(n, 1); }\n")
execute_process(COMMAND "${XCC}" -O2 --native --exe "${OUT}/compare.exe" "${OUT}/compare.c" ${lib}
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "xcc compare.c failed (${rc}):\n${o}${e}")
endif()
execute_process(COMMAND "${CBCAOT_PPC64}" "${OUT}/compare.exe"
    OUTPUT_FILE "${OUT}/compare.o" ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "cbcaot_ppc64 compare.c failed (${rc}):\n${e}")
endif()
execute_process(COMMAND "${OBJDUMP}" -d --no-show-raw-insn "${OUT}/compare.o" OUTPUT_VARIABLE dis ERROR_VARIABLE e RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "${OBJDUMP} compare.o failed (${rc}):\n${e}")
endif()
foreach(fn compare_less compare_sum compare_long compare_not)
    string(FIND "${dis}" "<${fn}.cbc>:\n" at)
    if(at EQUAL -1)
        message(FATAL_ERROR "no ${fn}.cbc in the disassembly")
    endif()
    string(SUBSTRING "${dis}" ${at} -1 text)
    string(FIND "${text}" "\n\n" end)
    string(SUBSTRING "${text}" 0 ${end} text)
    if(NOT text MATCHES "\tm[ft]o?crf? |\tcntlz")
        string(APPEND bad "${fn} takes no bit of the condition register:\n${text}\n")
    endif()
    if(text MATCHES "\t(li|neg|andc)[ \t]")
        string(APPEND bad "${fn} makes its 1 and its 0 and chooses:\n${text}\n")
    endif()
endforeach()
if(bad)
    message(FATAL_ERROR "${bad}")
endif()
