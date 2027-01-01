# SPDX-License-Identifier: GPL-3.0-or-later
# End-to-end big-endian PPC64 cbcaot test:
#   1. xcc -t ppc64-elf --native --exe emits a flags-bit-6 big-endian CBC image,
#      cbcaot_ppc64 translates it to an ELF64 big-endian object with zero byte-swapped
#      loads/stores in .text, and isa.ppc:ppu-step executes the compiled PPC64 blocks.
#   2. Same end-to-end execution check for xcc -t ppc64-elfv2 --native --exe.
#   3. Big-endian host objects (extern int host_be_var) and host calls (host_di) succeed
#      on cbcaot_ppc64 when the image is big-endian (flags bit 6).
#   4. Little-endian cbcaot (when provided) still refuses the big-endian image.
# cmake -DXCC=... -DCBCAOT_PPC64=... [-DCBCAOT_LE=...] -DCTIL=... "-DCORE=..." "-DPPC=..."
#       -DSRC=... -DOUT=... -P ppc64be.cmake
cmake_minimum_required(VERSION 3.28)
include(${CMAKE_CURRENT_LIST_DIR}/../caches.cmake)
file(REMOVE_RECURSE "${OUT}")
file(MAKE_DIRECTORY "${OUT}")
set(t "${SRC}/tests/xcc")

function(check_be_target tag target)
    set(img "${OUT}/${tag}.exe")
    set(obj "${OUT}/${tag}.o")
    execute_process(COMMAND "${XCC}" -t "${target}" --native --exe "${img}" "${t}/ppc64be.c"
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "xcc -t ${target} --native --exe failed (${rc}):\n${o}${e}")
    endif()
    # Verify CBCEXE04 header flags word (offset 32, LE u64) has bit 6 (0x40) set
    file(READ "${img}" hdr OFFSET 32 LIMIT 1 HEX)
    math(EXPR fbyte "0x${hdr}")
    math(EXPR bit6 "${fbyte} & 64")
    if(NOT bit6 EQUAL 64)
        message(FATAL_ERROR "${img}: flags low byte 0x${hdr} does not have big-endian bit 6 set")
    endif()
    execute_process(COMMAND "${CBCAOT_PPC64}" "${img}"
        OUTPUT_FILE "${obj}" ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "cbcaot_ppc64 failed on ${target} big-endian image (${rc}):\n${e}")
    endif()
    # Execute emitted PPC64 big-endian .text on isa.ppc:ppu-step
    file(WRITE "${OUT}/${tag}_path.lisp" "(in-package :isa.ppc)\n(defparameter *ppc64be-obj-path* \"${obj}\")\n")
    execute_process(COMMAND "${CTIL}" --eval ${ctil_cache_args} ${CORE} ${PPC}
        "${OUT}/${tag}_path.lisp" "${t}/ppc64be_run.lisp"
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 180)
    if(NOT rc EQUAL 0 OR NOT "${o}" MATCHES "^ppc64be-ok ")
        message(FATAL_ERROR "ppc64be_run.lisp failed for ${target} (rc=${rc}):\n${o}${e}")
    endif()
endfunction()

check_be_target(ppc64_elf   ppc64-elf)
check_be_target(ppc64_elfv2 ppc64-elfv2)

# Verify big-endian host objects, host calls, indirect host callr (double+int), and BE host inline hook (memcpy)
file(WRITE "${OUT}/be_host_obj.c"
    "extern int host_be_var;\n"
    "extern int host_di(double x, int y);\n"
    "extern void *memcpy(void *dst, const void *src, unsigned long n);\n"
    "typedef int (*di_fn)(double, int);\n"
    "static int local_di(double x, int y) { return (int)x + y; }\n"
    "static di_fn g_di_tab[2] = { local_di, host_di };\n"
    "static unsigned char g_src[8] = { 1, 2, 3, 4, 5, 6, 7, 8 };\n"
    "static unsigned char g_dst[8];\n"
    "int call_di(int idx, double x, int y) { return g_di_tab[idx](x, y); }\n"
    "int __xcc_start(void) {\n"
    "    memcpy(g_dst, g_src, 8);\n"
    "    return host_be_var + host_di(1.5, 42) + call_di(1, 2.5, 7) + g_dst[7];\n"
    "}\n")
execute_process(COMMAND "${XCC}" -t ppc64-elf --native --exe "${OUT}/be_host_obj.exe" "${OUT}/be_host_obj.c"
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "xcc -t ppc64-elf be_host_obj.c failed (${rc}):\n${o}${e}")
endif()
execute_process(COMMAND "${CBCAOT_PPC64}" "${OUT}/be_host_obj.exe"
    OUTPUT_FILE "${OUT}/be_host_obj.o" ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "cbcaot_ppc64 refused big-endian host object/call (${rc}):\n${e}")
endif()
file(WRITE "${OUT}/be_host_path.lisp"
    "(in-package :isa.ppc)\n"
    "(defparameter *ppc64be-mode* :host-obj)\n"
    "(defparameter *ppc64be-obj-path* \"${OUT}/be_host_obj.o\")\n"
    "(defparameter *ppc64be-exe-path* \"${OUT}/be_host_obj.exe\")\n")
execute_process(COMMAND "${CTIL}" --eval ${ctil_cache_args} ${CORE} ${PPC}
    "${OUT}/be_host_path.lisp" "${t}/ppc64be_run.lisp"
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 180)
if(NOT rc EQUAL 0 OR NOT "${o}" MATCHES "^ppc64be-host-ok")
    message(FATAL_ERROR "ppc64be host-obj verification failed (rc=${rc}):\n${o}${e}")
endif()

# Verify 32-bit big-endian PPC (cbcaot_ppc32) also emits lwsync for lda/stl acquire/release
if(DEFINED CBCAOT_PPC32 AND NOT CBCAOT_PPC32 STREQUAL "")
    file(WRITE "${OUT}/ppc32_acq.c"
        "#include <stdint.h>\n"
        "static uint32_t g_v = 1u;\n"
        "int __xcc_start(void) {\n"
        "    __atomic_store_n(&g_v, 0x12345678u, __ATOMIC_RELEASE);\n"
        "    return (int)__atomic_load_n(&g_v, __ATOMIC_ACQUIRE);\n"
        "}\n")
    execute_process(COMMAND "${XCC}" -t ppc32-sysv --native --exe "${OUT}/ppc32_acq.exe" "${OUT}/ppc32_acq.c"
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "xcc -t ppc32-sysv ppc32_acq.c failed (${rc}):\n${o}${e}")
    endif()
    execute_process(COMMAND "${CBCAOT_PPC32}" "${OUT}/ppc32_acq.exe"
        OUTPUT_FILE "${OUT}/ppc32_acq.o" ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "cbcaot_ppc32 failed on ppc32_acq.exe (${rc}):\n${e}")
    endif()
    file(WRITE "${OUT}/ppc32_acq_path.lisp"
        "(in-package :isa.ppc)\n"
        "(defparameter *ppc64be-mode* :ppc32-acqrel)\n"
        "(defparameter *ppc64be-obj-path* \"${OUT}/ppc32_acq.o\")\n")
    execute_process(COMMAND "${CTIL}" --eval ${ctil_cache_args} ${CORE} ${PPC}
        "${OUT}/ppc32_acq_path.lisp" "${t}/ppc64be_run.lisp"
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 180)
    if(NOT rc EQUAL 0 OR NOT "${o}" MATCHES "^ppc32be-acqrel-ok ")
        message(FATAL_ERROR "ppc32be lwsync verification failed (rc=${rc}):\n${o}${e}")
    endif()
    # Verify 32-bit big-endian PPC refuses 64-bit lda/stl by name instead of tearing into two 32-bit accesses
    file(WRITE "${OUT}/ppc32_acq64.c"
        "#include <stdint.h>\n"
        "static uint64_t g_v64 = 1ull;\n"
        "int __xcc_start(void) {\n"
        "    __atomic_store_n(&g_v64, 0x1122334455667788ull, __ATOMIC_RELEASE);\n"
        "    return (int)__atomic_load_n(&g_v64, __ATOMIC_ACQUIRE);\n"
        "}\n")
    execute_process(COMMAND "${XCC}" -t ppc32-sysv --native --exe "${OUT}/ppc32_acq64.exe" "${OUT}/ppc32_acq64.c"
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "xcc -t ppc32-sysv ppc32_acq64.c failed (${rc}):\n${o}${e}")
    endif()
    execute_process(COMMAND "${CBCAOT_PPC32}" "${OUT}/ppc32_acq64.exe"
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
    if(rc EQUAL 0 OR NOT "${e}" MATCHES "unsupported 64-bit acquire/release opcode")
        message(FATAL_ERROR "cbcaot_ppc32 failed to refuse 64-bit lda/stl (rc=${rc}):\n${o}${e}")
    endif()
endif()

# Verify little-endian cbcaot still refuses big-endian images
if(DEFINED CBCAOT_LE AND NOT CBCAOT_LE STREQUAL "")
    execute_process(COMMAND "${CBCAOT_LE}" "${OUT}/ppc64_elf.exe"
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
    if(rc EQUAL 0 OR NOT "${e}" MATCHES "the image's data is big-endian")
        message(FATAL_ERROR "little-endian cbcaot failed to refuse big-endian image (rc=${rc}):\n${o}${e}")
    endif()
endif()
