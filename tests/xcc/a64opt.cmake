# SPDX-License-Identifier: GPL-3.0-or-later
# Verify AArch64 cbcaot constant folding, b.cond-over-b inversion, and redundant ubfx 0,32 elimination:
#   1. Compile a64opt.c for aarch64-aapcs with xcc and translate with cbcaot_a64, then inspect the A64 ELF with a64opt.py.
#   2. Execute the standalone AArch64 ELF (natively on AArch64 Linux, under qemu-aarch64 if present, or on xspe's own
#      Sail-derived isa.a64 el0 interpreter via ctil --eval) and verify the 64-bit result digest matches host CC.
#   3. When host cbcaot + cbcaot_rt + CC are available, also execute under host xcc + cbcaot and verify parity.
cmake_minimum_required(VERSION 3.28)

file(MAKE_DIRECTORY "${OUT}")

# 1. AArch64 codegen verification
execute_process(
    COMMAND "${XCC}" -t aarch64-aapcs -O2 -DA64OPT_XCC_SYS --native --exe "${OUT}/a64opt_a64.cbc" "${SRC}/tests/xcc/a64opt.c"
    RESULT_VARIABLE rc OUTPUT_VARIABLE out ERROR_VARIABLE err)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "xcc (aarch64-aapcs) on a64opt.c failed (${rc}):\n${out}${err}")
endif()

execute_process(
    COMMAND "${CBCAOT_A64}" "${OUT}/a64opt_a64.cbc"
    OUTPUT_FILE "${OUT}/a64opt_a64.o" RESULT_VARIABLE rc ERROR_VARIABLE err)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "cbcaot_a64 on a64opt_a64.cbc failed (${rc}):\n${err}")
endif()

execute_process(
    COMMAND "${PYTHON}" "${SRC}/tests/xcc/a64opt.py" "${OUT}/a64opt_a64.o"
    RESULT_VARIABLE rc OUTPUT_VARIABLE out ERROR_VARIABLE err)
message(STATUS "${out}")
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "${err}")
endif()

# 2. Reference digest from host CC (when available)
set(cc_out "")
if(CC)
    execute_process(
        COMMAND "${CC}" -O2 "${SRC}/tests/xcc/a64opt.c" -o "${OUT}/a64opt_cc"
        RESULT_VARIABLE rc OUTPUT_VARIABLE out ERROR_VARIABLE err)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "host CC on a64opt.c failed (${rc}):\n${out}${err}")
    endif()
    execute_process(
        COMMAND "${OUT}/a64opt_cc"
        RESULT_VARIABLE rc OUTPUT_VARIABLE cc_out ERROR_VARIABLE err)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "a64opt_cc failed (${rc}):\n${err}")
    endif()
    string(STRIP "${cc_out}" cc_out)
endif()

# 3. Execute standalone AArch64 ELF and verify its 64-bit digest
execute_process(
    COMMAND "${CBCAOT_A64}" --standalone --exec "${OUT}/a64opt_a64_exe" "${OUT}/a64opt_a64.cbc"
    RESULT_VARIABLE rc OUTPUT_VARIABLE out ERROR_VARIABLE err)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "cbcaot_a64 --standalone --exec failed (${rc}):\n${out}${err}")
endif()

find_program(QEMU_AARCH64 NAMES qemu-aarch64 qemu-aarch64-static)
set(a64_out "")
set(a64_runner "")
if(CMAKE_HOST_SYSTEM_NAME STREQUAL "Linux" AND CMAKE_HOST_SYSTEM_PROCESSOR MATCHES "^(aarch64|arm64)$")
    set(a64_runner "native-a64")
    execute_process(
        COMMAND "${OUT}/a64opt_a64_exe"
        RESULT_VARIABLE rc OUTPUT_VARIABLE a64_out ERROR_VARIABLE err)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "a64opt_a64_exe (native) failed (${rc}):\n${a64_out}${err}")
    endif()
elseif(QEMU_AARCH64)
    set(a64_runner "${QEMU_AARCH64}")
    execute_process(
        COMMAND "${QEMU_AARCH64}" "${OUT}/a64opt_a64_exe"
        RESULT_VARIABLE rc OUTPUT_VARIABLE a64_out ERROR_VARIABLE err)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "a64opt_a64_exe (${QEMU_AARCH64}) failed (${rc}):\n${a64_out}${err}")
    endif()
elseif(CTIL AND A64_EVAL)
    set(a64_runner "ctil-a64-el0")
    execute_process(
        COMMAND "${PYTHON}" "${SRC}/tests/xcc/a64opt.py" --emit-eval "${OUT}/a64opt_a64_exe" "${OUT}/run_a64.lisp"
        RESULT_VARIABLE rc OUTPUT_VARIABLE out ERROR_VARIABLE err)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "a64opt.py --emit-eval failed (${rc}):\n${out}${err}")
    endif()
    execute_process(
        COMMAND "${CTIL}" --eval ${A64_EVAL} "${OUT}/run_a64.lisp"
        RESULT_VARIABLE rc OUTPUT_VARIABLE a64_out ERROR_VARIABLE err)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "ctil --eval isa.a64 el0 on a64opt_a64_exe failed (${rc}):\n${a64_out}${err}")
    endif()
else()
    message(STATUS "A64 output not run here")
endif()

if(a64_runner)
    string(STRIP "${a64_out}" a64_out)
    string(LENGTH "${a64_out}" a64_len)
    if(NOT a64_len EQUAL 16 OR NOT a64_out MATCHES "^[0-9a-f]+$")
        message(FATAL_ERROR "a64opt (${a64_runner}) produced unexpected output: '${a64_out}'")
    endif()
    if(cc_out AND NOT cc_out STREQUAL a64_out)
        message(FATAL_ERROR "a64opt A64 digest mismatch: host CC='${cc_out}' vs A64 (${a64_runner})='${a64_out}'")
    endif()
    message(STATUS "a64opt A64 digest match (${a64_runner}): ${a64_out}")
endif()

# 4. Functional parity: host CC vs xcc + host cbcaot
if(CBCAOT AND RT AND CC)
    set(libc_files
        "${SRC}/tools/xcc/libc/start.c"
        "${SRC}/tools/xcc/libc/sys.c"
        "${SRC}/tools/xcc/libc/malloc.c")
    execute_process(
        COMMAND "${XCC}" -O2 --native --exe "${OUT}/a64opt_host.cbc" "${SRC}/tests/xcc/a64opt.c" ${libc_files}
        RESULT_VARIABLE rc OUTPUT_VARIABLE out ERROR_VARIABLE err)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "xcc (host) on a64opt.c failed (${rc}):\n${out}${err}")
    endif()
    execute_process(
        COMMAND "${CBCAOT}" "${OUT}/a64opt_host.cbc"
        OUTPUT_FILE "${OUT}/a64opt_host.o" RESULT_VARIABLE rc ERROR_VARIABLE err)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "cbcaot on a64opt_host.cbc failed (${rc}):\n${err}")
    endif()
    execute_process(
        COMMAND "${CC}" "${OUT}/a64opt_host.o" "${RT}" -lm -o "${OUT}/a64opt_aot"
        RESULT_VARIABLE rc OUTPUT_VARIABLE out ERROR_VARIABLE err)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "link a64opt_aot failed (${rc}):\n${out}${err}")
    endif()
    execute_process(
        COMMAND "${OUT}/a64opt_aot"
        RESULT_VARIABLE rc OUTPUT_VARIABLE aot_out ERROR_VARIABLE err)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "a64opt_aot failed (${rc}):\n${err}")
    endif()
    string(STRIP "${aot_out}" aot_out)
    if(NOT cc_out STREQUAL aot_out)
        message(FATAL_ERROR "a64opt digest mismatch: host CC='${cc_out}' vs xcc+cbcaot='${aot_out}'")
    endif()
    message(STATUS "a64opt host digest match: ${aot_out}")
endif()
