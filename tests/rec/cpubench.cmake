# SPDX-License-Identifier: GPL-3.0-or-later
# Build and run a declarative CPU backend micro-benchmark (tests/rec/cpubench.lisp),
# fail on any parity mismatch ("DIFFER"), and optionally append per-commit CSV rows
# (-DCSV=<path>) for historical progress tracking.
#
# Usage:
#   cmake -DCTIL=... -DCC=... -DRT=<resolute dir> -DOUT=<dir> -DINPUT="a;b" \
#         [-DPMU_H=benchpmu.h] [-DPMU_C=benchpmu.c] [-DAOT_LISP="..."] \
#         [-DCBCAOT=...] [-DCBCAOT_EXE=...] [-DCSV=<csv-file>] [-DCOMMIT=<sha>] -P cpubench.cmake
cmake_minimum_required(VERSION 3.28)
if(CTIL_OPTS)
    list(APPEND CTIL ${CTIL_OPTS})
endif()
include(${CMAKE_CURRENT_LIST_DIR}/../caches.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../prefix.cmake)
file(MAKE_DIRECTORY ${OUT})

execute_process(
    COMMAND ${CTIL} --emit ${OUT}/cpubench.c ${ctil_cache_args} ${ctil_prefix} ${INPUT}
    ERROR_VARIABLE err
    RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "cpubench: ctil --emit failed (${rc}): ${err}")
endif()

set(extra_flags)
set(extra_src)
if(PMU_H)
    if(MSVC)
        list(APPEND extra_flags /FI${PMU_H})
    else()
        list(APPEND extra_flags -include ${PMU_H})
    endif()
endif()
if(PMU_C)
    list(APPEND extra_src ${PMU_C})
endif()

xspe_cc_build(${OUT}/cpubench${host_exe}
    FLAGS -std=c99 -ffp-contract=off -O2 -Wall -Wextra -Werror -Wno-unused-variable -Wno-unused-label
        -Wno-unused-parameter -Wno-unused-function -Wno-unused-but-set-variable
        ${cc_prefix} ${host_inc} ${extra_flags}
    SOURCES ${OUT}/cpubench.c ${extra_src} ${host_src}
    LINK ${host_libs})

execute_process(
    COMMAND ${OUT}/cpubench${host_exe}
    OUTPUT_VARIABLE out
    ERROR_VARIABLE err
    RESULT_VARIABLE rc)
message("${out}")
if(NOT rc EQUAL 0 OR out MATCHES "DIFFER")
    message(FATAL_ERROR "cpubench failed (${rc}): ${err}")
endif()

# Optional CBC AOT warm steady-state benchmark via cbcaot --march=native --exec
set(aot_out "")
if(AOT_LISP AND CBCAOT AND EXISTS "${CBCAOT}" AND CBCAOT_EXE AND EXISTS "${CBCAOT_EXE}")
    # Forward verified 64-bit state checksums ("AOT_EXPECT,<name>,<hex16>") from JIT run into AOT generator
    set(aot_expect_args)
    string(REPLACE "\n" ";" jit_lines "${out}")
    foreach(jl ${jit_lines})
        if(jl MATCHES "^AOT_EXPECT,([^,]+),([0-9A-Fa-f]+)$")
            list(APPEND aot_expect_args --set "AOT_EXPECT_${CMAKE_MATCH_1}=${CMAKE_MATCH_2}")
        endif()
    endforeach()
    execute_process(
        COMMAND ${CTIL} --set "AOT_OUT=${OUT}" ${aot_expect_args} --eval ${ctil_cache_args} ${AOT_LISP}
        OUTPUT_VARIABLE aot_gen_out
        ERROR_VARIABLE aot_gen_err
        RESULT_VARIABLE aot_gen_rc)
    if(NOT aot_gen_rc EQUAL 0)
        message(FATAL_ERROR "cpubench: CBC AOT image generation failed (${aot_gen_rc}): ${aot_gen_err}")
    endif()
    # Parse guest instruction counts emitted by cpubenchcbcaot.lisp ("AOT_META,<name>,<insns>")
    string(REPLACE "\n" ";" meta_lines "${aot_gen_out}")
    foreach(ml ${meta_lines})
        if(ml MATCHES "^AOT_META,([^,]+),([0-9]+)$")
            set(aot_insns_${CMAKE_MATCH_1} "${CMAKE_MATCH_2}")
        endif()
    endforeach()
    file(GLOB aot_imgs "${OUT}/aot_*.cbc")
    list(SORT aot_imgs)
    find_program(PERF perf)
    find_program(PYTHON3 python3)
    foreach(img ${aot_imgs})
        get_filename_component(wstem "${img}" NAME_WE)
        string(REGEX REPLACE "^aot_" "" wname "${wstem}")
        set(aot_bin "${OUT}/${wstem}${host_exe}")
        execute_process(
            COMMAND ${CBCAOT} --march=native --runtime "${CBCAOT_EXE}" --exec "${aot_bin}" "${img}"
            ERROR_VARIABLE aot_err
            RESULT_VARIABLE aot_rc
            TIMEOUT 120)
        if(NOT aot_rc EQUAL 0)
            message(FATAL_ERROR "cpubench: cbcaot --exec failed for ${wname} (${aot_rc}): ${aot_err}")
        endif()
        if(NOT WIN32)
            file(CHMOD "${aot_bin}" PERMISSIONS OWNER_READ OWNER_WRITE OWNER_EXECUTE)
        endif()
        set(g_insns "${aot_insns_${wname}}")
        if(NOT g_insns)
            set(g_insns 1)
        endif()
        set(ns_i "n/a")
        set(m_s "n/a")
        set(hi_g "n/a")
        set(hc_g "n/a")
        if(PYTHON3)
            set(perf_cmd "")
            if(PERF)
                set(perf_cmd "${PERF}")
            endif()
            execute_process(
                COMMAND ${PYTHON3} -c
                    "import subprocess, time, sys, re
binp, perfp, perfout, gi = sys.argv[1], sys.argv[2], sys.argv[3], int(sys.argv[4])
t0 = time.monotonic_ns()
r = subprocess.run([binp], capture_output=True, text=True)
dt = max(1, time.monotonic_ns() - t0)
if r.returncode != 0:
    sys.stderr.write(r.stderr); sys.exit(r.returncode)
ins = cyc = 0
if perfp:
    r2 = subprocess.run([perfp, 'stat', '-x,', '-e', 'instructions:u,cycles:u', '-o', perfout, binp], capture_output=True, text=True)
    if r2.returncode == 0:
        for ln in open(perfout):
            m = re.match(r'^([0-9]+),.*,(instructions|cycles)', ln)
            if m:
                if 'instruction' in m.group(2): ins = int(m.group(1))
                else: cyc = int(m.group(1))
ns_i = f'{dt / gi:.2f}'
m_s = f'{(gi * 1000.0) / dt:.2f}'
hi_g = f'{ins / gi:.2f}' if ins > 0 else 'n/a'
hc_g = f'{cyc / gi:.2f}' if cyc > 0 else 'n/a'
print(f'{ns_i},{m_s},{hi_g},{hc_g}')"
                    "${aot_bin}" "${perf_cmd}" "${OUT}/${wstem}.perf" "${g_insns}"
                OUTPUT_VARIABLE py_o
                OUTPUT_STRIP_TRAILING_WHITESPACE
                ERROR_VARIABLE run_e
                RESULT_VARIABLE run_rc
                TIMEOUT 120)
            if(NOT run_rc EQUAL 0)
                message(FATAL_ERROR "cpubench: CBC AOT ${wname} exited with ${run_rc}: ${run_e}")
            endif()
            if(py_o MATCHES "^([^,]+),([^,]+),([^,]+),([^,]+)$")
                set(ns_i "${CMAKE_MATCH_1}")
                set(m_s "${CMAKE_MATCH_2}")
                set(hi_g "${CMAKE_MATCH_3}")
                set(hc_g "${CMAKE_MATCH_4}")
            endif()
        else()
            execute_process(COMMAND "${aot_bin}" ERROR_VARIABLE run_e RESULT_VARIABLE run_rc TIMEOUT 120)
            if(NOT run_rc EQUAL 0)
                message(FATAL_ERROR "cpubench: CBC AOT ${wname} exited with ${run_rc}: ${run_e}")
            endif()
        endif()
        string(APPEND aot_out "aot_warm ${wname}: ${ns_i} ns/i (${m_s} M/s), host_i/g ${hi_g}, host_c/g ${hc_g} same\n")
        string(APPEND aot_out "CSV,cbc,aot_warm,${wname},${g_insns},n/a,n/a,n/a,${ns_i},${m_s},${hi_g},${hc_g},same\n")
    endforeach()
    if(aot_out)
        message("${aot_out}")
    endif()
endif()

# Append one-line-per-workload CSV rows with commit SHA & UTC timestamp when -DCSV=<path> is passed
if(CSV)
    if(NOT COMMIT)
        find_program(GIT git)
        if(GIT)
            execute_process(
                COMMAND ${GIT} -C "${CMAKE_CURRENT_LIST_DIR}" rev-parse --short=12 HEAD
                OUTPUT_VARIABLE COMMIT
                OUTPUT_STRIP_TRAILING_WHITESPACE
                ERROR_QUIET)
        endif()
        if(NOT COMMIT)
            set(COMMIT "unknown")
        endif()
    endif()
    string(TIMESTAMP ts "%Y-%m-%dT%H:%M:%SZ" UTC)
    if(NOT EXISTS "${CSV}")
        file(WRITE "${CSV}"
            "commit,timestamp,guest,mode,workload,guest_insns,compile_us_per_blk,code_bytes_per_insn,emitted_host_i_per_guest,ns_per_insn,m_insns_per_s,host_insns_per_guest,host_cycles_per_guest,parity\n")
    endif()
    set(combined "${out}\n${aot_out}")
    string(REPLACE "\n" ";" lines "${combined}")
    foreach(ln ${lines})
        if(ln MATCHES "^CSV,(.+)$")
            file(APPEND "${CSV}" "${COMMIT},${ts},${CMAKE_MATCH_1}\n")
        endif()
    endforeach()
endif()
