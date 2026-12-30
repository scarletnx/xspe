# SPDX-License-Identifier: GPL-3.0-or-later
# Verify cmake/waitc.lisp + cmake/a64wfxt.lisp step-insn-c generation and PR 2B runtime wait-spin contracts.
# cmake -DCTIL=... -DCTIL_OPTS=@... -DRUN_CACHE=... -DSRC=... -DXSPE_CORE=... -DXSPE_X86=... -DXSPE_A64=... -P waitc.cmake
cmake_minimum_required(VERSION 3.28)
include(${CMAKE_CURRENT_LIST_DIR}/../caches.cmake)

# 1. x86 waitgen.h emission via cmake/waitc.lisp across every wait-feature subset
execute_process(
    COMMAND "${CTIL}" "${CTIL_OPTS}" --eval ${ctil_cache_args}
        ${XSPE_CORE} ${XSPE_X86} "${SRC}/src/core/step.lisp" "${SRC}/src/core/stepplan.lisp" "${SRC}/cmake/waitc.lisp"
    RESULT_VARIABLE rc OUTPUT_VARIABLE x86_h ERROR_VARIABLE x86_err)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "waitc.lisp (x86) failed (${rc}):\n${x86_err}")
endif()
foreach(tok
        "#ifndef CTIL_WAITGEN_H"
        "#define CTIL_WAITGEN_H 1"
        "CTIL_WAIT_STEP_ASM"
        "CTIL_N(host_step_pause)(void)"
        "CTIL_N(host_step_monitorx)(uint64_t addr, uint64_t ext, uint64_t hints)"
        "CTIL_N(host_step_mwaitx)(uint64_t hints, uint64_t timeout, uint64_t ext)"
        "CTIL_N(host_step_tpause)(uint64_t ctrl, uint64_t hi, uint64_t lo)")
    string(FIND "${x86_h}" "${tok}" pos)
    if(pos EQUAL -1)
        message(FATAL_ERROR "waitc.lisp (x86) missing '${tok}':\n${x86_h}")
    endif()
endforeach()

set(waitc_out "${OUT}")
if(NOT waitc_out)
    set(waitc_out "${CMAKE_CURRENT_BINARY_DIR}/waitc_tmp")
endif()
file(MAKE_DIRECTORY "${waitc_out}")

foreach(pair
        "none;()"
        "waitpkg;(:sse :sse2 :waitpkg)"
        "mwaitx;(:sse :sse2 :mwaitx)"
        "both;(:sse :sse2 :mwaitx :waitpkg)")
    list(GET pair 0 x86_case)
    list(GET pair 1 x86_feats)
    set(host_ov "${waitc_out}/x86_${x86_case}.lisp")
    file(WRITE "${host_ov}"
        "(in-package :isa.x86)\n"
        "(defmodel host :family x86 :isa x86 :role :host :vendor \"any\" :cpu-family 0 :cpu-model 0 :march \"\" "
        ":source \"${x86_case}\" :features ${x86_feats})\n")
    execute_process(
        COMMAND "${CTIL}" "${CTIL_OPTS}" --eval ${ctil_cache_args}
            ${XSPE_CORE} ${XSPE_X86} "${host_ov}" "${SRC}/src/isa/x86/misc.lisp"
            "${SRC}/src/core/step.lisp" "${SRC}/src/core/stepplan.lisp" "${SRC}/cmake/waitc.lisp"
        RESULT_VARIABLE rc OUTPUT_VARIABLE sub_h ERROR_VARIABLE sub_err)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "waitc.lisp (x86 ${x86_case}) failed (${rc}):\n${sub_err}")
    endif()
    if(NOT sub_h STREQUAL x86_h)
        message(FATAL_ERROR "waitc.lisp (x86 ${x86_case}) output differs from full x86_h:\n${sub_h}")
    endif()
endforeach()

# 2. A64 waitgen.h emission: baseline (no :wfxt) and :wfxt via cmake/a64wfxt.lisp + reloaded sys.lisp
execute_process(
    COMMAND "${CTIL}" "${CTIL_OPTS}" --eval ${ctil_cache_args}
        ${XSPE_CORE} ${XSPE_A64} "${SRC}/src/core/step.lisp" "${SRC}/src/core/stepplan.lisp" "${SRC}/cmake/waitc.lisp"
    RESULT_VARIABLE rc OUTPUT_VARIABLE a64_base_h ERROR_VARIABLE a64_base_err)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "waitc.lisp (a64 baseline) failed (${rc}):\n${a64_base_err}")
endif()
foreach(tok
        "#ifndef CTIL_WAITGEN_H"
        "#define CTIL_WAITGEN_H 1"
        "#define CTIL_WAITGEN_HAS_WFET 0"
        "CTIL_STEP_WORD"
        "CTIL_N(host_step_yield)(void)"
        "CTIL_N(host_step_wfe)(void)")
    string(FIND "${a64_base_h}" "${tok}" pos)
    if(pos EQUAL -1)
        message(FATAL_ERROR "waitc.lisp (a64 baseline) missing '${tok}':\n${a64_base_h}")
    endif()
endforeach()
string(FIND "${a64_base_h}" "host_step_wfet" wfet_base_pos)
if(NOT wfet_base_pos EQUAL -1)
    message(FATAL_ERROR "waitc.lisp (a64 baseline) unexpectedly emitted host_step_wfet:\n${a64_base_h}")
endif()

execute_process(
    COMMAND "${CTIL}" "${CTIL_OPTS}" --eval ${ctil_cache_args}
        ${XSPE_CORE} ${XSPE_A64} "${SRC}/cmake/a64wfxt.lisp"
        "${SRC}/src/isa/arm/a64/sys.lisp" "${SRC}/src/core/step.lisp" "${SRC}/src/core/stepplan.lisp" "${SRC}/cmake/waitc.lisp"
    RESULT_VARIABLE rc OUTPUT_VARIABLE a64_h ERROR_VARIABLE a64_err)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "waitc.lisp (a64) failed (${rc}):\n${a64_err}")
endif()
foreach(tok
        "#ifndef CTIL_WAITGEN_H"
        "#define CTIL_WAITGEN_H 1"
        "#define CTIL_WAITGEN_HAS_WFET 1"
        "CTIL_STEP_WORD"
        "CTIL_N(host_step_yield)(void)"
        "CTIL_N(host_step_wfe)(void)"
        "CTIL_N(host_step_wfet)(uint64_t rd)"
        "0xD5031000 | (.Lstep_%0 << 0)")
    string(FIND "${a64_h}" "${tok}" pos)
    if(pos EQUAL -1)
        message(FATAL_ERROR "waitc.lisp (a64) missing '${tok}':\n${a64_h}")
    endif()
endforeach()

# 2a. the A64 header is C: the strings of CTIL_STEP_WORD stand alone, and a Clang, which knows arm64 on any machine,
# reads it
foreach(h a64_base_h a64_h)
    string(FIND "${${h}}" "#define CTIL_STEP_WORD(w) \\\n\".ifndef .Lstep_v31\\n.irp n," pos)
    if(pos EQUAL -1)
        message(FATAL_ERROR "waitc.lisp (${h}): CTIL_STEP_WORD does not start with its string:\n${${h}}")
    endif()
endforeach()
if(CC AND CC_ID STREQUAL "Clang")
    file(MAKE_DIRECTORY "${waitc_out}/a64")
    file(WRITE "${waitc_out}/a64/waitgen.h" "${a64_h}")
    file(WRITE "${waitc_out}/a64/words.c" "#include <stdint.h>\n#define CTIL_N(x) x\n#define CTIL_INLINE static inline\n"
        "#include \"waitgen.h\"\nvoid words(uint64_t t);\n"
        "void words(uint64_t t) { host_step_yield(); host_step_wfe(); host_step_wfet(t); }\n")
    list(GET CC 0 a64_cc)  # without this machine's -march
    execute_process(COMMAND ${a64_cc} --target=aarch64-linux-gnu -ffreestanding -std=c99 -Wall -Wextra -Werror
            -fsyntax-only "${waitc_out}/a64/words.c"
        RESULT_VARIABLE rc ERROR_VARIABLE a64_cc_err)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "waitgen.h (a64) does not compile (${rc}):\n${a64_cc_err}")
    endif()
endif()

# 2b. Compile and run waitspin_rt.c against generated waitgen.h (CTIL_STEP_ASM default and 0)
if(UNIX AND NOT CROSS AND CC AND NOT CC_ID STREQUAL "XCC")
    set(rt_hdr "")
    if(HOST_PROC MATCHES "^(x86_64|amd64|AMD64)$")
        set(rt_hdr "${x86_h}")
    elseif(HOST_PROC MATCHES "^(aarch64|arm64|ARM64)$")
        set(rt_hdr "${a64_h}")
    endif()
    if(rt_hdr)
        set(inc_dir "${waitc_out}/inc")
        file(MAKE_DIRECTORY "${inc_dir}")
        file(WRITE "${inc_dir}/waitgen.h" "${rt_hdr}")
        foreach(asm_flag "" "-DCTIL_STEP_ASM=0")
            set(tag "asm1")
            if(asm_flag)
                set(tag "asm0")
            endif()
            set(exe "${waitc_out}/waitspin_rt_${tag}")
            xspe_cc_build("${exe}"
                FLAGS -std=c99 -O2 -Wall -Wextra -Werror ${asm_flag}
                    "-I${inc_dir}" "-I${SRC}/tools/ctil/resolute/unix" "-I${SRC}/tools/ctil/resolute/common"
                SOURCES "${SRC}/tests/core/waitspin_rt.c"
                LINK -pthread)
            execute_process(COMMAND "${exe}" RESULT_VARIABLE rc OUTPUT_VARIABLE rt_out ERROR_VARIABLE rt_err)
            if(NOT rc EQUAL 0)
                message(FATAL_ERROR "waitspin_rt with waitgen.h (${tag}) failed (${rc}):\n${rt_out}\n${rt_err}")
            endif()
        endforeach()
    endif()
endif()

# 3. Source invariants: zero (*) VLAs, A64 CNTFRQ_EL0 separation, LDAXR-before-WFE/WFET, no hardcoded prime forcing
foreach(rel tools/ctil/resolute/unix/waitspin.h cmake/hostcpu.c cmake/hostcpu-a64.h)
    file(READ "${SRC}/${rel}" txt)
    if(txt MATCHES "\\(\\*\\)|\\[\\*\\]")
        message(FATAL_ERROR "${rel}: forbidden (*) / [*] VLA syntax found")
    endif()
endforeach()

file(READ "${SRC}/tools/ctil/resolute/unix/waitspin.h" ws_txt)
foreach(req "cntfrq_el0" "cntvct_el0" "wait_a64_ldaxr32" "host_step_wfet" "host_step_wfe"
            "host_step_tpause" "host_step_mwaitx" "host_step_pause" "waitgen.h")
    string(FIND "${ws_txt}" "${req}" pos)
    if(pos EQUAL -1)
        message(FATAL_ERROR "waitspin.h missing '${req}'")
    endif()
endforeach()
string(FIND "${ws_txt}" "wait_word_a64_loop(" loop_pos)
if(loop_pos EQUAL -1)
    message(FATAL_ERROR "waitspin.h missing wait_word_a64_loop(")
endif()
string(SUBSTRING "${ws_txt}" ${loop_pos} -1 loop_txt)
string(FIND "${loop_txt}" "wait_a64_ldaxr32" ldaxr_pos)
string(FIND "${loop_txt}" "CTIL_N(host_step_wfet)(dl)" wfet_pos)
if(ldaxr_pos EQUAL -1 OR wfet_pos EQUAL -1 OR ldaxr_pos GREATER wfet_pos)
    message(FATAL_ERROR "waitspin.h: wait_a64_ldaxr32 must arm monitor before host_step_wfet in wait_word_a64_loop")
endif()
string(SUBSTRING "${loop_txt}" ${wfet_pos} -1 after_wfet_txt)
string(FIND "${after_wfet_txt}" "wait_a64_ldaxr32" ldaxr_wfe_pos)
string(FIND "${after_wfet_txt}" "CTIL_N(host_step_wfe)()" wfe_pos)
if(ldaxr_wfe_pos EQUAL -1 OR wfe_pos EQUAL -1 OR ldaxr_wfe_pos GREATER wfe_pos)
    message(FATAL_ERROR "waitspin.h: wait_a64_ldaxr32 must arm monitor before host_step_wfe in wait_word_a64_loop")
endif()

foreach(rel cmake/buildmodel.cmake cmake/hostcpu.cmake)
    file(READ "${SRC}/${rel}" cm_txt)
    if(cm_txt MATCHES "set\\(XSPE_HOST_COST_CPU a64-oryon-prime\\)|set\\(xspe_ccost a64-oryon-prime\\)")
        message(FATAL_ERROR "${rel}: must not unconditionally force a64-oryon-prime")
    endif()
endforeach()
