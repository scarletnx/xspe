# SPDX-License-Identifier: GPL-3.0-or-later
# Verify cmake/waitc.lisp + cmake/a64wfxt.lisp step-insn-c generation and PR 2B runtime wait-spin contracts.
# cmake -DCTIL=... -DCTIL_OPTS=@... -DRUN_CACHE=... -DSRC=... -DXSPE_CORE=... -DXSPE_X86=... -DXSPE_A64=... -P waitc.cmake
cmake_minimum_required(VERSION 3.28)
include(${CMAKE_CURRENT_LIST_DIR}/../caches.cmake)

# 1. x86 waitgen.h emission via cmake/waitc.lisp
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

# 2. A64 waitgen.h emission via cmake/a64wfxt.lisp + reloaded sys.lisp + cmake/waitc.lisp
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
