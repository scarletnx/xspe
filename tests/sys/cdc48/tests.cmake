# SPDX-License-Identifier: GPL-3.0-or-later
# The CDC 1604 and 3000 series multi-model machine (src/sys/cdc48), in a cdc48 build; goldens for all three models:
# - cdc{1604,3300,3600}_equip: the equipment, the channels and the protection, by the processor's own hooks;
# - cdc{1604,3300,3600}_program: the program with its options, files, ends and report, in the evaluator.
if(XSPE_MACHINE STREQUAL "cdc48")
    set(cdc48_t ${CMAKE_CURRENT_LIST_DIR})
    set(cdc48_lisp ${XSPE_CORE} ${XSPE_BUILD_LISP} ${XSPE_LIB} ${XSPE_CDC48} ${XSPE_SYS_CDC48})
    set(cdc48_prog_lisp ${XSPE_CORE} ${XSPE_BUILD_LISP} ${XSPE_LIB} ${XSPE_SPIRV} ${XSPE_VK} ${XSPE_PRESENT}
        ${XSPE_CDC48} ${XSPE_SYS_CDC48} ${XSPE_RUN} ${XSPE_MACHINE_MAIN} ${xspe_tests}/run/program.lisp)
    set(_idx 0)
    foreach(_m IN ITEMS cdc1604 cdc3300 cdc3600)
        string(REPLACE "cdc" "m" _rev "${_m}")
        set(_sel_e "${CMAKE_CURRENT_BINARY_DIR}/cdc48_sel_equip_${_m}.lisp")
        file(WRITE "${_sel_e}" "(in-package :sys.cdc48)\n(set-active-model cdc48hw ${_rev})\n")
        xspe_eval_test(${_m}_equip ${cdc48_lisp} ${_sel_e} ${cdc48_t}/equip.lisp)
        set(_sel_p "${CMAKE_CURRENT_BINARY_DIR}/cdc48_sel_prog_${_m}.lisp")
        file(WRITE "${_sel_p}"
            "(in-package :sys.cdc48.main)\n(setq *opt-model* ${_idx})\n(apply-options)\n")
        xspe_eval_test(${_m}_program ${cdc48_prog_lisp} ${_sel_p} ${cdc48_t}/program.lisp)
        math(EXPR _idx "${_idx} + 1")
    endforeach()
endif()
