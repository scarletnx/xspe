# SPDX-License-Identifier: GPL-3.0-or-later
# Xtensa (src/isa/xtensa), in the build's configuration (XSPE_XTENSA_MODEL)
# and in the two others (kc705be: big-endian; lx106: no windows, no loops):
# the semantics on values worked from the manual [XTISA], the encodings
# against llvm-mc [LLVMMC-XT] (encref.lisp, written by encref.py), a program
# evaluated and lowered to C (its registers were checked on qemu-xtensa
# and qemu-xtensaeb [QEMUXT-RUN], src/isa/xtensa/README.md).
set(xt_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(xtensa_sem ${XSPE_CORE} ${XSPE_XTENSA} ${xt_t}/run.lisp ${xt_t}/sem.lisp)
xspe_eval_test(xtensa_opts ${XSPE_CORE} ${XSPE_XTENSA} ${xt_t}/opts.lisp)
xspe_eval_test(xtensa_dfp ${XSPE_CORE} ${XSPE_XTENSA} ${xt_t}/run.lisp ${xt_t}/dfp.lisp)
xspe_eval_test(xtensa_enc ${XSPE_CORE} ${XSPE_XTENSA} ${xt_t}/run.lisp ${xt_t}/encref.lisp ${xt_t}/enc.lisp)
xspe_eval_test(xtensa_prog ${XSPE_CORE} ${XSPE_XTENSA} ${xt_t}/prog.lisp ${xt_t}/main.lisp)
xspe_lower_test(xtensa ${XSPE_CORE} ${XSPE_XTENSA} ${xt_t}/prog.lisp)
if(XSPE_XTENSA_MODEL STREQUAL "de233")
    xspe_eval_test(xtensa_dfpprog ${XSPE_CORE} ${XSPE_XTENSA} ${xt_t}/dfpprog.lisp ${xt_t}/main.lisp)
    xspe_lower_test(xtensa_dfp ${XSPE_CORE} ${XSPE_XTENSA} ${xt_t}/dfpprog.lisp)
endif()
# the other configurations, each its own description
foreach(m kc705be lx106)
    if(NOT m STREQUAL XSPE_XTENSA_MODEL)
        xspe_xtensa_files(xt_files ${m})
        xspe_eval_test(xtensa_sem_${m} ${XSPE_CORE} ${xt_files} ${xt_t}/run.lisp ${xt_t}/sem.lisp)
        xspe_eval_test(xtensa_dfp_${m} ${XSPE_CORE} ${xt_files} ${xt_t}/run.lisp ${xt_t}/dfp.lisp)
        xspe_eval_test(xtensa_enc_${m} ${XSPE_CORE} ${xt_files} ${xt_t}/run.lisp ${xt_t}/encref.lisp ${xt_t}/enc.lisp)
        xspe_eval_test(xtensa_prog_${m} ${XSPE_CORE} ${xt_files} ${xt_t}/prog.lisp ${xt_t}/main.lisp)
        xspe_lower_test(xtensa_${m} ${XSPE_CORE} ${xt_files} ${xt_t}/prog.lisp)
    endif()
endforeach()
