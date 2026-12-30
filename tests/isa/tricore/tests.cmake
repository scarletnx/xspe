# SPDX-License-Identifier: GPL-3.0-or-later
# Infineon TriCore (TC1.3 through TC1.6.2, src/isa/tricore):
# encoding/decoding round-trips against gen/opcodes.lisp and gen/csfr.lisp,
# concrete semantics across all five CPU models, traps and contexts, QEMU's own TriCore cases and hand-worked
# ones (qcases.lisp, hcases.lisp), and a program evaluated and lowered to C99.
set(tricore_t ${CMAKE_CURRENT_LIST_DIR})
# all five models without a machine's bus: a board's build narrows XSPE_TRICORE_MODELS and sets XSPE_TRICORE_BUS
xspe_tricore_files(tricore_all_l "tc13;tc131;tc16;tc161;tc162")
xspe_eval_test(tricore_enc ${XSPE_CORE} ${tricore_all_l} ${tricore_t}/enc.lisp)
xspe_eval_test(tricore_sem ${XSPE_CORE} ${tricore_all_l} ${tricore_t}/sem.lisp)
xspe_eval_test(tricore_traps ${XSPE_CORE} ${tricore_all_l} ${tricore_t}/traps.lisp)
xspe_eval_test(tricore_abi ${XSPE_CORE} ${tricore_all_l} ${tricore_t}/abi.lisp)
set(tricore_cases ${tricore_t}/image.lisp ${tricore_t}/qcases.lisp ${tricore_t}/hcases.lisp)
xspe_eval_test(tricore_cases ${XSPE_CORE} ${tricore_all_l} ${tricore_cases} ${tricore_t}/cases.lisp)
# The same cases as ELF files, tricore_elf/NAME.elf in the build folder, for
#   qemu-system-tricore -M tricore_testboard -cpu tc37x -display none -kernel NAME.elf
# whose exit status is 0, or the number of the first case that fails (image.lisp): 3 for status.elf.
file(MAKE_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}/tricore_elf)
file(CONFIGURE OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/tricore_elf/write.lisp @ONLY CONTENT
"(in-package :isa.tricore)
(tc-write-elfs \"@CMAKE_CURRENT_BINARY_DIR@/tricore_elf\" (append *tc-qemu-groups* *tc-hand-groups* (list *tc-failing-group*)))
")
xspe_eval_test(tricore_elf ${XSPE_CORE} ${tricore_all_l} ${tricore_cases}
    ${CMAKE_CURRENT_BINARY_DIR}/tricore_elf/write.lisp)
xspe_eval_test(tricore_prog ${XSPE_CORE} ${tricore_all_l} ${tricore_t}/prog.lisp ${tricore_t}/main.lisp)
xspe_tricore_files(tricore_tc162_files "tc162")
xspe_lower_test(tricore_tc162 ${XSPE_CORE} ${tricore_tc162_files} ${tricore_t}/prog.lisp)
# gen/opcodes.lisp and gen/csfr.lisp against a fresh run of tools/isagen/tricore.lisp:
# tricore_opcodes_regen, tricore_csfr_regen (tools/isagen/sources.cmake)
