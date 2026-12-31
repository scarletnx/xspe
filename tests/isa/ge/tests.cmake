# SPDX-License-Identifier: GPL-3.0-or-later
# The PSP Graphics Engine (src/isa/ge):
#   ge_isa   exhaustive decode/encode/field/listing roundtrip over all 223 DEFINSN
#            commands, unassigned opcodes, pspsdk constant checks, and DEFINSN vs
#            executor agreement.
#   ge_exec  command execution, bitfield extraction (ge-field / ge-get / ge-word),
#            address resolution, float24, matrix upload wrap/clamp, and control flow,
#            both evaluated and lowered to C99.
set(ge_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(ge_isa ${XSPE_CORE} ${XSPE_GE} ${ge_t}/isa.lisp)
xspe_eval_test(ge_exec ${XSPE_CORE} ${XSPE_GE} ${ge_t}/exec.lisp ${ge_t}/run.lisp)
xspe_lower_test(ge_exec ${XSPE_CORE} ${XSPE_GE} ${ge_t}/exec.lisp)
