# SPDX-License-Identifier: GPL-3.0-or-later
# Andes NDS32 / AndeStar V3 (src/isa/nds32): encoding coverage and decoder
# round-trip (nds32_enc), integer/Perf/String/Sat/memory/16-bit/system
# semantics (nds32_sem), SP/DP FPU semantics (nds32_fpu), mixed 16/32-bit
# program evaluated and lowered to C99 (nds32_prog, lower_nds32), cost model
# (nds32_cost), V3M microcontroller model (nds32_v3m), the DSP extension
# (nds32_dsp, model d15) and the audio extension's refusals (nds32_audio, model
# v3a), interruptions and system registers (nds32_sys). Checking
# gen/opcodes.lisp against tools/isagen/nds32.lisp is nds32_regen (-DXSPE_REGEN=ON).
set(nds_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(nds32_enc ${XSPE_CORE} ${XSPE_NDS32} ${nds_t}/enc.lisp)
xspe_eval_test(nds32_sem ${XSPE_CORE} ${XSPE_NDS32} ${nds_t}/sem.lisp)
xspe_eval_test(nds32_fpu ${XSPE_CORE} ${XSPE_NDS32} ${nds_t}/fpu.lisp)
xspe_eval_test(nds32_sys ${XSPE_CORE} ${XSPE_NDS32} ${nds_t}/sys.lisp)
xspe_eval_test(nds32_prog ${XSPE_CORE} ${XSPE_NDS32} ${nds_t}/prog.lisp ${nds_t}/run.lisp)
xspe_lower_test(nds32 ${XSPE_CORE} ${XSPE_NDS32} ${nds_t}/prog.lisp)
xspe_eval_test(nds32_cost ${XSPE_CORE} ${XSPE_NDS32} ${nds_t}/cost.lisp)

xspe_nds32_files(v3m_files v3m)
xspe_eval_test(nds32_v3m ${XSPE_CORE} ${v3m_files} ${nds_t}/modelv3m.lisp)

xspe_nds32_files(d15_files d15)
xspe_eval_test(nds32_dsp ${XSPE_CORE} ${d15_files} ${nds_t}/dsp.lisp)

xspe_nds32_files(v3a_files v3a)
xspe_eval_test(nds32_audio ${XSPE_CORE} ${v3a_files} ${nds_t}/audio.lisp)
