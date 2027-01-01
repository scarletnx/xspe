# SPDX-License-Identifier: GPL-3.0-or-later
# The RSX: command buffers through the FIFO, the methods' effects on the
# abstract graphics state, and their Vulkan plans (ctil --eval, golden output).
set(rsx_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(rsx_fifo ${XSPE_CORE} ${XSPE_RSX} ${rsx_t}/util.lisp ${rsx_t}/fifo.lisp)
# every (mreg NAME ...) in RSX method files must resolve at eager macroexpansion time (#3542)
add_test(NAME rsx_mreg_order
    COMMAND ${Python3_EXECUTABLE} ${rsx_t}/mreg_order.py ${PROJECT_SOURCE_DIR}/src/isa/rsx)
# the words that the front end has read by the time a processor sees what a command did
xspe_eval_test(rsx_ahead ${XSPE_CORE} ${XSPE_RSX} ${rsx_t}/util.lisp ${rsx_t}/ahead.lisp)
# the viewport's Z range: the host depth range the presenter reads (scale, offset, reflection)
xspe_eval_test(rsx_viewportz ${XSPE_CORE} ${XSPE_RSX} ${rsx_t}/util.lisp ${rsx_t}/viewportz.lisp)
# the tile regions: where a picture's bytes lie in main memory, and the transfers into and out of one
xspe_eval_test(rsx_tile ${XSPE_CORE} ${XSPE_RSX} ${rsx_t}/util.lisp ${rsx_t}/tile.lisp)
# what the SPUs read and wrote in the memory of the surfaces
xspe_eval_test(rsx_shared ${XSPE_CORE} ${XSPE_RSX} ${rsx_t}/util.lisp ${rsx_t}/shared.lisp)
# and while the RSX's thread takes what an SPU's notes, on two host threads
xspe_lower_test(rsx_sharedconc NO_ECL WORD_WAIT ${XSPE_CORE} ${PROJECT_SOURCE_DIR}/tests/sched/hostmode.lisp ${XSPE_LIB}
    ${PROJECT_SOURCE_DIR}/src/core/sched/package.lisp
    ${PROJECT_SOURCE_DIR}/src/core/sched/hosts.lisp
    ${PROJECT_SOURCE_DIR}/src/core/sched/table.lisp
    ${PROJECT_SOURCE_DIR}/src/core/sched/hooks.lisp
    ${PROJECT_SOURCE_DIR}/src/core/sched/conc.lisp
    ${PROJECT_SOURCE_DIR}/src/core/sched/wait.lisp
    ${PROJECT_SOURCE_DIR}/src/core/sched/run.lisp
    ${PROJECT_SOURCE_DIR}/src/core/sched/host.lisp
    ${XSPE_CORE_DEVREG} ${XSPE_CORE_UNIT} ${XSPE_CORE_UNIT_WINDOWS} ${XSPE_RSX}
    ${rsx_t}/sharedconc.lisp)
# what makes the frames, with no presenter: copies, blits, draws, clears, the CPU's frames
xspe_eval_test(rsx_frames ${XSPE_CORE} ${XSPE_RSX} ${rsx_t}/util.lisp ${rsx_t}/frames.lisp)
# immediate vertex data: the SET_VERTEX_DATA*_M methods' current values and the vertices they make
xspe_eval_test(rsx_immediate ${XSPE_CORE} ${XSPE_RSX} ${rsx_t}/util.lisp ${rsx_t}/immediate.lisp)
# a flip done when the machine's display takes it: at once, or later (RSX-FLIP-LATCH, RSX-FLIP-DONE)
xspe_eval_test(rsx_latch ${XSPE_CORE} ${XSPE_RSX} ${rsx_t}/util.lisp ${rsx_t}/latch.lisp)
# occlusion queries: GET_REPORT's report, local and in main memory
xspe_eval_test(rsx_report ${XSPE_CORE} ${XSPE_RSX} ${rsx_t}/util.lisp ${rsx_t}/report.lisp)
# RSX -> Vulkan: the method table, format tables against the registry, plans
xspe_eval_test(rsx_plan ${XSPE_CORE} ${XSPE_RSX} ${XSPE_VK_PINNED} ${rsx_t}/util.lisp ${rsx_t}/plan.lisp)
# the plans the spec's limits leave out (BC, D24S8), with a device's support forced in
xspe_eval_test(rsx_plan_forced ${XSPE_CORE} ${XSPE_RSX} ${XSPE_VK_PINNED} ${PROJECT_SOURCE_DIR}/tests/vk/forced-bc-d24s8.lisp
    ${rsx_t}/util.lisp ${rsx_t}/planforced.lisp)
# every format plan against the format primitives' meaning (tests/isa/vk/fmtdiff.lisp)
xspe_eval_test(rsx_fmtdiff ${XSPE_CORE} ${XSPE_RSX} ${XSPE_VK_PINNED} ${PROJECT_SOURCE_DIR}/tests/vk/forced-bc-d24s8.lisp
    ${PROJECT_SOURCE_DIR}/tests/isa/vk/fmtdiff.lisp)
# the vertex and fragment programs: decoders, listings of one game's programs, the interpreters
xspe_eval_test(rsx_vp ${XSPE_CORE} ${XSPE_RSX} ${rsx_t}/gameprogs.lisp ${rsx_t}/vp.lisp)
xspe_eval_test(rsx_fp ${XSPE_CORE} ${XSPE_RSX} ${rsx_t}/gameprogs.lisp ${rsx_t}/fp.lisp)
# bidirectional RSX guest/host ISA: enums, memory spaces, FIFO round-trip, runtime emit -> guest run, VP/FP words, passplan
xspe_eval_test(rsx_bidir ${XSPE_CORE} ${XSPE_RSX} ${rsx_t}/util.lisp ${rsx_t}/bidir.lisp)
# declarative RSX & Cell heterogeneous cost models: PPU/SPU/RSX composition, contention, and workload placement
xspe_eval_test(rsx_cost ${XSPE_CORE} ${PROJECT_SOURCE_DIR}/src/core/contend.lisp ${XSPE_PPC} ${XSPE_SPU} ${XSPE_RSX} ${rsx_t}/cost.lisp)
# live RSX FIFO -> core:stream-exec / core:streamplan bridge: semaphore elision, coalescing, bubble hoisting, CPU/GPU multiplexing
xspe_eval_test(rsx_stream ${XSPE_CORE} ${XSPE_RSX} ${rsx_t}/util.lisp ${rsx_t}/stream.lisp)
# RSX texture mip-level clamping for square/non-square DXT and 3D textures
xspe_eval_test(rsx_texmips ${XSPE_CORE} ${XSPE_RSX} ${rsx_t}/util.lisp ${rsx_t}/texmips.lisp)
# RSX texture modifier masking (float/depth/16-bit) and bit-width / signed-remap lanes
xspe_eval_test(rsx_texmod ${XSPE_CORE} ${XSPE_RSX} ${rsx_t}/util.lisp ${rsx_t}/texmod.lisp)
# RSX unknown enabled texture format tracking/logging and vertex texture format recording
xspe_eval_test(rsx_texunk ${XSPE_CORE} ${XSPE_RSX} ${rsx_t}/util.lisp ${rsx_t}/texunk.lisp)
# declarative RSX method effects (state, memory, caches, queue) and derived draw/invalidation/initial-state order
xspe_eval_test(rsx_effects ${XSPE_CORE} ${XSPE_RSX} ${rsx_t}/util.lisp ${rsx_t}/effects.lisp)
