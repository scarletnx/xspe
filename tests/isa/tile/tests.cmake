# SPDX-License-Identifier: GPL-3.0-or-later
# Tilera TILE-Gx / TILEPro VLIW (src/isa/tile): all 313 TILE-Gx instructions
# (549 pipe encodings) and all 208 TILEPro instructions (403 pipe encodings)
# verified round-trip with 100% coverage, parallel X-mode/Y-mode VLIW semantics,
# assembled bundle program evaluated and lowered to C, TILEPro 32-bit model test,
# and generic CPU cost model.
# gen/{tilegx,tilepro}.lisp against tools/isagen/tile.lisp are tile_tilegx_regen
# and tile_tilepro_regen (tools/isagen/sources.cmake).
set(tile_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(tile_enc ${XSPE_CORE} ${XSPE_TILE} ${tile_t}/enc.lisp)
xspe_eval_test(tile_sem ${XSPE_CORE} ${XSPE_TILE} ${tile_t}/sem.lisp)
xspe_eval_test(tile_prog ${XSPE_CORE} ${XSPE_TILE} ${tile_t}/prog.lisp ${tile_t}/run.lisp)
xspe_lower_test(tile ${XSPE_CORE} ${XSPE_TILE} ${tile_t}/prog.lisp)
xspe_eval_test(tile_cost ${XSPE_CORE} ${XSPE_TILE} ${tile_t}/cost.lisp)

xspe_tile_files(tilepro_files tilepro)
xspe_eval_test(tilepro_model ${XSPE_CORE} ${tilepro_files} ${tile_t}/tilepro.lisp)
