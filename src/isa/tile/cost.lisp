;;;; cost.lisp - Tilera TILE-Gx GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declarative cycle-cost model derived from historical GCC 11
;;;; gcc/config/tilegx/tilegx.c, tilegx.md and tilepro/tilepro.md (Tilera
;;;; removed in GCC 12 *(unverified)*): Tilera TILE-Gx 64-bit 3-wide in-order
;;;; VLIW (X0/X1 and Y0/Y1/Y2 pipes, 1-cycle dual-pipe ALU, 2-cycle L1 load,
;;;; 3-cycle pipelined 32x32->64 multiply, hardware CRC-32, packed 64-bit SIMD,
;;;; and multi-instruction FP assist sequences).
;;;; Registered via DEFARCHCOST so the build's *COST-CPU* is never modified.

(in-package :isa.tile)

(defarchcost tilegx-gcc :isa :tile :unit :cycle
  :doc "Tilera TILE-Gx 64-bit 3-wide VLIW cost model derived from historical GCC 11 tilegx.c/tilegx.md (*(unverified)*)"
  :props (:source "gcc/config/tilegx/tilegx.c, tilegx.md (GCC 11)"
          :issue-width 3
          :in-order t
          :vliw t
          :ports ("X0" "X1" "Y0" "Y1" "Y2"))
  :rows
  ((:alu (:x 1 0.5 1 "X0 X1 Y0 Y1" :gcc-md))
   (:shift (:x 1 0.5 1 "X0 X1 Y0 Y1" :gcc-md))
   (:mul (:x 3 1 1 "X0 Y0" :gcc-md))
   (:mulh (:x 3 1 1 "X0 Y0" :gcc-md))
   (:div32 (:x 28 24 20 "X0 X1" :gcc-rtx))
   (:div64 (:x 48 42 36 "X0 X1" :gcc-rtx))
   (:select (:x 1 0.5 1 "X0 X1 Y0 Y1" :gcc-md))
   (:setcc (:x 1 0.5 1 "X0 X1 Y0 Y1" :gcc-md))
   (:carry (:x 1 0.5 1 "X0 X1 Y0 Y1" :gcc-md))
   (:bitcnt (:x 1 1 1 "X0" :gcc-md))
   (:bitmanip (:x 1 1 1 "X0" :gcc-md))
   (:bitdeposit (:x 1 1 1 "X0" :gcc-md))
   (:branch (:x 2 1 1 "X1 Y1" :gcc-md))
   (:load (:x 2 1 1 "X1 Y2" :gcc-md))
   (:store (:x 1 1 1 "X1 Y2" :gcc-md))
   (:atomic (:x 8 6 1 "X1 Y2" :gcc-md))
   (:fence (:x 6 6 1 "X1" :gcc-md))
   (:pause (:x 1 1 1 "X0 X1" :gcc-est))
   (:timestamp (:x 2 1 1 "X1" :gcc-md))
   (:crc (:x 2 1 1 "X0" :gcc-md))
   (:libm (:x 36 28 24 "" :gcc-est))
   ;; TILE-Gx uses multi-instruction fsingle_*/fdouble_* assist sequences & soft-float div/sqrt
   (:fadd (:x 6 3 4 "X0 X1" :gcc-md))
   (:fmul (:x 7 3 4 "X0 X1" :gcc-md))
   (:fma (:x 12 6 8 "X0 X1" :gcc-est))
   (:fdiv32 (:x 32 28 24 "X0 X1" :gcc-rtx))
   (:fdiv64 (:x 54 48 40 "X0 X1" :gcc-rtx))
   (:fsqrt32 (:x 36 32 26 "X0 X1" :gcc-rtx))
   (:fsqrt64 (:x 60 54 44 "X0 X1" :gcc-rtx))
   (:frcp (:x 24 20 16 "X0 X1" :gcc-est))
   (:fround (:x 6 3 4 "X0 X1" :gcc-est))
   (:fminmax (:x 4 2 3 "X0 X1" :gcc-est))
   (:fcmp (:x 3 2 2 "X0 X1" :gcc-md))
   (:fcvt (:x 6 3 4 "X0 X1" :gcc-md))
   (:cvt-i2f (:x 6 3 4 "X0 X1" :gcc-md))
   (:cvt-f2i (:x 6 3 4 "X0 X1" :gcc-md))
   (:mov-f2i (:x 1 0.5 1 "X0 X1 Y0 Y1" :gcc-md))
   (:mov-i2f (:x 1 0.5 1 "X0 X1 Y0 Y1" :gcc-md))
   ;; Packed 64-bit SIMD (8x8 v1*, 4x16 v2*, 2x32 v4*)
   (:valu (:x 1 0.5 1 "X0 X1 Y0 Y1" :gcc-md))
   (:vcmp (:x 1 0.5 1 "X0 X1 Y0 Y1" :gcc-md))
   (:vshift (:x 1 0.5 1 "X0 X1 Y0 Y1" :gcc-md))
   (:vmul (:x 3 1 1 "X0 Y0" :gcc-md))
   (:vmul32 (:x 3 1 1 "X0 Y0" :gcc-md))
   (:vmul64 (:x 4 2 2 "X0 Y0" :gcc-est))
   (:vshuf (:x 1 0.5 1 "X0 X1 Y0 Y1" :gcc-md))
   (:vperm (:x 1 1 1 "X0" :gcc-md))
   (:vblend (:x 1 0.5 1 "X0 X1 Y0 Y1" :gcc-md))
   (:vselect (:x 1 0.5 1 "X0 X1 Y0 Y1" :gcc-md))
   (:vextract (:x 1 0.5 1 "X0 X1 Y0 Y1" :gcc-md))
   (:vinsert (:x 1 0.5 1 "X0 X1 Y0 Y1" :gcc-md))
   (:vmovmsk (:x 1 1 1 "X0" :gcc-md))
   (:vtest (:x 1 0.5 1 "X0 X1 Y0 Y1" :gcc-md))
   (:vwiden (:x 1 0.5 1 "X0 X1 Y0 Y1" :gcc-md))
   (:vhadd (:x 3 1 1 "X0" :gcc-md))
   (:vsad (:x 3 1 1 "X0" :gcc-md))
   (:vcvt (:x 6 3 4 "X0 X1" :gcc-est))
   (:vbitcnt (:x 1 1 1 "X0" :gcc-md))
   (:vload (:x 2 1 1 "X1 Y2" :gcc-md))
   (:vstore (:x 1 1 1 "X1 Y2" :gcc-md))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun tile-insn-cost (insn &optional (model 'tilegx-gcc))
    "-> the cost entry of Tilera instruction INSN under MODEL (default TILEGX-GCC)."
    (let ((i (if (symbolp insn)
                 (or (find-insn 'tile-x0 insn) (find-insn 'tile-x1 insn)
                     (find-insn 'tile-y0 insn) (find-insn 'tile-y1 insn) (find-insn 'tile-y2 insn))
                 insn)))
      (when (and i (insn-body i))
        (cost-sem-entry (insn-body i) model nil i))))

  (defun tile-insn-cost-units (insn &optional (model 'tilegx-gcc))
    "-> the matcher cost units of Tilera instruction INSN under MODEL."
    (cost-units (tile-insn-cost insn model))))
