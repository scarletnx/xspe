;;;; cost.lisp - Tilera TILE-Gx GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Historical GCC 11 gcc/config/tilegx/ (tilegx.c, tilegx.md) *(unverified)*
;;;; cost model for the Tilera TILE-Gx 64-bit 3-wide in-order VLIW core.

(in-package :isa.tile)

(defarchcost tilegx-gcc :isa :tile :src :gcc-md
  :doc "Tilera TILE-Gx 64-bit 3-wide VLIW cost model derived from historical GCC 11 tilegx.c/tilegx.md (*(unverified)*)"
  :props (:source "gcc/config/tilegx/tilegx.c, tilegx.md (GCC 11)"
          :issue-width 3 :in-order t :vliw t :ports ("X0" "X1" "Y0" "Y1" "Y2"))
  :rows
  (((:alu :shift :select :setcc :carry :mov-f2i :mov-i2f) 1 0.5 "X0 X1 Y0 Y1")
   ((:bitcnt :bitmanip :bitdeposit) 1 1 "X0") (:crc 2 1 "X0") ((:mul :mulh) 3 1 "X0 Y0")
   (:div32 28 24 20 "X0 X1" :gcc-rtx) (:div64 48 42 36 "X0 X1" :gcc-rtx)
   (:branch 2 1 "X1 Y1") (:load 2 1 "X1 Y2") (:store 1 1 "X1 Y2") (:atomic 8 6 "X1 Y2")
   (:fence 6 6 "X1") (:timestamp 2 1 "X1") (:pause 1 1 "X0 X1" :gcc-est) (:libm 36 28 24 :gcc-est)
   ((:fadd :fcvt :cvt-i2f :cvt-f2i) 6 3 4 "X0 X1") (:fround 6 3 4 "X0 X1" :gcc-est) (:fmul 7 3 4 "X0 X1")
   (:fma 12 6 8 "X0 X1" :gcc-est) (:fminmax 4 2 3 "X0 X1" :gcc-est) (:fcmp 3 2 2 "X0 X1")
   (:frcp 24 20 16 "X0 X1" :gcc-est) (:fdiv32 32 28 24 "X0 X1" :gcc-rtx)
   (:fdiv64 54 48 40 "X0 X1" :gcc-rtx) (:fsqrt32 36 32 26 "X0 X1" :gcc-rtx)
   (:fsqrt64 60 54 44 "X0 X1" :gcc-rtx)
   ;; Packed 64-bit SIMD (8x8 v1*, 4x16 v2*, 2x32 v4*)
   ((:valu :vcmp :vshift :vshuf :vblend :vselect :vextract :vinsert :vtest :vwiden) 1 0.5 "X0 X1 Y0 Y1")
   ((:vperm :vmovmsk :vbitcnt) 1 1 "X0") ((:vhadd :vsad) 3 1 "X0")
   ((:vmul :vmul32) 3 1 "X0 Y0") (:vmul64 4 2 2 "X0 Y0" :gcc-est) (:vcvt 6 3 4 "X0 X1" :gcc-est)
   (:vload 2 1 "X1 Y2") (:vstore 1 1 "X1 Y2")))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (def-isa-cost-accessors tile :isas (tile-x0 tile-x1 tile-y0 tile-y1 tile-y2)
    :default-model tilegx-gcc))
