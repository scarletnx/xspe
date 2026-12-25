;;;; cost.lisp - Tilera TILE-Gx / TILEPro GCC-derived CPU cost models and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Historical GCC 11 gcc/config/tilegx/ and gcc/config/tilepro/ [GCC16]
;;;; *(unverified)* cost models for Tilera TILE-Gx 64-bit and TILEPro 32-bit VLIW.

(in-package :isa.tile)

(defmacro def-tile-gcc-models ((&key base-props base-rows fp-assist-rows (src :gcc-md)) &body specs)
  `(progn
     ,@(loop for (name defaultp gcc-cpu arch features doc fp-assist-p delta-props delta-rows . extra) in specs
             for props = (let ((out (copy-list base-props)))
                           (loop for (k v) on (list* :priority :gcc :gcc-cpu gcc-cpu :arch arch
                                                     :isa-features features delta-props)
                                 by #'cddr
                                 do (setf (getf out k) v))
                           out)
             for sf = (getf extra :soft-float)
             for rows = (append base-rows (when fp-assist-p fp-assist-rows) delta-rows)
             collect `(defarchcost ,name :isa :tile :default ,defaultp :src ,src
                        :doc ,doc
                        :props ,props
                        ,@(when sf `(:soft-float ,sf))
                        :rows ,rows))))

(def-tile-gcc-models
    (:base-props (:source "gcc/config/tilegx/tilegx.c, tilegx.md (GCC 11)"
                  :issue-width 3 :in-order t :vliw t :ports ("X0" "X1" "Y0" "Y1" "Y2"))
     :base-rows
     (((:alu :shift :select :setcc :carry :mov-f2i :mov-i2f) 1 0.5 "X0 X1 Y0 Y1")
      ((:bitcnt :bitmanip :bitdeposit) 1 1 "X0") (:crc 2 1 "X0") ((:mul :mulh) 3 1 "X0 Y0")
      (:div32 28 24 20 "X0 X1" :gcc-rtx) (:div64 48 42 36 "X0 X1" :gcc-rtx)
      (:branch 2 1 "X1 Y1") (:load 2 1 "X1 Y2") (:store 1 1 "X1 Y2") (:atomic 8 6 "X1 Y2")
      (:fence 6 6 "X1") (:timestamp 2 1 "X1") (:pause 1 1 "X0 X1" :gcc-est)
      ;; Packed SIMD (TILE-Gx 64-bit 8x8/4x16/2x32; TILEPro 32-bit 4x8/2x16)
      ((:valu :vcmp :vshift :vshuf :vblend :vselect :vextract :vinsert :vtest :vwiden) 1 0.5 "X0 X1 Y0 Y1")
      ((:vperm :vmovmsk :vbitcnt) 1 1 "X0") ((:vhadd :vsad) 3 1 "X0")
      ((:vmul :vmul32) 3 1 "X0 Y0") (:vmul64 4 2 2 "X0 Y0" :gcc-est)
      (:vload 2 1 "X1 Y2") (:vstore 1 1 "X1 Y2"))
     :fp-assist-rows
     ((:libm 36 28 24 :gcc-est)
      ((:fadd :fcvt :cvt-i2f :cvt-f2i) 6 3 4 "X0 X1") (:fround 6 3 4 "X0 X1" :gcc-est) (:fmul 7 3 4 "X0 X1")
      (:fma 12 6 8 "X0 X1" :gcc-est) (:fminmax 4 2 3 "X0 X1" :gcc-est) (:fcmp 3 2 2 "X0 X1")
      (:frcp 24 20 16 "X0 X1" :gcc-est) (:fdiv32 32 28 24 "X0 X1" :gcc-rtx)
      (:fdiv64 54 48 40 "X0 X1" :gcc-rtx) (:fsqrt32 36 32 26 "X0 X1" :gcc-rtx)
      (:fsqrt64 60 54 44 "X0 X1" :gcc-rtx) (:vcvt 6 3 4 "X0 X1" :gcc-est)))
  ;; Primary default TILE-Gx GCC model (unchanged costs)
  (tilegx-gcc t "tilegx" "tilegx" (:tilegx :64bit :vliw3 :simd64 :crc :fp-assist :atomics)
   "Tilera TILE-Gx 64-bit 3-wide VLIW cost model derived from historical GCC 11 tilegx.c/tilegx.md ([GCC16] *(unverified)*)"
   t (:word-bits 64) ())
  ;; TILEPro 32-bit 3-wide VLIW (no 64-bit mul/crc/FP assist, TNS atomic, 32-bit SIMD)
  (tilepro-gcc nil "tilepro" "tilepro" (:tilepro :32bit :vliw3 :simd32 :tns)
   "Tilera TILEPro 32-bit 3-wide VLIW cost model derived from historical GCC 11 tilepro.c/tilepro.md ([GCC16] *(unverified)*)"
   nil (:source "gcc/config/tilepro/tilepro.c, tilepro.md (GCC 11)" :word-bits 32)
   ((:mul 4 2 "X0 Y0") (:mulh 8 4 "X0 Y0") (:crc 12 6 8 "X0")
    (:div32 36 32 24 "X0 X1" :gcc-rtx) (:div64 72 64 48 "X0 X1" :gcc-rtx)
    (:atomic 12 10 "X1 Y2") (:vmul32 6 3 "X0 Y0") (:vmul64 16 12 "X0 Y0")
    (:vcvt 18 14 10 "X0 X1" :gcc-est))
   :soft-float (22 24 52 96 58 104 18 10 "X0 X1")))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (def-isa-cost-accessors tile :isas (tile-x0 tile-x1 tile-y0 tile-y1 tile-y2)
    :default-model tilegx-gcc))
