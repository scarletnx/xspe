;;;; cost.lisp - Andes NDS32 (AndeStar V3) GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; AndesCore N13 8-stage 32-bit RISC cost model from GCC
;;;; gcc/config/nds32/nds32-cost.cc and nds32-n13.md [GCC16] *(unverified)*.

(in-package :isa.nds32)

(defarchcost nds32-n13-gcc :isa :nds32 :src :gcc-md
  :doc "AndesCore N13 (NDS32 v3) cost model derived from GCC nds32-cost.cc/nds32-n13.md ([GCC16] *(unverified)*)"
  :props (:source "gcc/config/nds32/nds32-cost.cc, nds32-n13.md"
          :issue-width 1 :in-order t :pipeline-stages 8
          :ports ("ALU" "MUL" "DIV" "LSU" "BR" "FPU"))
  :rows
  (((:alu :shift :select :setcc :carry :bitcnt :bitmanip) 1 1 "ALU")
   (:bitdeposit 2 1 "ALU" :gcc-est) (:pause 4 4 "ALU" :gcc-est)
   (:timestamp 4 2 "ALU" :gcc-est) (:crc 6 4 3 "ALU" :gcc-est)
   (:mul 3 1 "MUL") (:mulh 4 2 "MUL") (:div32 34 34 "DIV") (:div64 72 68 32 "DIV" :gcc-rtx)
   (:branch 2 1 "BR") (:load 2 1 "LSU") (:store 1 1 "LSU")
   (:atomic 6 4 2 "LSU" :gcc-est) (:fence 6 6 "LSU" :gcc-est) (:libm 36 28 24 :gcc-est)
   ((:fadd :fmul :fma :fround :fcvt :cvt-i2f :cvt-f2i) 4 1 "FPU") (:frcp 4 1 "FPU" :gcc-est)
   ((:fdiv32 :fsqrt32) 15 14 "FPU") ((:fdiv64 :fsqrt64) 28 26 "FPU")
   (:fminmax 3 1 "FPU") ((:fcmp :mov-f2i :mov-i2f) 2 1 "FPU")))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (def-isa-cost-accessors nds32 :isas (nds32 nds16) :fn-prefix nds :default-model nds32-n13-gcc))
