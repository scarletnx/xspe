;;;; cost.lisp - Tensilica Xtensa LX6/LX7 GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Tensilica Xtensa LX6/LX7 5-7 stage 32-bit RISC cost model from GCC
;;;; gcc/config/xtensa/xtensa.cc and xtensa.md [GCC16] *(unverified)*.

(in-package :isa.xtensa)

(defarchcost xtensa-lx6-gcc :isa :xtensa :src :gcc-md
  :doc "Tensilica Xtensa LX6/LX7 5-7 stage RISC cost model derived from GCC xtensa.cc/xtensa.md ([GCC16] *(unverified)*)"
  :props (:source "gcc/config/xtensa/xtensa.cc, xtensa.md"
          :issue-width 1 :in-order t :pipeline-stages 5
          :ports ("ALU" "MUL" "DIV" "LSU" "BR" "FPU"))
  :rows
  (((:alu :shift :select :setcc :bitcnt :bitmanip) 1 1 "ALU") (:carry 2 1 "ALU" :gcc-est)
   (:bitdeposit 2 2 2 "ALU" :gcc-est) (:pause 1 1 "ALU" :gcc-est)
   (:timestamp 2 1 "ALU") (:crc 8 6 4 "ALU" :gcc-est)
   (:mul 2 1 "MUL") (:mulh 3 1 "MUL") (:div32 32 32 "DIV") (:div64 68 64 48 "DIV" :gcc-rtx)
   (:branch 2 1 "BR") (:load 2 1 "LSU") (:store 1 1 "LSU")
   (:atomic 6 4 "LSU" :gcc-est) (:fence 5 5 "LSU") (:libm 38 30 24 :gcc-est)
   ((:fadd :fmul :fma) 4 1 "FPU") ((:fround :fcvt :cvt-i2f :cvt-f2i) 3 1 "FPU")
   (:fminmax 3 1 "FPU" :gcc-est) ((:frcp :fcmp :mov-f2i :mov-i2f) 2 1 "FPU")
   (:fdiv32 16 12 8 "FPU" :gcc-rtx) (:fdiv64 32 24 14 "FPU" :gcc-rtx)
   (:fsqrt32 18 14 9 "FPU" :gcc-rtx) (:fsqrt64 36 28 16 "FPU" :gcc-rtx)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (def-isa-cost-accessors xtensa :isas xtensa :default-model xtensa-lx6-gcc))
