;;;; cost.lisp - OpenRISC 1000 GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; OpenRISC 1000 (OR1200/mor1kx) 5-stage 32-bit RISC cost model from GCC
;;;; gcc/config/or1k/or1k.cc and or1k.md [GCC16] *(unverified)*.

(in-package :isa.or1k)

(defarchcost or1k-gcc :isa :or1k :src :gcc-md
  :doc "OpenRISC 1000 (OR1200/mor1kx) 32-bit RISC cost model derived from GCC or1k.cc/or1k.md ([GCC16] *(unverified)*)"
  :props (:source "gcc/config/or1k/or1k.cc, or1k.md"
          :issue-width 1 :in-order t :pipeline-stages 5 :branch-delay-slots 1
          :ports ("ALU" "MUL" "DIV" "LSU" "BR" "FPU"))
  :rows
  (((:alu :shift :select :setcc :carry :bitcnt :bitmanip :mov-f2i :mov-i2f) 1 1 "ALU")
   (:bitdeposit 2 2 2 "ALU" :gcc-est) (:pause 1 1 "ALU" :gcc-est)
   (:timestamp 4 2 "ALU" :gcc-est) (:crc 8 6 4 "ALU" :gcc-est)
   (:mul 3 1 "MUL") (:mulh 4 2 "MUL") (:div32 33 33 "DIV") (:div64 72 68 34 "DIV" :gcc-rtx)
   (:branch 2 1 "BR") (:load 3 1 "LSU") (:store 1 1 "LSU")
   (:atomic 6 4 2 "LSU" :gcc-est) (:fence 6 6 "LSU" :gcc-est) (:libm 38 30 24 :gcc-est)
   ((:fadd :fround :fcvt :cvt-i2f :cvt-f2i) 4 1 "FPU")
   (:fmul 5 1 "FPU") (:fma 6 2 "FPU") (:fdiv32 17 16 "FPU") (:fdiv64 29 28 "FPU")
   (:fsqrt32 20 18 "FPU" :gcc-est) (:fsqrt64 34 32 "FPU" :gcc-est)
   (:frcp 12 10 "FPU" :gcc-est) (:fminmax 3 1 "FPU" :gcc-est) (:fcmp 2 1 "FPU")))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (def-isa-cost-accessors or1k :isas or1k :default-model or1k-gcc))
