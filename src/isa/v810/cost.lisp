;;;; cost.lisp - NEC V810/V850 GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; NEC V810/V850 5-stage 32-bit RISC cost model from GCC
;;;; gcc/config/v850/v850.cc and v850.md [GCC16] *(unverified)*.

(in-package :isa.v810)

(defarchcost v850-gcc :isa :v810 :src :gcc-md
  :doc "NEC V810/V850 5-stage pipelined 32-bit RISC cost model derived from GCC v850.cc/v850.md ([GCC16] *(unverified)*)"
  :props (:source "gcc/config/v850/v850.cc, v850.md"
          :issue-width 1 :in-order t :pipeline-stages 5
          :ports ("ALU" "MUL" "DIV" "LSU" "BR" "FPU"))
  :rows
  (((:alu :shift :setcc :carry :bitmanip :mov-f2i :mov-i2f) 1 1 "ALU") ((:select :bitcnt) 2 1 "ALU")
   (:bitdeposit 2 2 2 "ALU" :gcc-est) (:pause 1 1 "ALU" :gcc-est)
   (:timestamp 4 2 "ALU" :gcc-est) (:crc 8 6 4 "ALU" :gcc-est)
   (:mul 4 2 "MUL") (:mulh 5 2 "MUL") (:div32 36 36 "DIV") (:div64 76 72 48 "DIV" :gcc-rtx)
   (:branch 3 1 "BR") (:load 3 1 "LSU") (:store 1 1 "LSU")
   (:atomic 12 12 "LSU" :gcc-est) (:fence 6 6 "LSU" :gcc-est) (:libm 42 34 26 :gcc-est)
   ((:fadd :fmul :fround :fcvt :cvt-i2f :cvt-f2i) 5 2 "FPU") (:fma 9 3 2 "FPU" :gcc-est)
   (:fminmax 4 2 "FPU" :gcc-est) (:fcmp 3 1 "FPU") (:frcp 12 10 "FPU" :gcc-est)
   (:fdiv32 18 16 "FPU") (:fdiv64 36 32 16 "FPU" :gcc-rtx)
   (:fsqrt32 20 18 "FPU") (:fsqrt64 40 36 18 "FPU" :gcc-rtx)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (def-isa-cost-accessors v810 :isas v810 :default-model v850-gcc))
