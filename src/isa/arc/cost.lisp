;;;; cost.lisp - Synopsys ARC GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Derived from GCC gcc/config/arc/arc.cc and archs.md / arc700.md / arc600.md [GCC16] *(unverified)*.

(in-package :isa.arc)

(defarchcost arc-gcc :isa :arc
  :doc "Synopsys ARC HS/700 32-bit RISC cost model from GCC arc.cc and archs.md/arc700.md [GCC16] *(unverified)*"
  :props (:source "GCC gcc/config/arc/arc.cc, archs.md, arc700.md, arc600.md [GCC16]"
          :dispatch 2 :gpr-regs 32 :load-use-latency 3 :mispredict 5 :taken-branch-penalty 1
          :ports ("ALU0" "ALU1" "MEM" "MUL" "DIV" "BR"))
  :rows
  (((:alu :select) 1 0.5 "ALU0 ALU1")
   ((:shift :setcc :carry :bitcnt :bitmanip) 1 1 "ALU0")
   ((:mul :mulh) 3 1 "MUL") (:div32 12 12 "DIV") (:div64 36 36 16 :gcc-soft)
   (:bitdeposit 3 2 3 "ALU0 ALU1") (:branch 1 1 "BR")
   (:load 3 1 "MEM") (:store 1 1 "MEM") (:atomic 6 4 2 "MEM")
   (:fence 4 4 "MEM") (:timestamp 4 2 "MEM") (:pause 4 4)
   (:crc 8 6 6 "ALU0 ALU1" :gcc-soft) (:libm 40 32 20 :gcc-soft)
   ((:fadd :fround :fcvt :cvt-i2f :cvt-f2i) 4 1 "ALU0")
   (:fmul 4 1 "MUL") (:fma 5 1 "MUL")
   ((:fdiv32 :fsqrt32) 15 15 "DIV") ((:fdiv64 :fsqrt64) 28 28 "DIV") (:frcp 8 8 4 "DIV")
   ((:fminmax :fcmp :mov-f2i :mov-i2f) 2 1 "ALU0")))

(def-isa-cost-accessors arc :isas (arc32 arc16) :default-model arc-gcc)
