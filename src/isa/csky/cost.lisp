;;;; cost.lisp - C-SKY GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; C-SKY CK810/CK860 ABIv2 32-bit RISC cost model from GCC gcc/config/csky/csky.cc
;;;; and csky.md / csky_pipeline_ck810.md [GCC16] *(unverified)*.

(in-package :isa.csky)

(defarchcost csky-gcc :isa :csky
  :doc "C-SKY CK810/CK860 32-bit RISC cost model from GCC csky.cc and csky.md [GCC16] *(unverified)*"
  :props (:source "GCC gcc/config/csky/csky.cc, csky.md [GCC16]"
          :dispatch 2 :gpr-regs 32 :load-use-latency 2 :mispredict 5 :taken-branch-penalty 1
          :ports ("ALU0" "ALU1" "MEM" "MUL" "FPU" "BR"))
  :rows
  ((:alu 1 0.5 "ALU0 ALU1")
   ((:shift :select :setcc :carry :bitcnt :bitmanip :bitdeposit) 1 1 "ALU0")
   ((:mul :mulh) 3 1 "MUL") (:div32 18 18 "MUL") (:div64 48 48 18 :gcc-soft)
   (:branch 1 1 "BR") (:load 2 1 "MEM") (:store 1 1 "MEM") (:atomic 6 4 2 "MEM")
   (:fence 4 4 "MEM") (:pause 4 4) (:timestamp 4 2 "ALU0")
   (:crc 8 6 6 "ALU0 ALU1" :gcc-soft) (:libm 40 32 20 :gcc-soft)
   ((:fadd :fmul :frcp :fround :fcvt :cvt-i2f :cvt-f2i) 4 1 "FPU") (:fma 5 1 "FPU")
   ((:fdiv32 :fsqrt32) 14 14 "FPU") ((:fdiv64 :fsqrt64) 26 26 "FPU")
   ((:fminmax :fcmp) 2 1 "FPU") ((:mov-f2i :mov-i2f) 2 1 "ALU0 FPU")))

(def-isa-cost-accessors csky :models-fn csky-models :model-isa-fn csky-model-isa
  :default-model csky-gcc)
