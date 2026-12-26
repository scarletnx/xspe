;;;; cost.lisp - Intergraph CLIPPER instruction cost pricing and GCC-derived C300 RISC cost model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Historical GCC 3.0 gcc/config/clipper/ (clipper.c/h/md) *(unverified)* cost
;;;; model for the 3-stage pipelined CLIPPER C300 with dual CAMMUs and on-chip FPU.

(in-package :isa.clipper)

(defarchcost clipper-c300-gcc :isa :clipper
  :doc "Intergraph CLIPPER C300 (3-stage pipelined RISC with dual CAMMUs and on-chip FPU) derived from historical GCC 3.0 gcc/config/clipper/ *(unverified)*"
  :props (:source :gcc :gcc-backend "clipper" :gcc-tune "c300" :gcc-version "3.0"
          :issue-width 1 :in-order t :load-use-latency 3 :mispredict 4
          :l1i-line 16 :l1d-line 16 :gpr-regs 16 :vector-regs 0
          :features ("c300" "fpu"))
  :rows
  (((:alu :setcc :carry) 1 1.0 "ALU") (:shift 1 1.0 "SHF")
   (:mul 8 7.0 "ALU") (:mulh 10 9.0 "ALU") (:div32 34 34.0 "ALU") (:div64 68 68.0 2 "ALU")
   (:select 2 2.0 2 "ALU") (:bitcnt 6 6.0 4 "ALU")
   (:bitmanip 2 2.0 2 "SHF") (:bitdeposit 3 3.0 2 "SHF")
   (:branch 2 2.0 "BR") (:load 3 2.0 "CAMMU") (:store 2 2.0 "CAMMU") (:atomic 12 12.0 "CAMMU")
   ((:fence :timestamp) 8 8.0 "SYS") (:pause 4 4.0 "SYS")
   (:crc 10 10.0 4 "ALU") (:libm 36 30.0 16 "FPU")
   ((:fadd :fminmax :mov-f2i :mov-i2f) 4 3.0 "FPU")
   ((:fmul :cvt-i2f :cvt-f2i) 6 5.0 "FPU") (:fma 10 8.0 2 "FPU")
   ((:fdiv32 :frcp) 20 18.0 "FPU") (:fdiv64 34 32.0 "FPU")
   (:fsqrt32 28 26.0 2 "FPU") (:fsqrt64 44 42.0 2 "FPU")
   ((:fround :fcvt) 5 4.0 "FPU") (:fcmp 3 2.0 "FPU")))

(def-isa-cost-accessors clipper :isas clipper :default-model clipper-c300-gcc)
