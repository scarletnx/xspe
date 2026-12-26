;;;; cost.lisp - National Semiconductor NS32000 instruction cost pricing and GCC-derived NS32532 cost model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Historical GCC 3.4 gcc/config/ns32k/ (ns32k.c/h/md) *(unverified)* cost model
;;;; for the National Semiconductor NS32532 + NS32381 IEEE 754 FPU.

(in-package :isa.ns32k)

(defarchcost ns32k-532-gcc :isa :ns32k
  :doc "National Semiconductor NS32532 + NS32381 FPU (4-stage pipelined CISC) derived from historical GCC 3.4 gcc/config/ns32k/ *(unverified)*"
  :props (:source :gcc :gcc-backend "ns32k" :gcc-tune "ns32532" :gcc-version "3.4"
          :issue-width 1 :in-order t :load-use-latency 3 :mispredict 5
          :l1i-line 16 :l1d-line 16 :gpr-regs 8 :vector-regs 0
          :features ("ns32532" "ns32381"))
  :rows
  (((:alu :carry) 2 2.0 "ALU") ((:shift :select :setcc) 3 3.0 "ALU")
   (:mul 16 16.0 "ALU") (:mulh 20 20.0 "ALU") (:div32 44 44.0 "ALU") (:div64 80 80.0 2 "ALU")
   ((:bitcnt :bitdeposit) 6 6.0 "ALU") (:bitmanip 5 5.0 "ALU") (:crc 16 16.0 4 "ALU")
   (:branch 3 3.0 "BR") (:load 3 2.0 "MEM") (:store 2 2.0 "MEM") (:atomic 18 18.0 2 "MEM")
   (:fence 10 10.0 "SYS") (:pause 6 6.0 "SYS") (:timestamp 12 12.0 "SYS") (:libm 60 50.0 16 "FPU")
   ((:fadd :fround :fminmax :cvt-i2f) 18 16.0 "FPU") ((:fmul :cvt-f2i) 20 18.0 "FPU")
   (:fma 38 34.0 2 "FPU") ((:fdiv32 :frcp) 45 45.0 "FPU") (:fdiv64 65 65.0 "FPU")
   (:fsqrt32 75 75.0 2 "FPU") (:fsqrt64 95 95.0 2 "FPU")
   (:fcmp 14 12.0 "FPU") (:fcvt 16 14.0 "FPU") ((:mov-f2i :mov-i2f) 10 10.0 "FPU")))

(def-isa-cost-accessors ns32k :models-fn ns32k-models :model-isa-fn ns32k-model-isa
  :default-model ns32k-532-gcc)
