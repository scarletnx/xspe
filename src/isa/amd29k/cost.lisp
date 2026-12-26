;;;; cost.lisp - AMD Am29000/Am29050 instruction cost pricing and GCC-derived Am29050 RISC cost model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Historical GCC 3.0 gcc/config/a29k/ (a29k.c/h/md) *(unverified)* cost model
;;;; for the 4-stage pipelined Am29050 with on-chip IEEE 754 FPU/FMAC and BTC.

(in-package :isa.amd29k)

(defarchcost amd29k-29050-gcc :isa :amd29k
  :doc "AMD Am29050 (4-stage pipelined RISC with on-chip FPU/FMAC and BTC) derived from historical GCC 3.0 gcc/config/a29k/ *(unverified)*"
  :props (:source :gcc :gcc-backend "a29k" :gcc-tune "29050" :gcc-version "3.0"
          :issue-width 1 :in-order t :load-use-latency 3 :mispredict 3
          :l1i-line 16 :l1d-line 16 :gpr-regs 192 :vector-regs 0
          :features ("am29050" "fmac" "btc"))
  :rows
  (((:alu :shift :setcc :carry :bitcnt :bitmanip :bitdeposit :mov-f2i :mov-i2f) 1 1.0 "ALU")
   (:select 2 2.0 2 "ALU") (:mul 3 3.0 "FMUL") (:mulh 4 4.0 "FMUL")
   (:div32 34 34.0 4 "ALU") (:div64 68 68.0 8 "ALU")
   (:branch 1 1.0 "BR") (:load 3 1.0 "LSU") (:store 1 1.0 "LSU") (:atomic 10 10.0 "LSU")
   (:fence 6 6.0 "SYS") ((:pause :timestamp) 4 4.0 "SYS")
   (:crc 8 8.0 4 "ALU") (:libm 28 22.0 16 "FPU")
   ((:fadd :fround :fminmax :fcmp :fcvt :cvt-i2f :cvt-f2i) 3 1.0 "FALU")
   (:fmul 3 1.0 "FMUL") (:fma 3 1.0 "FMAC")
   ((:fdiv32 :frcp) 11 10.0 "FDIV") (:fdiv64 18 17.0 "FDIV")
   (:fsqrt32 22 21.0 "FDIV") (:fsqrt64 36 35.0 "FDIV")))

(def-isa-cost-accessors amd29k :models-fn amd29k-models :model-isa-fn amd29k-model-isa
  :default-model amd29k-29050-gcc)
