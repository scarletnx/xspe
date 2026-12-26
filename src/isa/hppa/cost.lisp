;;;; cost.lisp - PA-RISC (HPPA) instruction cost pricing and GCC-derived PA-8000 CPU cost model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; HP PA-8000 (PA-RISC 2.0, 4-wide OoO) cost model derived from GCC
;;;; gcc/config/pa/pa.cc and pa-8000.md [GCC16] *(unverified)*.

(in-package :isa.hppa)

(defarchcost hppa-pa8000-gcc :isa :hppa
  :doc "HP PA-8000 (PA-RISC 2.0, 4-wide OoO, 2x ALU, 2x Shift/Merge, 2x LSU, 2x FMAC) derived from GCC gcc/config/pa/pa.cc and pa-8000.md [GCC16] *(unverified)*"
  :props (:source :gcc :gcc-backend "pa" :gcc-tune "8000"
          :issue-width 4 :in-order nil :load-use-latency 3 :mispredict 8
          :l1i-line 32 :l1d-line 32 :gpr-regs 32 :vector-regs 0
          :features ("pa20" "max2" "fmpyfadd"))
  :rows
  (((:alu :select :setcc :carry) 1 0.5 "ALU0 ALU1")
   ((:shift :bitmanip :bitdeposit) 1 0.5 "SM0 SM1") (:bitcnt 3 1.0 2 "SM0 SM1")
   (:mul 5 1.0 2 "FMAC0 FMAC1") (:mulh 6 1.0 2 "FMAC0 FMAC1")
   (:div32 32 32.0 8 "ALU0") (:div64 64 64.0 16 "ALU0") (:branch 1 1.0 "ALU0")
   (:load 3 0.5 "LS0 LS1") (:store 1 0.5 "LS0 LS1") (:atomic 18 16.0 2 "LS0") (:fence 8 8.0 "LS0")
   (:pause 4 4.0 "SYS") (:timestamp 4 2.0 "SYS")
   (:crc 12 8.0 4 "ALU0 ALU1") (:libm 24 18.0 16 "FMAC0")
   ((:fadd :fmul :fma :fround :fminmax :fcvt) 3 0.5 "FMAC0 FMAC1") (:fcmp 3 1.0 "FMAC0 FMAC1")
   ((:fdiv32 :fsqrt32) 17 17.0 "FDIV0 FDIV1") ((:fdiv64 :fsqrt64) 31 31.0 "FDIV0 FDIV1")
   (:frcp 6 2.0 "FMAC0") ((:cvt-i2f :cvt-f2i) 5 1.0 2 "FMAC0") ((:mov-f2i :mov-i2f) 5 1.0 2 "LS0 LS1")
   ;; PA-RISC 2.0 MAX-2 64-bit halfword multimedia extensions
   (:valu 1 0.5 "ALU0 ALU1") ((:vshift :vshuf :vperm) 1 0.5 "SM0 SM1")
   (:vload 3 0.5 "LS0 LS1") (:vstore 1 0.5 "LS0 LS1")))

(def-isa-cost-accessors hppa :models-fn hppa-models :model-isa-fn hppa-model-isa
  :default-model hppa-pa8000-gcc)
