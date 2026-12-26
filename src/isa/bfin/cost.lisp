;;;; cost.lisp - Blackfin GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Analog Devices Blackfin 10-stage in-order VLIW DSP cost model from GCC
;;;; gcc/config/bfin/bfin.cc and bfin.md [GCC16] *(unverified)*.

(in-package :isa.bfin)

(defarchcost bfin-gcc :isa :bfin
  :doc "Analog Devices Blackfin DSP 10-stage in-order VLIW GCC cost model [GCC16] *(unverified)*"
  :props (:gcc-backend "bfin" :word-bits 32 :gpr-regs 16 :vector-regs 8
          :dispatch 3 :issue-width 3 :vliw-packet-bits 64 :pipeline :in-order-10stage
          :load-use-latency 4 :taken-branch-penalty 4 :mispredict 4
          :has-hw-mul t :has-hw-div nil :has-fpu nil :soft-float t :has-dsp-simd t
          :ports ("ALU" "MAC" "SHFT" "DAG0" "DAG1" "BR"))
  :soft-float (35 30 80 220 90 240 30 16)
  :rows
  (((:alu :select :setcc :carry :bitcnt :timestamp :mov-f2i :mov-i2f) 1 1 "ALU")
   ((:shift :bitmanip :bitdeposit) 1 1 "SHFT") ((:mul :mulh) 3 1 "MAC")
   (:div32 34 34 33 "ALU") (:div64 180 180 90 :libgcc) (:crc 8 8 8 "ALU")
   (:branch 4 1 "BR") ((:fence :pause) 4 4 "BR")
   (:load 4 0.5 "DAG0 DAG1") (:store 1 1 "DAG0") (:atomic 4 4 "DAG0")
   ;; Dual 16-bit and quad 8-bit Blackfin DSP/video vector operations
   ((:valu :vcmp :vsad :vshuf) 1 1 "ALU") (:vshift 1 1 "SHFT") (:vmul 1 0.5 "MAC")
   (:vload 4 0.5 "DAG0 DAG1") (:vstore 1 1 "DAG0")))

(def-isa-cost-accessors bfin :isas (bfin16 bfin32) :default-model bfin-gcc)
