;;;; cost.lisp - Blackfin GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declarative cycle cost model for the Analog Devices Blackfin DSP/MCU
;;;; (BF53x/BF56x/BF60x), derived from GCC's machine description
;;;; gcc/config/bfin/bfin.cc (bfin_rtx_costs) and bfin.md DFA pipeline [GCC16]
;;;; *(unverified: recalled from GCC bfin backend tables)*.
;;;;
;;;; Key timings: 10-stage in-order pipeline, 64-bit multi-issue VLIW packets
;;;; (32-bit DSP ALU/MAC/shift + dual 16-bit DAG loads), 1-cycle ALU/shift/MAC
;;;; accumulate, 3-cycle 16x16/32x32 multiply latency, 4-cycle load-to-use,
;;;; 4-cycle taken branch penalty, bit-serial DIVS/DIVQ division, and libgcc
;;;; soft-float. Uses DEFARCHCOST so *COST-CPU* is never overwritten.

(in-package :isa.bfin)

(defarchcost bfin-gcc :isa :bfin :unit :cycle
  :doc "Analog Devices Blackfin DSP 10-stage in-order VLIW GCC cost model [GCC16] *(unverified)*"
  :props (:gcc-backend "bfin"
          :word-bits 32
          :gpr-regs 16
          :vector-regs 8
          :dispatch 3
          :issue-width 3
          :vliw-packet-bits 64
          :pipeline :in-order-10stage
          :load-use-latency 4
          :taken-branch-penalty 4
          :mispredict 4
          :has-hw-mul t
          :has-hw-div nil
          :has-fpu nil
          :soft-float t
          :has-dsp-simd t
          :ports ("ALU" "MAC" "SHFT" "DAG0" "DAG1" "BR"))
  :rows
  ((:alu        (:x 1   1    1   "ALU"       :gcc))
   (:shift      (:x 1   1    1   "SHFT"      :gcc))
   (:mul        (:x 3   1    1   "MAC"       :gcc))
   (:mulh       (:x 3   1    1   "MAC"       :gcc))
   (:div32      (:x 34  34   33  "ALU"       :gcc))
   (:div64      (:x 180 180  90  ""          :libgcc))
   (:select     (:x 1   1    1   "ALU"       :gcc))
   (:setcc      (:x 1   1    1   "ALU"       :gcc))
   (:carry      (:x 1   1    1   "ALU"       :gcc))
   (:bitcnt     (:x 1   1    1   "ALU"       :gcc))
   (:bitmanip   (:x 1   1    1   "SHFT"      :gcc))
   (:bitdeposit (:x 1   1    1   "SHFT"      :gcc))
   (:branch     (:x 4   1    1   "BR"        :gcc))
   (:load       (:x 4   0.5  1   "DAG0 DAG1" :gcc))
   (:store      (:x 1   1    1   "DAG0"      :gcc))
   (:atomic     (:x 4   4    1   "DAG0"      :gcc))
   (:fence      (:x 4   4    1   "BR"        :gcc))
   (:pause      (:x 4   4    1   "BR"        :gcc))
   (:timestamp  (:x 1   1    1   "ALU"       :gcc))
   (:crc        (:x 8   8    8   "ALU"       :gcc))
   (:libm       (:x 300 300  100 ""          :libgcc))
   (:fadd       (:x 35  35   25  ""          :libgcc))
   (:fmul       (:x 30  30   20  ""          :libgcc))
   (:fma        (:x 65  65   45  ""          :libgcc))
   (:fdiv32     (:x 80  80   55  ""          :libgcc))
   (:fdiv64     (:x 220 220  120 ""          :libgcc))
   (:fsqrt32    (:x 90  90   60  ""          :libgcc))
   (:fsqrt64    (:x 240 240  130 ""          :libgcc))
   (:frcp       (:x 80  80   55  ""          :libgcc))
   (:fround     (:x 28  28   20  ""          :libgcc))
   (:fminmax    (:x 14  14   10  ""          :libgcc))
   (:fcmp       (:x 16  16   12  ""          :libgcc))
   (:fcvt       (:x 35  35   25  ""          :libgcc))
   (:cvt-i2f    (:x 30  30   20  ""          :libgcc))
   (:cvt-f2i    (:x 30  30   20  ""          :libgcc))
   (:mov-f2i    (:x 1   1    1   "ALU"       :gcc))
   (:mov-i2f    (:x 1   1    1   "ALU"       :gcc))
   ;; Dual 16-bit and quad 8-bit Blackfin DSP/video vector operations
   (:valu       (:x 1   1    1   "ALU"       :gcc))
   (:vcmp       (:x 1   1    1   "ALU"       :gcc))
   (:vshift     (:x 1   1    1   "SHFT"      :gcc))
   (:vmul       (:x 1   0.5  1   "MAC"       :gcc))
   (:vsad       (:x 1   1    1   "ALU"       :gcc))
   (:vshuf      (:x 1   1    1   "ALU"       :gcc))
   (:vload      (:x 4   0.5  1   "DAG0 DAG1" :gcc))
   (:vstore     (:x 1   1    1   "DAG0"      :gcc))))

(defun bfin-insn-cost (insn &optional (model 'bfin-gcc))
  "-> the cost-entry of Blackfin instruction INSN (on bfin16 or bfin32) under
   MODEL (default BFIN-GCC; GENERIC-CPU also supported), and the kind it is
   priced as; nil when INSN has no semantics."
  (let ((i (if (symbolp insn)
               (or (find insn (isa-insn-list 'bfin16) :key #'insn-name)
                   (find insn (isa-insn-list 'bfin32) :key #'insn-name))
               insn)))
    (when (and i (insn-body i))
      (let ((*isa-context* (insn-isa i)))
        (cost-sem-entry (insn-body i) model (insn-isa i) i)))))

(defun bfin-insn-cost-units (insn &optional (model 'bfin-gcc))
  "INSN's price as the matcher sums it (COST-UNITS); nil without semantics."
  (cost-units (bfin-insn-cost insn model)))
