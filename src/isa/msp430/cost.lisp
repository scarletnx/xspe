;;;; cost.lisp - TI MSP430 / MSP430X GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declarative cycle cost model for the TI MSP430 / MSP430X 16-bit (20-bit
;;;; extended) orthogonal MCU, derived from GCC's machine description
;;;; gcc/config/msp430/msp430.cc (msp430_rtx_costs) and msp430.md [GCC16]
;;;; *(unverified: recalled from GCC msp430 backend tables)*.
;;;;
;;;; Key timings: 1-cycle register-to-register ALU/carry/single-bit shift,
;;;; 2-cycle jumps, 2-4 cycle memory load/store depending on addressing mode,
;;;; peripheral MPY/soft-mul, and libgcc soft-div and soft-float.
;;;; Uses DEFARCHCOST so *COST-CPU* is never overwritten.

(in-package :isa.msp430)

(defarchcost msp430-gcc :isa :msp430 :unit :cycle
  :doc "TI MSP430 / MSP430X 16-bit orthogonal MCU GCC cost model [GCC16] *(unverified)*"
  :props (:gcc-backend "msp430"
          :word-bits 16
          :gpr-regs 16
          :vector-regs 0
          :dispatch 1
          :issue-width 1
          :pipeline :in-order-nonpipelined
          :load-use-latency 3
          :taken-branch-penalty 1
          :mispredict 1
          :has-hw-mul :peripheral
          :has-hw-div nil
          :has-fpu nil
          :soft-float t
          :ports ("ALU" "LSU" "BR"))
  :rows
  ((:alu        (:x 1    1    1   "ALU" :gcc))
   (:shift      (:x 1    1    1   "ALU" :gcc))
   (:mul        (:x 12   12   6   "LSU" :gcc))
   (:mulh       (:x 16   16   8   "LSU" :gcc))
   (:div32      (:x 260  260  35  ""    :libgcc))
   (:div64      (:x 900  900  70  ""    :libgcc))
   (:select     (:x 3    3    2   "ALU" :gcc))
   (:setcc      (:x 2    2    2   "ALU" :gcc))
   (:carry      (:x 1    1    1   "ALU" :gcc))
   (:bitcnt     (:x 24   24   14  ""    :libgcc))
   (:bitmanip   (:x 1    1    1   "ALU" :gcc))
   (:bitdeposit (:x 28   28   16  ""    :libgcc))
   (:branch     (:x 2    2    1   "BR"  :gcc))
   (:load       (:x 3    3    1   "LSU" :gcc))
   (:store      (:x 4    4    1   "LSU" :gcc))
   (:atomic     (:x 4    4    1   "LSU" :gcc))
   (:fence      (:x 1    1    1   "ALU" :gcc))
   (:pause      (:x 1    1    1   "ALU" :gcc))
   (:timestamp  (:x 3    3    1   "LSU" :gcc))
   (:crc        (:x 16   16   10  ""    :libgcc))
   (:libm       (:x 800  800  100 ""    :libgcc))
   (:fadd       (:x 90   90   35  ""    :libgcc))
   (:fmul       (:x 100  100  38  ""    :libgcc))
   (:fma        (:x 190  190  73  ""    :libgcc))
   (:fdiv32     (:x 300  300  75  ""    :libgcc))
   (:fdiv64     (:x 950  950  140 ""    :libgcc))
   (:fsqrt32    (:x 320  320  80  ""    :libgcc))
   (:fsqrt64    (:x 1000 1000 150 ""    :libgcc))
   (:frcp       (:x 300  300  75  ""    :libgcc))
   (:fround     (:x 65   65   25  ""    :libgcc))
   (:fminmax    (:x 36   36   16  ""    :libgcc))
   (:fcmp       (:x 32   32   14  ""    :libgcc))
   (:fcvt       (:x 100  100  38  ""    :libgcc))
   (:cvt-i2f    (:x 80   80   30  ""    :libgcc))
   (:cvt-f2i    (:x 80   80   30  ""    :libgcc))
   (:mov-f2i    (:x 2    2    2   "ALU" :gcc))
   (:mov-i2f    (:x 2    2    2   "ALU" :gcc))))

(defun msp430-insn-cost (insn &optional (model 'msp430-gcc))
  "-> the cost-entry of MSP430/MSP430X instruction INSN (an insn-info or its
   name) under MODEL (default MSP430-GCC; GENERIC-CPU also supported), and
   the kind it is priced as; nil when INSN has no semantics."
  (let ((i (if (symbolp insn) (find-insn 'msp430 insn) insn)))
    (when (and i (insn-body i))
      (let ((*isa-context* (insn-isa i)))
        (cost-sem-entry (insn-body i) model (insn-isa i) i)))))

(defun msp430-insn-cost-units (insn &optional (model 'msp430-gcc))
  "INSN's price as the matcher sums it (COST-UNITS); nil without semantics."
  (cost-units (msp430-insn-cost insn model)))
