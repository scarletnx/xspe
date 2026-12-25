;;;; cost.lisp - Sanyo Xstormy16 GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declarative cycle cost model for the Sanyo Xstormy16 16-bit RISC MCU,
;;;; derived from GCC's machine description gcc/config/stormy16/stormy16.cc
;;;; (xstormy16_rtx_costs) and stormy16.md [GCC16]
;;;; *(unverified: recalled from GCC stormy16 backend tables)*.
;;;;
;;;; Key timings: 1-cycle 16-bit ALU/shift/bit/carry ops, 2-cycle memory load/
;;;; store and branches, hardware 16x16->32 MUL/MULS (~4 cycles) and 32/16
;;;; DIV/DIVS (~18 cycles), and libgcc soft-float.
;;;; Uses DEFARCHCOST so *COST-CPU* is never overwritten.

(in-package :isa.xstormy16)

(defarchcost xstormy16-gcc :isa :xstormy16 :unit :cycle
  :doc "Sanyo Xstormy16 16-bit RISC MCU GCC cost model [GCC16] *(unverified)*"
  :props (:gcc-backend "stormy16"
          :word-bits 16
          :gpr-regs 16
          :vector-regs 0
          :dispatch 1
          :issue-width 1
          :pipeline :in-order
          :load-use-latency 2
          :taken-branch-penalty 1
          :mispredict 1
          :has-hw-mul t
          :has-hw-div t
          :has-fpu nil
          :soft-float t
          :ports ("ALU" "MUL" "DIV" "LSU" "BR"))
  :rows
  ((:alu        (:x 1   1   1   "ALU" :gcc))
   (:shift      (:x 1   1   1   "ALU" :gcc))
   (:mul        (:x 4   4   1   "MUL" :gcc))
   (:mulh       (:x 4   4   1   "MUL" :gcc))
   (:div32      (:x 18  18  1   "DIV" :gcc))
   (:div64      (:x 480 480 85  ""    :libgcc))
   (:select     (:x 3   3   2   "ALU" :gcc))
   (:setcc      (:x 2   2   2   "ALU" :gcc))
   (:carry      (:x 1   1   1   "ALU" :gcc))
   (:bitcnt     (:x 20  20  12  ""    :libgcc))
   (:bitmanip   (:x 1   1   1   "ALU" :gcc))
   (:bitdeposit (:x 10  10  6   "ALU" :gcc))
   (:branch     (:x 2   2   1   "BR"  :gcc))
   (:load       (:x 2   2   1   "LSU" :gcc))
   (:store      (:x 2   2   1   "LSU" :gcc))
   (:atomic     (:x 3   3   1   "LSU" :gcc))
   (:fence      (:x 1   1   1   "ALU" :gcc))
   (:pause      (:x 2   2   1   "ALU" :gcc))
   (:timestamp  (:x 2   2   1   "LSU" :gcc))
   (:crc        (:x 18  18  12  ""    :libgcc))
   (:libm       (:x 650 650 110 ""    :libgcc))
   (:fadd       (:x 75  75  32  ""    :libgcc))
   (:fmul       (:x 65  65  26  ""    :libgcc))
   (:fma        (:x 140 140 58  ""    :libgcc))
   (:fdiv32     (:x 220 220 65  ""    :libgcc))
   (:fdiv64     (:x 780 780 140 ""    :libgcc))
   (:fsqrt32    (:x 240 240 70  ""    :libgcc))
   (:fsqrt64    (:x 820 820 150 ""    :libgcc))
   (:frcp       (:x 220 220 65  ""    :libgcc))
   (:fround     (:x 55  55  24  ""    :libgcc))
   (:fminmax    (:x 30  30  14  ""    :libgcc))
   (:fcmp       (:x 26  26  12  ""    :libgcc))
   (:fcvt       (:x 80  80  34  ""    :libgcc))
   (:cvt-i2f    (:x 65  65  28  ""    :libgcc))
   (:cvt-f2i    (:x 65  65  28  ""    :libgcc))
   (:mov-f2i    (:x 2   2   2   "ALU" :gcc))
   (:mov-i2f    (:x 2   2   2   "ALU" :gcc))))

(defun xstormy16-insn-cost (insn &optional (model 'xstormy16-gcc))
  "-> the cost-entry of Xstormy16 instruction INSN (an insn-info or its name)
   under MODEL (default XSTORMY16-GCC; GENERIC-CPU also supported), and the
   kind it is priced as; nil when INSN has no semantics."
  (let ((i (if (symbolp insn) (find-insn 'xstormy16 insn) insn)))
    (when (and i (insn-body i))
      (let ((*isa-context* (insn-isa i)))
        (cost-sem-entry (insn-body i) model (insn-isa i) i)))))

(defun xstormy16-insn-cost-units (insn &optional (model 'xstormy16-gcc))
  "INSN's price as the matcher sums it (COST-UNITS); nil without semantics."
  (cost-units (xstormy16-insn-cost insn model)))
