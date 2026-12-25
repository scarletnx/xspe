;;;; cost.lisp - TI PRU GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declarative cycle cost model for the TI PRU-ICSS 32-bit deterministic
;;;; real-time RISC core (Rev 3), derived from GCC's machine description
;;;; gcc/config/pru/pru.cc (pru_rtx_costs) and pru.md [GCC16]
;;;; *(unverified: recalled from GCC pru backend tables)*.
;;;;
;;;; Key timings: non-pipelined deterministic 1-cycle ALU/shift/LMBD/branch
;;;; (zero branch penalty), 1-cycle 32x32 MAC via R28/R29 XFR, 2-cycle
;;;; LBBO/SBBO local SRAM access, and libgcc soft-div and soft-float.
;;;; Uses DEFARCHCOST so *COST-CPU* is never overwritten.

(in-package :isa.pru)

(defarchcost pru-gcc :isa :pru :unit :cycle
  :doc "TI PRU-ICSS 32-bit deterministic real-time RISC GCC cost model [GCC16] *(unverified)*"
  :props (:gcc-backend "pru"
          :word-bits 32
          :gpr-regs 32
          :vector-regs 0
          :dispatch 1
          :issue-width 1
          :pipeline :deterministic-nonpipelined
          :load-use-latency 2
          :taken-branch-penalty 0
          :mispredict 0
          :has-hw-mul t
          :has-hw-div nil
          :has-fpu nil
          :soft-float t
          :ports ("ALU" "MAC" "LSU" "XFR" "BR"))
  :rows
  ((:alu        (:x 1   1   1   "ALU" :gcc))
   (:shift      (:x 1   1   1   "ALU" :gcc))
   (:mul        (:x 1   1   1   "MAC" :gcc))
   (:mulh       (:x 2   2   2   "MAC" :gcc))
   (:div32      (:x 110 110 35  ""    :libgcc))
   (:div64      (:x 320 320 80  ""    :libgcc))
   (:select     (:x 2   2   2   "ALU" :gcc))
   (:setcc      (:x 2   2   2   "ALU" :gcc))
   (:carry      (:x 1   1   1   "ALU" :gcc))
   (:bitcnt     (:x 1   1   1   "ALU" :gcc))
   (:bitmanip   (:x 1   1   1   "ALU" :gcc))
   (:bitdeposit (:x 3   3   3   "ALU" :gcc))
   (:branch     (:x 1   1   1   "BR"  :gcc))
   (:load       (:x 2   2   1   "LSU" :gcc))
   (:store      (:x 2   2   1   "LSU" :gcc))
   (:atomic     (:x 1   1   1   "XFR" :gcc))
   (:fence      (:x 1   1   1   "ALU" :gcc))
   (:pause      (:x 1   1   1   "ALU" :gcc))
   (:timestamp  (:x 2   2   1   "LSU" :gcc))
   (:crc        (:x 16  16  12  ""    :libgcc))
   (:libm       (:x 350 350 100 ""    :libgcc))
   (:fadd       (:x 40  40  28  ""    :libgcc))
   (:fmul       (:x 32  32  22  ""    :libgcc))
   (:fma        (:x 72  72  50  ""    :libgcc))
   (:fdiv32     (:x 95  95  55  ""    :libgcc))
   (:fdiv64     (:x 260 260 120 ""    :libgcc))
   (:fsqrt32    (:x 105 105 60  ""    :libgcc))
   (:fsqrt64    (:x 280 280 130 ""    :libgcc))
   (:frcp       (:x 95  95  55  ""    :libgcc))
   (:fround     (:x 32  32  22  ""    :libgcc))
   (:fminmax    (:x 16  16  12  ""    :libgcc))
   (:fcmp       (:x 18  18  12  ""    :libgcc))
   (:fcvt       (:x 40  40  28  ""    :libgcc))
   (:cvt-i2f    (:x 34  34  22  ""    :libgcc))
   (:cvt-f2i    (:x 34  34  22  ""    :libgcc))
   (:mov-f2i    (:x 1   1   1   "ALU" :gcc))
   (:mov-i2f    (:x 1   1   1   "ALU" :gcc))))

(defun pru-insn-cost (insn &optional (model 'pru-gcc))
  "Return the core cost-entry of TI PRU instruction INSN under MODEL
   (default PRU-GCC; GENERIC-CPU also supported)."
  (let ((i (if (symbolp insn) (find-insn 'pru insn) insn)))
    (when (and i (insn-body i))
      (let ((*isa-context* (insn-isa i)))
        (cost-sem-entry (insn-body i) model 'pru i)))))

(defun pru-insn-cost-units (insn &optional (model 'pru-gcc))
  "Return integer cost units for TI PRU instruction INSN under MODEL."
  (let ((base (or (let ((e (pru-insn-cost insn model)))
                    (and e (cost-units e)))
                  1000)))
    (+ base 500)))
