;;;; cost.lisp - Renesas RX GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declarative cycle cost model for the Renesas RX 32-bit CISC MCU pipeline
;;;; (RXv1/RXv2/RXv3 with hardware IEEE 754 single-precision FPU), derived from
;;;; GCC's machine description gcc/config/rx/rx.cc (rx_rtx_costs) and rx.md
;;;; 5-stage pipeline DFA [GCC16] *(unverified: recalled from GCC rx backend)*.
;;;;
;;;; Key timings: 1-cycle ALU/shift/MUL/FCMP/STZ/SCCnd, 2-cycle load-to-use
;;;; (1-cycle pipelined throughput), 3-cycle taken branch, 4-cycle pipelined
;;;; FADD/FMUL, 16-cycle FDIV/FSQRT, 18-cycle integer DIV, and libgcc
;;;; soft-double (RXv1/RXv2). Uses DEFARCHCOST so *COST-CPU* is never overwritten.

(in-package :isa.rx)

(defarchcost rx-gcc :isa :rx :unit :cycle
  :doc "Renesas RX 32-bit 5-stage pipeline with hardware SP FPU GCC cost model [GCC16] *(unverified)*"
  :props (:gcc-backend "rx"
          :word-bits 32
          :gpr-regs 16
          :vector-regs 0
          :dispatch 1
          :issue-width 1
          :pipeline :in-order-5stage
          :load-use-latency 2
          :taken-branch-penalty 2
          :mispredict 2
          :has-hw-mul t
          :has-hw-div t
          :has-fpu :single
          :soft-float nil
          :ports ("ALU" "MUL" "DIV" "FPU" "LSU" "BR"))
  :rows
  ((:alu        (:x 1   1   1   "ALU" :gcc))
   (:shift      (:x 1   1   1   "ALU" :gcc))
   (:mul        (:x 1   1   1   "MUL" :gcc))
   (:mulh       (:x 2   2   1   "MUL" :gcc))
   (:div32      (:x 18  18  1   "DIV" :gcc))
   (:div64      (:x 140 140 45  ""    :libgcc))
   (:select     (:x 1   1   1   "ALU" :gcc))
   (:setcc      (:x 1   1   1   "ALU" :gcc))
   (:carry      (:x 1   1   1   "ALU" :gcc))
   (:bitcnt     (:x 12  12  8   ""    :libgcc))
   (:bitmanip   (:x 1   1   1   "ALU" :gcc))
   (:bitdeposit (:x 3   3   3   "ALU" :gcc))
   (:branch     (:x 3   1   1   "BR"  :gcc))
   (:load       (:x 2   1   1   "LSU" :gcc))
   (:store      (:x 1   1   1   "LSU" :gcc))
   (:atomic     (:x 3   3   1   "LSU" :gcc))
   (:fence      (:x 1   1   1   "ALU" :gcc))
   (:pause      (:x 2   2   1   "ALU" :gcc))
   (:timestamp  (:x 2   1   1   "LSU" :gcc))
   (:crc        (:x 14  14  10  ""    :libgcc))
   (:libm       (:x 90  90  35  ""    :libgcc))
   (:fadd       (:x 4   1   1   "FPU" :gcc))
   (:fmul       (:x 4   1   1   "FPU" :gcc))
   (:fma        (:x 8   2   2   "FPU" :gcc))
   (:fdiv32     (:x 16  16  1   "FPU" :gcc))
   (:fdiv64     (:x 220 220 95  ""    :libgcc))
   (:fsqrt32    (:x 16  16  1   "FPU" :gcc))
   (:fsqrt64    (:x 240 240 105 ""    :libgcc))
   (:frcp       (:x 16  16  1   "FPU" :gcc))
   (:fround     (:x 2   1   1   "FPU" :gcc))
   (:fminmax    (:x 4   2   2   "FPU" :gcc))
   (:fcmp       (:x 1   1   1   "FPU" :gcc))
   (:fcvt       (:x 30  30  18  ""    :libgcc))
   (:cvt-i2f    (:x 2   1   1   "FPU" :gcc))
   (:cvt-f2i    (:x 2   1   1   "FPU" :gcc))
   (:mov-f2i    (:x 1   1   1   "ALU" :gcc))
   (:mov-i2f    (:x 1   1   1   "ALU" :gcc))))

(defun rx-find-insn (insn &optional isa)
  "Resolve INSN (an insn-info or symbol) across ISA or all loaded RX models."
  (if (symbolp insn)
      (if isa
          (let ((target (if (keywordp isa) (rx-model-isa isa) isa)))
            (find insn (isa-insn-list target) :key #'insn-name))
          (loop for m in (rx-models)
                for found = (find insn (isa-insn-list (rx-model-isa m)) :key #'insn-name)
                when found return found))
      insn))

(defun rx-insn-cost (insn &optional (model 'rx-gcc) isa)
  "-> the cost-entry of RX instruction INSN (an insn-info or its name) under
   MODEL (default RX-GCC; GENERIC-CPU also supported), and the kind it is
   priced as; nil when INSN has no semantics."
  (let ((i (rx-find-insn insn isa)))
    (when (and i (insn-body i))
      (let ((*isa-context* (insn-isa i)))
        (cost-sem-entry (insn-body i) model (insn-isa i) i)))))

(defun rx-insn-cost-units (insn &optional (model 'rx-gcc) isa)
  "INSN's price as the matcher sums it (COST-UNITS); nil without semantics."
  (cost-units (rx-insn-cost insn model isa)))
