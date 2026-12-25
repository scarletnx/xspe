;;;; cost.lisp - Hitachi/Renesas H8/300 family GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declarative cycle cost model for the Hitachi/Renesas H8/300H / H8S / H8SX
;;;; 16/32-bit big-endian CISC MCU family, derived from GCC's machine
;;;; description gcc/config/h8300/h8300.cc (h8300_rtx_costs) and h8300.md
;;;; [GCC16] *(unverified: recalled from GCC h8300 backend tables)*.
;;;;
;;;; Key timings (H8S/H8SX representative pipeline): 1-cycle register ALU/carry/
;;;; bit/shift ops, 2-cycle memory loads/stores and taken branches, hardware
;;;; MULXU/MULXS (~4 cycles) and DIVXU/DIVXS (~20 cycles), and libgcc
;;;; soft-float. Uses DEFARCHCOST so *COST-CPU* is never overwritten.

(in-package :isa.h8300)

(defarchcost h8300-gcc :isa :h8300 :unit :cycle
  :doc "Hitachi/Renesas H8/300H / H8S / H8SX CISC MCU GCC cost model [GCC16] *(unverified)*"
  :props (:gcc-backend "h8300"
          :word-bits 32
          :gpr-regs 8
          :vector-regs 0
          :dispatch 1
          :issue-width 1
          :pipeline :in-order-cisc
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
   (:mulh       (:x 6   6   1   "MUL" :gcc))
   (:div32      (:x 20  20  1   "DIV" :gcc))
   (:div64      (:x 220 220 65  ""    :libgcc))
   (:select     (:x 3   3   2   "ALU" :gcc))
   (:setcc      (:x 2   2   2   "ALU" :gcc))
   (:carry      (:x 1   1   1   "ALU" :gcc))
   (:bitcnt     (:x 22  22  14  ""    :libgcc))
   (:bitmanip   (:x 1   1   1   "ALU" :gcc))
   (:bitdeposit (:x 12  12  8   "ALU" :gcc))
   (:branch     (:x 2   2   1   "BR"  :gcc))
   (:load       (:x 2   2   1   "LSU" :gcc))
   (:store      (:x 2   2   1   "LSU" :gcc))
   (:atomic     (:x 4   4   1   "LSU" :gcc))
   (:fence      (:x 1   1   1   "ALU" :gcc))
   (:pause      (:x 2   2   1   "ALU" :gcc))
   (:timestamp  (:x 2   2   1   "LSU" :gcc))
   (:crc        (:x 18  18  12  ""    :libgcc))
   (:libm       (:x 420 420 110 ""    :libgcc))
   (:fadd       (:x 48  48  32  ""    :libgcc))
   (:fmul       (:x 42  42  26  ""    :libgcc))
   (:fma        (:x 90  90  58  ""    :libgcc))
   (:fdiv32     (:x 115 115 60  ""    :libgcc))
   (:fdiv64     (:x 340 340 135 ""    :libgcc))
   (:fsqrt32    (:x 130 130 68  ""    :libgcc))
   (:fsqrt64    (:x 370 370 145 ""    :libgcc))
   (:frcp       (:x 115 115 60  ""    :libgcc))
   (:fround     (:x 38  38  24  ""    :libgcc))
   (:fminmax    (:x 20  20  14  ""    :libgcc))
   (:fcmp       (:x 22  22  14  ""    :libgcc))
   (:fcvt       (:x 48  48  30  ""    :libgcc))
   (:cvt-i2f    (:x 42  42  26  ""    :libgcc))
   (:cvt-f2i    (:x 42  42  26  ""    :libgcc))
   (:mov-f2i    (:x 1   1   1   "ALU" :gcc))
   (:mov-i2f    (:x 1   1   1   "ALU" :gcc))))

(defun h8300-find-insn (insn &optional isa)
  "Resolve INSN (an insn-info or symbol) across ISA or all loaded H8/300 models."
  (if (symbolp insn)
      (if isa
          (let ((target (if (keywordp isa) (h8300-model-isa isa) isa)))
            (find insn (isa-insn-list target) :key #'insn-name))
          (loop for m in (h8300-models)
                for found = (find insn (isa-insn-list (h8300-model-isa m)) :key #'insn-name)
                when found return found))
      insn))

(defun h8300-insn-cost (insn &optional (model 'h8300-gcc) isa)
  "-> the cost-entry of H8/300 instruction INSN (an insn-info or its name) under
   MODEL (default H8300-GCC; GENERIC-CPU also supported), and the kind it is
   priced as; nil when INSN has no semantics."
  (let ((i (h8300-find-insn insn isa)))
    (when (and i (insn-body i))
      (let ((*isa-context* (insn-isa i)))
        (cost-sem-entry (insn-body i) model (insn-isa i) i)))))

(defun h8300-insn-cost-units (insn &optional (model 'h8300-gcc) isa)
  "INSN's price as the matcher sums it (COST-UNITS); nil without semantics."
  (cost-units (h8300-insn-cost insn model isa)))
