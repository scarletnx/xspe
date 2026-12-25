;;;; cost.lisp - Ubicom IP2K GCC-derived CPU cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declarative cycle cost model for the Ubicom (Scenix) IP2022 / IP2022EXT
;;;; 8-bit data / 16-bit instruction Harvard RISC network processor, derived
;;;; from historical GCC gcc/config/ip2k/ip2k.c (ip2k_rtx_costs) and ip2k.md
;;;; (present through GCC 4.2 prior to removal in GCC 4.3)
;;;; *(unverified: recalled from historical GCC ip2k backend tables)*.
;;;;
;;;; Key timings: 1-cycle 8-bit ALU/shift/bit/FR-access and 1-cycle 8x8->16
;;;; hardware MULU/MULS, 1-cycle not-taken skip / 2-cycle taken branch/call/ret
;;;; (pipeline flush), and multi-cycle 32/64-bit libgcc soft-div & soft-float.
;;;; Uses DEFARCHCOST so *COST-CPU* is never overwritten.

(in-package :isa.ip2k)

(defarchcost ip2k-gcc :isa :ip2k :unit :cycle
  :doc "Ubicom IP2022 8-bit Harvard RISC network processor historical GCC 4.2 cost model *(unverified)*"
  :props (:gcc-backend "ip2k"
          :gcc-version "4.2"
          :word-bits 8
          :gpr-regs 1
          :vector-regs 0
          :dispatch 1
          :issue-width 1
          :pipeline :in-order-3stage
          :load-use-latency 1
          :taken-branch-penalty 1
          :mispredict 1
          :has-hw-mul t
          :has-hw-div nil
          :has-fpu nil
          :soft-float t
          :ports ("ALU" "MUL" "LSU" "BR"))
  :rows
  ((:alu        (:x 1    1    1   "ALU" :gcc))
   (:shift      (:x 1    1    1   "ALU" :gcc))
   (:mul        (:x 1    1    1   "MUL" :gcc))
   (:mulh       (:x 1    1    1   "MUL" :gcc))
   (:div32      (:x 650  650  45  ""    :libgcc))
   (:div64      (:x 2000 2000 90  ""    :libgcc))
   (:select     (:x 3    3    2   "ALU" :gcc))
   (:setcc      (:x 2    2    2   "ALU" :gcc))
   (:carry      (:x 1    1    1   "ALU" :gcc))
   (:bitcnt     (:x 20   20   14  ""    :libgcc))
   (:bitmanip   (:x 1    1    1   "ALU" :gcc))
   (:bitdeposit (:x 24   24   16  ""    :libgcc))
   (:branch     (:x 2    2    1   "BR"  :gcc))
   (:load       (:x 1    1    1   "LSU" :gcc))
   (:store      (:x 1    1    1   "LSU" :gcc))
   (:atomic     (:x 2    2    1   "LSU" :gcc))
   (:fence      (:x 1    1    1   "ALU" :gcc))
   (:pause      (:x 1    1    1   "ALU" :gcc))
   (:timestamp  (:x 1    1    1   "LSU" :gcc))
   (:crc        (:x 12   12   10  "ALU" :gcc))
   (:libm       (:x 1400 1400 130 ""    :libgcc))
   (:fadd       (:x 140  140  48  ""    :libgcc))
   (:fmul       (:x 130  130  42  ""    :libgcc))
   (:fma        (:x 270  270  90  ""    :libgcc))
   (:fdiv32     (:x 480  480  100 ""    :libgcc))
   (:fdiv64     (:x 1600 1600 180 ""    :libgcc))
   (:fsqrt32    (:x 500  500  105 ""    :libgcc))
   (:fsqrt64    (:x 1700 1700 190 ""    :libgcc))
   (:frcp       (:x 480  480  100 ""    :libgcc))
   (:fround     (:x 90   90   35  ""    :libgcc))
   (:fminmax    (:x 55   55   24  ""    :libgcc))
   (:fcmp       (:x 45   45   20  ""    :libgcc))
   (:fcvt       (:x 160  160  50  ""    :libgcc))
   (:cvt-i2f    (:x 125  125  40  ""    :libgcc))
   (:cvt-f2i    (:x 125  125  40  ""    :libgcc))
   (:mov-f2i    (:x 4    4    4   "ALU" :gcc))
   (:mov-i2f    (:x 4    4    4   "ALU" :gcc))))

(defun ip2k-insn-cost (insn &optional (model 'ip2k-gcc))
  "-> the cost-entry of IP2K instruction INSN (an insn-info or its name) under
   MODEL (default IP2K-GCC; GENERIC-CPU also supported), and the kind it is
   priced as; nil when INSN has no semantics."
  (let ((i (if (symbolp insn)
               (or (find insn (isa-insn-list 'ip2k) :key #'insn-name)
                   (find (symbol-name insn) (isa-insn-list 'ip2k)
                         :key (lambda (x) (symbol-name (insn-name x)))
                         :test #'string=))
               insn)))
    (when (and i (insn-body i))
      (let ((*isa-context* (insn-isa i)))
        (cost-sem-entry (insn-body i) model (insn-isa i) i)))))

(defun ip2k-insn-cost-units (insn &optional (model 'ip2k-gcc))
  "INSN's price as the matcher sums it (COST-UNITS); nil without semantics."
  (cost-units (ip2k-insn-cost insn model)))
