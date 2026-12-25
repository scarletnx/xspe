;;;; cost.lisp - SPARC instruction cost pricing and GCC-derived UltraSPARC CPU cost model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Registers the declarative GCC-derived SPARC cost model SPARC-ULTRASPARC-GCC
;;;; via DEFARCHCOST (without clobbering *COST-CPU*), modelling a 64-bit
;;;; UltraSPARC III / T4-class superscalar pipeline from GCC's
;;;; gcc/config/sparc/sparc.cc, ultra1_2.md, ultra3.md and niagara4.md [GCC16]
;;;; *(unverified)*.

(in-package :isa.sparc)

(defarchcost sparc-ultrasparc-gcc :isa :sparc :unit :cycle
  :doc "UltraSPARC III / T4-class 4-wide superscalar SPARC v9 core derived from GCC gcc/config/sparc/sparc.cc, ultra1_2.md, ultra3.md and niagara4.md [GCC16] *(unverified)*"
  :props (:source :gcc :gcc-backend "sparc" :gcc-tune "ultrasparc3/niagara4"
          :issue-width 4 :in-order t :load-use-latency 3 :mispredict 9
          :l1i-line 32 :l1d-line 64 :gpr-regs 32 :vector-regs 32
          :features ("v9" "vis" "popc"))
  :rows
  ((:alu        (:x 1   0.5  1 "IEU0 IEU1" :gcc))
   (:shift      (:x 1   1.0  1 "IEU0"      :gcc))
   (:mul        (:x 6   4.0  1 "IMUL"      :gcc))
   (:mulh       (:x 6   4.0  1 "IMUL"      :gcc))
   (:div32      (:x 37  37.0 1 "IDIV"      :gcc))
   (:div64      (:x 69  69.0 1 "IDIV"      :gcc))
   (:select     (:x 1   1.0  1 "IEU1"      :gcc))
   (:setcc      (:x 1   0.5  1 "IEU0 IEU1" :gcc))
   (:carry      (:x 1   1.0  1 "IEU1"      :gcc))
   (:bitcnt     (:x 3   1.0  1 "IEU0"      :gcc))
   (:bitmanip   (:x 1   1.0  1 "IEU0"      :gcc))
   (:bitdeposit (:x 2   1.0  1 "IEU0"      :gcc))
   (:branch     (:x 1   1.0  1 "BR"        :gcc))
   (:load       (:x 3   1.0  1 "LSU"       :gcc))
   (:store      (:x 1   1.0  1 "LSU"       :gcc))
   (:atomic     (:x 20  16.0 2 "LSU"       :gcc))
   (:fence      (:x 10  10.0 1 "LSU"       :gcc))
   (:pause      (:x 8   8.0  1 "SYS"       :gcc))
   (:timestamp  (:x 4   4.0  1 "SYS"       :gcc))
   (:crc        (:x 4   2.0  1 "IEU0"      :gcc))
   (:libm       (:x 22  16.0 16 "FPA"      :gcc))
   (:fadd       (:x 4   1.0  1 "FPA"       :gcc))
   (:fmul       (:x 4   1.0  1 "FPM"       :gcc))
   (:fma        (:x 8   2.0  2 "FPA FPM"   :gcc))
   (:fdiv32     (:x 17  17.0 1 "FPDIV"     :gcc))
   (:fdiv64     (:x 20  20.0 1 "FPDIV"     :gcc))
   (:fsqrt32    (:x 20  20.0 1 "FPDIV"     :gcc))
   (:fsqrt64    (:x 29  29.0 1 "FPDIV"     :gcc))
   (:frcp       (:x 5   2.0  1 "FPA"       :gcc))
   (:fround     (:x 4   1.0  1 "FPA"       :gcc))
   (:fminmax    (:x 4   1.0  1 "FPA"       :gcc))
   (:fcmp       (:x 3   1.0  1 "FPA"       :gcc))
   (:fcvt       (:x 4   1.0  1 "FPA"       :gcc))
   (:cvt-i2f    (:x 4   1.0  1 "FPA"       :gcc))
   (:cvt-f2i    (:x 4   1.0  1 "FPA"       :gcc))
   (:mov-f2i    (:x 4   1.0  1 "LSU"       :gcc))
   (:mov-i2f    (:x 4   1.0  1 "LSU"       :gcc))
   ;; VIS 64-bit media SIMD on FPA/FPM
   (:valu       (:x 2   1.0  1 "FPA"       :gcc))
   (:vcmp       (:x 2   1.0  1 "FPA"       :gcc))
   (:vshift     (:x 2   1.0  1 "FPA"       :gcc))
   (:vmul       (:x 4   1.0  1 "FPM"       :gcc))
   (:vshuf      (:x 2   1.0  1 "FPM"       :gcc))
   (:vload      (:x 4   1.0  1 "LSU"       :gcc))
   (:vstore     (:x 1   1.0  1 "LSU"       :gcc))))

(defun sparc-insn-cost (insn &optional (model 'sparc-ultrasparc-gcc))
  "-> the cost-entry of SPARC instruction INSN (an insn-info or its name) under
   MODEL (default SPARC-ULTRASPARC-GCC), and the kind it is priced as; nil without semantics"
  (let ((i (if (symbolp insn) (find-insn 'sparc insn) insn)))
    (when (and i (insn-body i))
      (cost-sem-entry (insn-body i) model nil i))))

(defun sparc-insn-cost-units (insn &optional (model 'sparc-ultrasparc-gcc))
  "INSN's price as the matcher sums it (COST-UNITS); nil without semantics"
  (cost-units (sparc-insn-cost insn model)))
