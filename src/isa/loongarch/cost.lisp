;;;; cost.lisp - LoongArch instruction cost pricing and GCC-derived LA464/LA664 CPU cost models.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Registers declarative GCC-derived LoongArch cost models via DEFARCHCOST
;;;; (without clobbering *COST-CPU*), modelling Loongson LA464 (3A5000, 4-wide
;;;; OoO) and LA664 (3A6000, 6-wide OoO) from GCC's
;;;; gcc/config/loongarch/loongarch-tune.h, la464.md and la664.md [GCC16]
;;;; *(unverified)*, including 128-bit LSX (:x) and 256-bit LASX (:y) vector
;;;; units.

(in-package :isa.loongarch)

(defarchcost loongarch-la464-gcc :isa :loongarch :unit :cycle :default nil
  :doc "Loongson LA464 (3A5000, 4-wide OoO, LSX/LASX) derived from GCC gcc/config/loongarch/loongarch-tune.h and la464.md [GCC16] *(unverified)*"
  :props (:source :gcc :gcc-backend "loongarch" :gcc-tune "la464"
          :issue-width 4 :in-order nil :load-use-latency 4 :mispredict 15
          :l1i-line 64 :l1d-line 64 :gpr-regs 32 :vector-regs 32
          :features ("la64" "fp" "lsx" "lasx" "crc"))
  :rows
  ((:alu        (:x 1   0.25 1 "ALU0 ALU1 ALU2 ALU3" :gcc))
   (:shift      (:x 1   0.25 1 "ALU0 ALU1 ALU2 ALU3" :gcc))
   (:mul        (:x 4   1.0  1 "ALU0"                :gcc))
   (:mulh       (:x 4   1.0  1 "ALU0"                :gcc))
   (:div32      (:x 12  10.0 1 "DIV"                 :gcc))
   (:div64      (:x 22  20.0 1 "DIV"                 :gcc))
   (:select     (:x 1   0.5  1 "ALU0 ALU1"           :gcc))
   (:setcc      (:x 1   0.25 1 "ALU0 ALU1 ALU2 ALU3" :gcc))
   (:carry      (:x 1   0.25 1 "ALU0 ALU1 ALU2 ALU3" :gcc))
   (:bitcnt     (:x 1   0.5  1 "ALU0 ALU1"           :gcc))
   (:bitmanip   (:x 1   0.5  1 "ALU0 ALU1"           :gcc))
   (:bitdeposit (:x 1   0.5  1 "ALU0 ALU1"           :gcc))
   (:branch     (:x 1   0.5  1 "BR0 BR1"             :gcc))
   (:load       (:x 4   0.5  1 "MEM0 MEM1"           :gcc))
   (:store      (:x 1   0.5  1 "MEM0 MEM1"           :gcc))
   (:atomic     (:x 16  12.0 2 "MEM0"                :gcc))
   (:fence      (:x 10  10.0 1 "MEM0"                :gcc))
   (:pause      (:x 8   8.0  1 "SYS"                 :gcc))
   (:timestamp  (:x 4   2.0  1 "SYS"                 :gcc))
   (:crc        (:x 2   1.0  1 "ALU0"                :gcc))
   (:libm       (:x 18  12.0 16 "FPU0"               :gcc))
   (:fadd       (:x 4   0.5  1 "FPU0 FPU1"           :gcc) (:y 4  0.5  1 "FPU0 FPU1" :gcc))
   (:fmul       (:x 4   0.5  1 "FPU0 FPU1"           :gcc) (:y 4  0.5  1 "FPU0 FPU1" :gcc))
   (:fma        (:x 5   0.5  1 "FPU0 FPU1"           :gcc) (:y 5  0.5  1 "FPU0 FPU1" :gcc))
   (:fdiv32     (:x 12  6.0  1 "FPU0 FPU1"           :gcc) (:y 14 8.0  1 "FPU0 FPU1" :gcc))
   (:fdiv64     (:x 20  10.0 1 "FPU0 FPU1"           :gcc) (:y 22 14.0 1 "FPU0 FPU1" :gcc))
   (:fsqrt32    (:x 12  6.0  1 "FPU0 FPU1"           :gcc) (:y 14 8.0  1 "FPU0 FPU1" :gcc))
   (:fsqrt64    (:x 20  10.0 1 "FPU0 FPU1"           :gcc) (:y 22 14.0 1 "FPU0 FPU1" :gcc))
   (:frcp       (:x 4   0.5  1 "FPU0 FPU1"           :gcc) (:y 4  0.5  1 "FPU0 FPU1" :gcc))
   (:fround     (:x 4   0.5  1 "FPU0 FPU1"           :gcc) (:y 4  0.5  1 "FPU0 FPU1" :gcc))
   (:fminmax    (:x 2   0.5  1 "FPU0 FPU1"           :gcc) (:y 2  0.5  1 "FPU0 FPU1" :gcc))
   (:fcmp       (:x 3   0.5  1 "FPU0 FPU1"           :gcc) (:y 3  0.5  1 "FPU0 FPU1" :gcc))
   (:fcvt       (:x 4   0.5  1 "FPU0 FPU1"           :gcc) (:y 4  0.5  1 "FPU0 FPU1" :gcc))
   (:cvt-i2f    (:x 4   0.5  1 "FPU0 FPU1"           :gcc))
   (:cvt-f2i    (:x 4   0.5  1 "FPU0 FPU1"           :gcc))
   (:mov-f2i    (:x 4   1.0  1 "FPU0"                :gcc))
   (:mov-i2f    (:x 4   1.0  1 "FPU0"                :gcc))
   ;; LSX (128-bit :x) and LASX (256-bit :y) vector units
   (:valu       (:x 1   0.5  1 "FPU0 FPU1"           :gcc) (:y 1  0.5  1 "FPU0 FPU1" :gcc))
   (:vcmp       (:x 1   0.5  1 "FPU0 FPU1"           :gcc) (:y 1  0.5  1 "FPU0 FPU1" :gcc))
   (:vshift     (:x 1   0.5  1 "FPU0 FPU1"           :gcc) (:y 1  0.5  1 "FPU0 FPU1" :gcc))
   (:vmul       (:x 4   0.5  1 "FPU0 FPU1"           :gcc) (:y 4  0.5  1 "FPU0 FPU1" :gcc))
   (:vmul32     (:x 4   0.5  1 "FPU0 FPU1"           :gcc) (:y 4  0.5  1 "FPU0 FPU1" :gcc))
   (:vmul64     (:x 5   1.0  1 "FPU0 FPU1"           :gcc) (:y 5  1.0  1 "FPU0 FPU1" :gcc))
   (:vshuf      (:x 2   0.5  1 "FPU0 FPU1"           :gcc) (:y 2  0.5  1 "FPU0 FPU1" :gcc))
   (:vperm      (:x 3   1.0  1 "FPU0"                :gcc) (:y 4  1.0  1 "FPU0"      :gcc))
   (:vblend     (:x 1   0.5  1 "FPU0 FPU1"           :gcc) (:y 1  0.5  1 "FPU0 FPU1" :gcc))
   (:vselect    (:x 2   0.5  1 "FPU0 FPU1"           :gcc) (:y 2  0.5  1 "FPU0 FPU1" :gcc))
   (:vextract   (:x 4   1.0  1 "FPU0"                :gcc) (:y 4  1.0  1 "FPU0"      :gcc))
   (:vinsert    (:x 4   1.0  1 "FPU0"                :gcc) (:y 4  1.0  1 "FPU0"      :gcc))
   (:vwiden     (:x 2   0.5  1 "FPU0 FPU1"           :gcc) (:y 2  0.5  1 "FPU0 FPU1" :gcc))
   (:vhadd      (:x 3   1.0  1 "FPU0 FPU1"           :gcc) (:y 3  1.0  1 "FPU0 FPU1" :gcc))
   (:vcvt       (:x 4   0.5  1 "FPU0 FPU1"           :gcc) (:y 4  0.5  1 "FPU0 FPU1" :gcc))
   (:vbitcnt    (:x 2   0.5  1 "FPU0 FPU1"           :gcc) (:y 2  0.5  1 "FPU0 FPU1" :gcc))
   (:vload      (:x 5   0.5  1 "MEM0 MEM1"           :gcc) (:y 5  0.5  1 "MEM0 MEM1" :gcc))
   (:vstore     (:x 1   0.5  1 "MEM0 MEM1"           :gcc) (:y 1  1.0  1 "MEM0 MEM1" :gcc))))

(defarchcost loongarch-la664-gcc :isa :loongarch :unit :cycle :default t
  :doc "Loongson LA664 (3A6000, 6-wide OoO, LSX/LASX) derived from GCC gcc/config/loongarch/loongarch-tune.h and la664.md [GCC16] *(unverified)*"
  :props (:source :gcc :gcc-backend "loongarch" :gcc-tune "la664"
          :issue-width 6 :in-order nil :load-use-latency 4 :mispredict 14
          :l1i-line 64 :l1d-line 64 :gpr-regs 32 :vector-regs 32
          :features ("la64" "fp" "lsx" "lasx" "crc" "lamcas" "frecipe"))
  :rows
  ((:alu        (:x 1   0.25 1 "ALU0 ALU1 ALU2 ALU3" :gcc))
   (:shift      (:x 1   0.25 1 "ALU0 ALU1 ALU2 ALU3" :gcc))
   (:mul        (:x 3   0.5  1 "ALU0 ALU1"           :gcc))
   (:mulh       (:x 3   0.5  1 "ALU0 ALU1"           :gcc))
   (:div32      (:x 10  7.0  1 "DIV"                 :gcc))
   (:div64      (:x 16  12.0 1 "DIV"                 :gcc))
   (:select     (:x 1   0.25 1 "ALU0 ALU1 ALU2 ALU3" :gcc))
   (:setcc      (:x 1   0.25 1 "ALU0 ALU1 ALU2 ALU3" :gcc))
   (:carry      (:x 1   0.25 1 "ALU0 ALU1 ALU2 ALU3" :gcc))
   (:bitcnt     (:x 1   0.5  1 "ALU0 ALU1"           :gcc))
   (:bitmanip   (:x 1   0.25 1 "ALU0 ALU1 ALU2 ALU3" :gcc))
   (:bitdeposit (:x 1   0.5  1 "ALU0 ALU1"           :gcc))
   (:branch     (:x 1   0.5  1 "BR0 BR1"             :gcc))
   (:load       (:x 4   0.5  1 "LD0 LD1"             :gcc))
   (:store      (:x 1   0.5  1 "ST0 ST1"             :gcc))
   (:atomic     (:x 14  10.0 2 "LD0"                 :gcc))
   (:fence      (:x 9   9.0  1 "LD0"                 :gcc))
   (:pause      (:x 8   8.0  1 "SYS"                 :gcc))
   (:timestamp  (:x 4   2.0  1 "SYS"                 :gcc))
   (:crc        (:x 2   0.5  1 "ALU0 ALU1"           :gcc))
   (:libm       (:x 16  10.0 16 "FPU0"               :gcc))
   (:fadd       (:x 3   0.5  1 "FPU0 FPU1"           :gcc) (:y 3  0.5  1 "FPU0 FPU1" :gcc))
   (:fmul       (:x 4   0.5  1 "FPU0 FPU1"           :gcc) (:y 4  0.5  1 "FPU0 FPU1" :gcc))
   (:fma        (:x 4   0.5  1 "FPU0 FPU1"           :gcc) (:y 4  0.5  1 "FPU0 FPU1" :gcc))
   (:fdiv32     (:x 10  5.0  1 "FPU0 FPU1"           :gcc) (:y 12 6.0  1 "FPU0 FPU1" :gcc))
   (:fdiv64     (:x 16  8.0  1 "FPU0 FPU1"           :gcc) (:y 18 10.0 1 "FPU0 FPU1" :gcc))
   (:fsqrt32    (:x 10  5.0  1 "FPU0 FPU1"           :gcc) (:y 12 6.0  1 "FPU0 FPU1" :gcc))
   (:fsqrt64    (:x 16  8.0  1 "FPU0 FPU1"           :gcc) (:y 18 10.0 1 "FPU0 FPU1" :gcc))
   (:frcp       (:x 3   0.5  1 "FPU0 FPU1"           :gcc) (:y 3  0.5  1 "FPU0 FPU1" :gcc))
   (:fround     (:x 3   0.5  1 "FPU0 FPU1"           :gcc) (:y 3  0.5  1 "FPU0 FPU1" :gcc))
   (:fminmax    (:x 2   0.5  1 "FPU0 FPU1"           :gcc) (:y 2  0.5  1 "FPU0 FPU1" :gcc))
   (:fcmp       (:x 2   0.5  1 "FPU0 FPU1"           :gcc) (:y 2  0.5  1 "FPU0 FPU1" :gcc))
   (:fcvt       (:x 3   0.5  1 "FPU0 FPU1"           :gcc) (:y 3  0.5  1 "FPU0 FPU1" :gcc))
   (:cvt-i2f    (:x 4   0.5  1 "FPU0 FPU1"           :gcc))
   (:cvt-f2i    (:x 4   0.5  1 "FPU0 FPU1"           :gcc))
   (:mov-f2i    (:x 3   0.5  1 "FPU0 FPU1"           :gcc))
   (:mov-i2f    (:x 3   0.5  1 "FPU0 FPU1"           :gcc))
   ;; LSX (128-bit :x) and LASX (256-bit :y) vector units
   (:valu       (:x 1   0.5  1 "FPU0 FPU1"           :gcc) (:y 1  0.5  1 "FPU0 FPU1" :gcc))
   (:vcmp       (:x 1   0.5  1 "FPU0 FPU1"           :gcc) (:y 1  0.5  1 "FPU0 FPU1" :gcc))
   (:vshift     (:x 1   0.5  1 "FPU0 FPU1"           :gcc) (:y 1  0.5  1 "FPU0 FPU1" :gcc))
   (:vmul       (:x 4   0.5  1 "FPU0 FPU1"           :gcc) (:y 4  0.5  1 "FPU0 FPU1" :gcc))
   (:vmul32     (:x 4   0.5  1 "FPU0 FPU1"           :gcc) (:y 4  0.5  1 "FPU0 FPU1" :gcc))
   (:vmul64     (:x 4   0.5  1 "FPU0 FPU1"           :gcc) (:y 4  0.5  1 "FPU0 FPU1" :gcc))
   (:vshuf      (:x 2   0.5  1 "FPU0 FPU1"           :gcc) (:y 2  0.5  1 "FPU0 FPU1" :gcc))
   (:vperm      (:x 3   0.5  1 "FPU0 FPU1"           :gcc) (:y 3  1.0  1 "FPU0 FPU1" :gcc))
   (:vblend     (:x 1   0.5  1 "FPU0 FPU1"           :gcc) (:y 1  0.5  1 "FPU0 FPU1" :gcc))
   (:vselect    (:x 2   0.5  1 "FPU0 FPU1"           :gcc) (:y 2  0.5  1 "FPU0 FPU1" :gcc))
   (:vextract   (:x 3   0.5  1 "FPU0 FPU1"           :gcc) (:y 3  0.5  1 "FPU0 FPU1" :gcc))
   (:vinsert    (:x 3   0.5  1 "FPU0 FPU1"           :gcc) (:y 3  0.5  1 "FPU0 FPU1" :gcc))
   (:vwiden     (:x 2   0.5  1 "FPU0 FPU1"           :gcc) (:y 2  0.5  1 "FPU0 FPU1" :gcc))
   (:vhadd      (:x 3   0.5  1 "FPU0 FPU1"           :gcc) (:y 3  0.5  1 "FPU0 FPU1" :gcc))
   (:vcvt       (:x 3   0.5  1 "FPU0 FPU1"           :gcc) (:y 3  0.5  1 "FPU0 FPU1" :gcc))
   (:vbitcnt    (:x 2   0.5  1 "FPU0 FPU1"           :gcc) (:y 2  0.5  1 "FPU0 FPU1" :gcc))
   (:vload      (:x 5   0.5  1 "LD0 LD1"             :gcc) (:y 5  0.5  1 "LD0 LD1"   :gcc))
   (:vstore     (:x 1   0.5  1 "ST0 ST1"             :gcc) (:y 1  0.5  1 "ST0 ST1"   :gcc))))

(defun loongarch-insn-cost (insn &optional (model 'loongarch-la664-gcc))
  "-> the cost-entry of LoongArch instruction INSN (an insn-info or its name) under
   MODEL (default LOONGARCH-LA664-GCC), and the kind it is priced as; nil without semantics"
  (let ((i (if (symbolp insn) (find-insn 'loongarch insn) insn)))
    (when (and i (insn-body i))
      (cost-sem-entry (insn-body i) model nil i))))

(defun loongarch-insn-cost-units (insn &optional (model 'loongarch-la664-gcc))
  "INSN's price as the matcher sums it (COST-UNITS); nil without semantics"
  (cost-units (loongarch-insn-cost insn model)))

(defun la-insn-cost (insn &optional (model 'loongarch-la664-gcc))
  "Alias for LOONGARCH-INSN-COST."
  (loongarch-insn-cost insn model))

(defun la-insn-cost-units (insn &optional (model 'loongarch-la664-gcc))
  "Alias for LOONGARCH-INSN-COST-UNITS."
  (loongarch-insn-cost-units insn model))
