;;;; cost.lisp - RV64 instruction cost pricing and GCC-derived RISC-V CPU cost model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Registers the declarative GCC-derived RISC-V cost model RV64-GCC via
;;;; DEFARCHCOST (without clobbering *COST-CPU*), modelling GCC's generic /
;;;; SiFive 7-series dual-issue RISC-V pipeline from gcc/config/riscv/riscv.cc,
;;;; generic.md and sifive-7.md [GCC16] *(unverified)*.
;;;;
;;;; RV64-INSN-COST and RV64-INSN-COST-UNITS derive classes from DEFRV bodies
;;;; via DERIVE-INSN-COST (src/core/cost/derive.lisp) and keep GENERIC-CPU as
;;;; their optional default so existing golden tests keep their generic-cpu
;;;; numbers, while (ARCH-COST-MODEL :rv64) returns 'RV64-GCC and callers may
;;;; pass 'RV64-GCC explicitly.

(in-package :isa.rv64)

(defarchcost rv64-gcc :isa :rv64 :unit :cycle
  :doc "Generic / SiFive 7-series dual-issue RISC-V core derived from GCC gcc/config/riscv/riscv.cc, generic.md and sifive-7.md [GCC16] *(unverified)*"
  :props (:source :gcc :gcc-backend "riscv" :gcc-tune "generic/sifive-7-series"
          :issue-width 2 :in-order t :load-use-latency 3 :mispredict 6
          :l1i-line 64 :l1d-line 64 :gpr-regs 32 :vector-regs 32
          :features ("rv64g" "zba" "zbb" "rvv"))
  :rows
  ((:alu        (:x 1   0.5  1 "ALU0 ALU1" :gcc))
   (:shift      (:x 1   0.5  1 "ALU0 ALU1" :gcc))
   (:mul        (:x 3   1.0  1 "MUL"       :gcc))
   (:mulh       (:x 3   1.0  1 "MUL"       :gcc))
   (:div32      (:x 20  20.0 1 "DIV"       :gcc))
   (:div64      (:x 36  36.0 1 "DIV"       :gcc))
   (:select     (:x 1   0.5  1 "ALU0 ALU1" :gcc))
   (:setcc      (:x 1   0.5  1 "ALU0 ALU1" :gcc))
   (:carry      (:x 1   0.5  1 "ALU0 ALU1" :gcc))
   (:bitcnt     (:x 1   0.5  1 "ALU0 ALU1" :gcc))
   (:bitmanip   (:x 1   0.5  1 "ALU0 ALU1" :gcc))
   (:bitdeposit (:x 2   1.0  1 "ALU0"      :gcc))
   (:branch     (:x 1   1.0  1 "BR"        :gcc))
   (:load       (:x 3   1.0  1 "LSU"       :gcc))
   (:store      (:x 1   1.0  1 "LSU"       :gcc))
   (:atomic     (:x 12  10.0 1 "LSU"       :gcc))
   (:fence      (:x 10  10.0 1 "SYS"       :gcc))
   (:pause      (:x 6   6.0  1 "SYS"       :gcc))
   (:timestamp  (:x 4   4.0  1 "SYS"       :gcc))
   (:crc        (:x 3   1.0  1 "ALU0"      :gcc))
   (:libm       (:x 20  14.0 16 "FPU"      :gcc))
   (:fadd       (:x 5   1.0  1 "FPU"       :gcc))
   (:fmul       (:x 5   1.0  1 "FPU"       :gcc))
   (:fma        (:x 7   1.0  1 "FPU"       :gcc))
   (:fdiv32     (:x 15  14.0 1 "FPDIV"     :gcc))
   (:fdiv64     (:x 28  27.0 1 "FPDIV"     :gcc))
   (:fsqrt32    (:x 15  14.0 1 "FPDIV"     :gcc))
   (:fsqrt64    (:x 28  27.0 1 "FPDIV"     :gcc))
   (:frcp       (:x 5   1.0  1 "FPU"       :gcc))
   (:fround     (:x 4   1.0  1 "FPU"       :gcc))
   (:fminmax    (:x 2   1.0  1 "FPU"       :gcc))
   (:fcmp       (:x 2   1.0  1 "FPU"       :gcc))
   (:fcvt       (:x 4   1.0  1 "FPU"       :gcc))
   (:cvt-i2f    (:x 5   1.0  1 "FPU"       :gcc))
   (:cvt-f2i    (:x 5   1.0  1 "FPU"       :gcc))
   (:mov-f2i    (:x 2   1.0  1 "FPU"       :gcc))
   (:mov-i2f    (:x 2   1.0  1 "FPU"       :gcc))
   ;; RISC-V Vector extension (RVV, 128-bit baseline VLEN)
   (:valu       (:x 2   1.0  1 "VPU"       :gcc))
   (:vcmp       (:x 2   1.0  1 "VPU"       :gcc))
   (:vshift     (:x 2   1.0  1 "VPU"       :gcc))
   (:vmul       (:x 4   1.0  1 "VPU"       :gcc))
   (:vmul32     (:x 4   1.0  1 "VPU"       :gcc))
   (:vmul64     (:x 5   2.0  1 "VPU"       :gcc))
   (:vshuf      (:x 3   1.0  1 "VPU"       :gcc))
   (:vperm      (:x 4   1.0  1 "VPU"       :gcc))
   (:vblend     (:x 2   1.0  1 "VPU"       :gcc))
   (:vselect    (:x 2   1.0  1 "VPU"       :gcc))
   (:vextract   (:x 3   1.0  1 "VPU"       :gcc))
   (:vinsert    (:x 3   1.0  1 "VPU"       :gcc))
   (:vwiden     (:x 3   1.0  1 "VPU"       :gcc))
   (:vhadd      (:x 4   2.0  1 "VPU"       :gcc))
   (:vcvt       (:x 4   1.0  1 "VPU"       :gcc))
   (:vbitcnt    (:x 3   1.0  1 "VPU"       :gcc))
   (:vload      (:x 5   1.0  1 "VLSU"      :gcc))
   (:vstore     (:x 2   1.0  1 "VLSU"      :gcc))
   (:vmaskload  (:x 6   2.0  1 "VLSU"      :gcc))
   (:vmaskstore (:x 3   2.0  1 "VLSU"      :gcc))))

(defun rv64-insn-cost (insn &optional (model 'generic-cpu))
  "-> the cost-entry of RV64 instruction INSN (an insn-info or its name) under
   MODEL, a model of kinds, and the kind it is priced as; nil when INSN has no
   semantics"
  (derive-insn-cost insn model :isa 'rv64 :syscall-exc-keys '(:ecall)))

(defun rv64-insn-cost-units (insn &optional (model 'generic-cpu))
  "INSN's price as the matcher sums it (COST-UNITS); nil without semantics"
  (derive-insn-cost-units insn model :isa 'rv64 :syscall-exc-keys '(:ecall)))
