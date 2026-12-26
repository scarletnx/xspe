;;;; cost.lisp - RV64 instruction cost pricing and GCC-derived RISC-V CPU cost model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Generic / SiFive 7-series dual-issue RISC-V core from GCC
;;;; gcc/config/riscv/riscv.cc, generic.md and sifive-7.md [GCC16] *(unverified)*.
;;;; RV64-INSN-COST derives classes via DERIVE-INSN-COST and keeps GENERIC-CPU
;;;; default so tests/golden/rv64_cost.out stays stable; (ARCH-COST-MODEL :rv64) -> RV64-GCC.

(in-package :isa.rv64)

(defarchcost rv64-gcc :isa :rv64
  :doc "Generic / SiFive 7-series dual-issue RISC-V core derived from GCC gcc/config/riscv/riscv.cc, generic.md and sifive-7.md [GCC16] *(unverified)*"
  :props (:source :gcc :gcc-backend "riscv" :gcc-tune "generic/sifive-7-series"
          :issue-width 2 :in-order t :load-use-latency 3 :mispredict 6
          :l1i-line 64 :l1d-line 64 :gpr-regs 32 :vector-regs 32
          :features ("rv64g" "zba" "zbb" "rvv"))
  :rows
  (((:alu :shift :select :setcc :carry :bitcnt :bitmanip) 1 0.5 "ALU0 ALU1")
   (:bitdeposit 2 1.0 "ALU0") (:crc 3 1.0 "ALU0") ((:mul :mulh) 3 1.0 "MUL")
   (:div32 20 20.0 "DIV") (:div64 36 36.0 "DIV") (:branch 1 1.0 "BR")
   (:load 3 1.0 "LSU") (:store 1 1.0 "LSU") (:atomic 12 10.0 "LSU")
   (:fence 10 10.0 "SYS") (:pause 6 6.0 "SYS") (:timestamp 4 4.0 "SYS") (:libm 20 14.0 16 "FPU")
   ((:fadd :fmul :frcp :cvt-i2f :cvt-f2i) 5 1.0 "FPU") (:fma 7 1.0 "FPU")
   ((:fround :fcvt) 4 1.0 "FPU") ((:fminmax :fcmp :mov-f2i :mov-i2f) 2 1.0 "FPU")
   ((:fdiv32 :fsqrt32) 15 14.0 "FPDIV") ((:fdiv64 :fsqrt64) 28 27.0 "FPDIV")
   ;; RISC-V Vector extension (RVV, 128-bit baseline VLEN)
   ((:valu :vcmp :vshift :vblend :vselect) 2 1.0 "VPU")
   ((:vshuf :vextract :vinsert :vwiden :vbitcnt) 3 1.0 "VPU")
   ((:vmul :vmul32 :vperm :vcvt) 4 1.0 "VPU") (:vhadd 4 2.0 "VPU") (:vmul64 5 2.0 "VPU")
   (:vload 5 1.0 "VLSU") (:vstore 2 1.0 "VLSU") (:vmaskload 6 2.0 "VLSU") (:vmaskstore 3 2.0 "VLSU")))

(defun rv64-insn-cost (insn &optional (model 'generic-cpu))
  "-> the cost-entry of RV64 instruction INSN (an insn-info or its name) under
   MODEL, a model of kinds, and the kind it is priced as; nil when INSN has no
   semantics"
  (derive-insn-cost insn model :isa 'rv64 :syscall-exc-keys '(:ecall)))

(defun rv64-insn-cost-units (insn &optional (model 'generic-cpu))
  "INSN's price as the matcher sums it (COST-UNITS); nil without semantics"
  (derive-insn-cost-units insn model :isa 'rv64 :syscall-exc-keys '(:ecall)))
