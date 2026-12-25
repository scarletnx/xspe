;;;; cost.lisp - eBPF GCC-derived 64-bit JIT/VM cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declarative cost profile derived from GCC gcc/config/bpf/bpf.cc and
;;;; bpf.md ([GCC16] *(unverified)*): eBPF 64-bit register-based JIT/VM ISA
;;;; mapped to native host instructions (fast 1-cycle ALU/shift/branch/bswap,
;;;; 3-cycle multiply, guarded native 32/64-bit divide, L1/stack loads and
;;;; stores, locked BPF_ATOMIC RMWs, and helper/soft-float call overheads).
;;;; Registered via DEFARCHCOST so the build's *COST-CPU* is never modified.

(in-package :isa.bpf)

(defarchcost ebpf-gcc :isa :bpf :unit :cycle
  :doc "eBPF 64-bit JIT/VM ISA cost profile derived from GCC bpf.cc/bpf.md ([GCC16] *(unverified)*)"
  :props (:source "gcc/config/bpf/bpf.cc, bpf.md"
          :issue-width 2
          :jit-vm t
          :ports ("ALU" "MUL" "DIV" "LSU" "BR" "HELPER"))
  :rows
  ((:alu (:x 1 0.5 1 "ALU" :gcc-rtx))
   (:shift (:x 1 0.5 1 "ALU" :gcc-rtx))
   (:mul (:x 3 1 1 "MUL" :gcc-rtx))
   (:mulh (:x 4 1 2 "MUL" :gcc-est))
   (:div32 (:x 12 6 3 "DIV" :gcc-rtx))
   (:div64 (:x 16 10 3 "DIV" :gcc-rtx))
   (:select (:x 1 0.5 1 "ALU" :gcc-est))
   (:setcc (:x 1 0.5 1 "ALU" :gcc-rtx))
   (:carry (:x 1 0.5 1 "ALU" :gcc-est))
   (:bitcnt (:x 3 1 3 "ALU" :gcc-est))
   (:bitmanip (:x 1 0.5 1 "ALU" :gcc-rtx))
   (:bitdeposit (:x 4 2 3 "ALU" :gcc-est))
   (:branch (:x 1 0.5 1 "BR" :gcc-rtx))
   (:load (:x 4 0.5 1 "LSU" :gcc-rtx))
   (:store (:x 1 0.5 1 "LSU" :gcc-rtx))
   (:atomic (:x 14 14 6 "LSU" :gcc-rtx))
   (:fence (:x 12 12 2 "LSU" :gcc-est))
   (:pause (:x 10 10 1 "ALU" :gcc-est))
   (:timestamp (:x 25 25 8 "HELPER" :gcc-est))
   (:crc (:x 8 4 4 "ALU" :gcc-est))
   (:libm (:x 24 16 12 "HELPER" :gcc-rtx))
   ;; eBPF has no hardware FP instructions (soft-float helper/subprog sequences)
   (:fadd (:x 16 12 10 "HELPER" :gcc-est))
   (:fmul (:x 20 14 12 "HELPER" :gcc-est))
   (:fma (:x 32 24 20 "HELPER" :gcc-est))
   (:fdiv32 (:x 40 32 24 "HELPER" :gcc-est))
   (:fdiv64 (:x 64 48 36 "HELPER" :gcc-est))
   (:fsqrt32 (:x 44 36 26 "HELPER" :gcc-est))
   (:fsqrt64 (:x 72 56 42 "HELPER" :gcc-est))
   (:frcp (:x 32 24 18 "HELPER" :gcc-est))
   (:fround (:x 14 10 8 "HELPER" :gcc-est))
   (:fminmax (:x 12 8 6 "HELPER" :gcc-est))
   (:fcmp (:x 10 8 6 "HELPER" :gcc-est))
   (:fcvt (:x 16 12 10 "HELPER" :gcc-est))
   (:cvt-i2f (:x 14 10 8 "HELPER" :gcc-est))
   (:cvt-f2i (:x 14 10 8 "HELPER" :gcc-est))
   (:mov-f2i (:x 1 0.5 1 "ALU" :gcc-est))
   (:mov-i2f (:x 1 0.5 1 "ALU" :gcc-est))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun bpf-insn-cost (isa instruction &optional (model 'ebpf-gcc))
    "-> the cost entry of BPF INSTRUCTION in ISA under MODEL (default EBPF-GCC)."
    (let ((info (if (symbolp instruction) (find-insn isa instruction) instruction)))
      (cost-sem-entry (insn-body info) model isa info)))

  (defun bpf-insn-cost-units (isa instruction &optional (model 'ebpf-gcc))
    "-> the matcher cost units of BPF INSTRUCTION in ISA under MODEL."
    (cost-units (bpf-insn-cost isa instruction model))))
