;;;; cost.lisp - eBPF GCC-derived 64-bit JIT/VM cost model and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Derived from GCC gcc/config/bpf/bpf.cc and bpf.md [GCC16] *(unverified)*:
;;;; 64-bit JIT/VM ISA with guarded divide, locked atomics and soft-float helpers.

(in-package :isa.bpf)

(defarchcost ebpf-gcc :isa :bpf :src :gcc-rtx
  :doc "eBPF 64-bit JIT/VM ISA cost profile derived from GCC bpf.cc/bpf.md ([GCC16] *(unverified)*)"
  :props (:source "gcc/config/bpf/bpf.cc, bpf.md" :issue-width 2 :jit-vm t
          :ports ("ALU" "MUL" "DIV" "LSU" "BR" "HELPER"))
  :soft-float (16 20 40 64 44 72 14 10 "HELPER")
  :rows
  (((:alu :shift :setcc :bitmanip) 1 0.5 "ALU")
   ((:select :carry :mov-f2i :mov-i2f) 1 0.5 "ALU" :gcc-est)
   (:mul 3 1 "MUL") (:mulh 4 1 2 "MUL" :gcc-est)
   (:div32 12 6 3 "DIV") (:div64 16 10 3 "DIV")
   (:bitcnt 3 1 3 "ALU" :gcc-est) (:bitdeposit 4 2 3 "ALU" :gcc-est) (:crc 8 4 4 "ALU" :gcc-est)
   (:branch 1 0.5 "BR") (:load 4 0.5 "LSU") (:store 1 0.5 "LSU")
   (:atomic 14 14 6 "LSU") (:fence 12 12 2 "LSU" :gcc-est)
   (:pause 10 10 "ALU" :gcc-est) (:timestamp 25 25 8 "HELPER" :gcc-est)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun bpf-insn-cost (isa instruction &optional (model 'ebpf-gcc))
    "-> the cost entry of BPF INSTRUCTION in ISA under MODEL (default EBPF-GCC)."
    (let ((info (if (symbolp instruction) (find-insn isa instruction) instruction)))
      (cost-sem-entry (insn-body info) model isa info)))

  (defun bpf-insn-cost-units (isa instruction &optional (model 'ebpf-gcc))
    "-> the matcher cost units of BPF INSTRUCTION in ISA under MODEL."
    (cost-units (bpf-insn-cost isa instruction model))))
