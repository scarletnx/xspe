;;;; cpubencha64.lisp - declarative A64 CPU backend micro-benchmark (interp, jit_cold, jit_warm).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One-line instantiation of DEFINE-CPU-BENCH from tests/rec/cpubench.lisp: all 5 workloads
;;;; (alu, pc_const, mem_copy, call_ind, vec_fp) are synthesized from isa.a64 DEFINSN + aapcs64.

(in-package :rec)

(defun a64b-init-mem ()
  (host-wmem-reserve 39)
  nil)

(define-cpu-bench a64b
  :guest-name "a64"
  :isa isa.a64::a64
  :abi core::aapcs64
  :state-type isa.a64::a64
  :make-cpu isa.a64::make-a64
  :gpr-accessor isa.a64::a64-x
  :pc-accessor isa.a64::a64-pc
  :npc-accessor isa.a64::a64-npc
  :exc-accessor isa.a64::a64-exc
  :fp-accessor isa.a64::a64-v
  :fp-count 32
  :run-fn isa.a64::a64-run
  :rec-run-fn rec-run
  :code-write host-wmem-write32
  :mem-write-u8 host-wmem-write8
  :mem-read-u8 host-wmem-read8
  :mem-write-ptr host-wmem-write64
  :org #x8000000
  :data #x9000000
  :smoke-iters 200
  :warm-iters 100000
  :init-mem-fn a64b-init-mem)

(define-entry main "main" ()
  (if (= (a64b-run-all 0) 1) 0 1))

#-ctil (main)
