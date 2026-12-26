;;;; cpubenchcbc.lisp - declarative CBC CPU backend micro-benchmark (interp, jit_cold, jit_warm).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One-line instantiation of DEFINE-CPU-BENCH from tests/rec/cpubench.lisp: all 5 workloads
;;;; (alu, pc_const, mem_copy, call_ind, vec_fp) are synthesized from isa.cbc DEFINSN + xcc.

(in-package :rec)

(defun cbcb-w64 (addr val)
  (declare (type u64 addr val))
  (isa.cbc::cbc-store 64 addr val)
  nil)

(defun cbcb-w8 (addr val)
  (declare (type u64 addr) (type u8 val))
  (isa.cbc::cbc-store 8 addr val)
  nil)

(defun cbcb-r8 (addr)
  (declare (type u64 addr))
  (wrap 8 (isa.cbc::cbc-load 8 addr)))

(defun cbcb-run (cpu stop max)
  (declare (type isa.cbc::cbc cpu) (type u64 stop) (type u32 max) (ignore stop))
  (isa.cbc::cbc-run cpu max))

(define-cpu-bench cbcb
  :guest-name "cbc"
  :isa isa.cbc::cbc
  :abi core::xcc
  :state-type isa.cbc::cbc
  :make-cpu isa.cbc::make-cbc
  :gpr-accessor isa.cbc::cbc-r
  :pc-accessor isa.cbc::cbc-pc
  :npc-accessor isa.cbc::cbc-npc
  :exc-accessor isa.cbc::cbc-exc
  :run-fn cbcb-run
  :rec-run-fn rec-run
  :code-write cbcb-w64
  :mem-write-u8 cbcb-w8
  :mem-read-u8 cbcb-r8
  :mem-write-ptr cbcb-w64
  :org #x10000
  :data #x80000
  :smoke-iters 200
  :warm-iters 5000000
  :mem-warm-iters 65536
  :expect-checksum-p t)

(define-entry main "main" ()
  (if (= (cbcb-run-all 0) 1) 0 1))

#-ctil (main)
