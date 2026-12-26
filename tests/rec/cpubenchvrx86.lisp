;;;; cpubenchvrx86.lisp - declarative VR4300 -> x86-64 CPU micro-benchmark
;;;; (interp, jit_cold, jit_warm + PMU counters) across all 6 synthesized workloads.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

(defun vrx-w32 (addr val)
  (declare (type u64 addr) (type u32 val))
  (isa.mips::mips-bus-write32 (logand addr #x1FFFFFFF) val)
  nil)

(defun vrx-w8 (addr val)
  (declare (type u64 addr) (type u8 val))
  (mem-write 8 (logand addr #x1FFFFFFF) val)
  nil)

(defun vrx-r8 (addr)
  (declare (type u64 addr))
  (mem-read 8 (logand addr #x1FFFFFFF)))

(defun vrx-extra-init (cpu kind org)
  (declare (type isa.mips::mips cpu) (type u8 kind) (type u64 org) (ignore kind))
  (setf (isa.mips::mips-npc cpu) (wrap 32 (+ org 4))
        (isa.mips::mips-nnpc cpu) (wrap 32 (+ org 8))
        (isa.mips::mips-bd cpu) 0
        (isa.mips::mips-jmp cpu) 0
        (isa.mips::mips-fcr31 cpu) 0
        (aref (isa.mips::mips-cop0 cpu) 12) #x24000000)
  nil)

(defun vrx-run-mode (cpu stop max enabled)
  (declare (type isa.mips::mips cpu) (type u64 stop) (type u32 max) (type u8 enabled))
  (setq *rec-enabled* enabled)
  (let ((n 0))
    (declare (type u32 n))
    (loop
      (let ((pc (isa.mips::mips-pc cpu)))
        (declare (type u32 pc))
        (when (or (>= n max) (= pc #x80000180) (= pc stop))
          (setq *rec-enabled* 1)
          (return n))
        (setq sys.n64::*budget* (min 1000000 (- max n)))
        (setq n (+ n (sys.n64::cpu-steps cpu 1)))))))

(defun vrx-interp-run (cpu stop max)
  (declare (type isa.mips::mips cpu) (type u64 stop) (type u32 max))
  (vrx-run-mode cpu stop max 0))

(defun vrx-rec-run (cpu stop max)
  (declare (type isa.mips::mips cpu) (type u64 stop) (type u32 max))
  (vrx-run-mode cpu stop max 1))

(define-cpu-bench vrxb
  :guest-name "vr4300"
  :isa isa.mips::vr4300
  :abi core::mips-eabi64
  :state-type isa.mips::mips
  :make-cpu isa.mips::make-mips
  :gpr-accessor isa.mips::mips-gpr
  :pc-accessor isa.mips::mips-pc
  :npc-accessor isa.mips::mips-npc
  :exc-accessor isa.mips::mips-exc
  :fp-accessor isa.mips::mips-fpd
  :fp-count 32
  :run-fn vrx-interp-run
  :rec-run-fn vrx-rec-run
  :code-write vrx-w32
  :mem-write-u8 vrx-w8
  :mem-read-u8 vrx-r8
  :mem-write-ptr vrx-w32
  :org #x80001000
  :data #x80040000
  :smoke-iters 200
  :warm-iters 200000
  :mem-warm-iters 4096
  :extra-init-fn vrx-extra-init)

(define-entry main "main" ()
  (if (= (vrxb-run-all 0) 1) 0 1))

#-ctil (main)
