;;;; cpubenchvrlv2.lisp - zero-argument standalone PS3 LV2 VR4300 -> PPC64 CPU micro-benchmark.
;;;; Runs natively on Cell PPU (GameOS/LV2), timing with mftb (host-dev-now-ns) and writing
;;;; summary and CSV lines directly to xspe.log via host-write-string.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

(defun vrlv2-w32 (addr val)
  (declare (type u64 addr) (type u32 val))
  (isa.mips::mips-bus-write32 (logand addr #x1FFFFFFF) val)
  nil)

(defun vrlv2-w8 (addr val)
  (declare (type u64 addr) (type u8 val))
  (mem-write 8 (logand addr #x1FFFFFFF) val)
  nil)

(defun vrlv2-r8 (addr)
  (declare (type u64 addr))
  (mem-read 8 (logand addr #x1FFFFFFF)))

(defun vrlv2-extra-init (cpu kind org)
  (declare (type isa.mips::mips cpu) (type u8 kind) (type u64 org) (ignore kind))
  (setf (isa.mips::mips-npc cpu) (wrap 32 (+ org 4))
        (isa.mips::mips-nnpc cpu) (wrap 32 (+ org 8))
        (isa.mips::mips-bd cpu) 0
        (isa.mips::mips-jmp cpu) 0
        (isa.mips::mips-fcr31 cpu) 0
        (aref (isa.mips::mips-cop0 cpu) 12) #x24000000)
  nil)

(defun vrlv2-run-mode (cpu stop max enabled)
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

(defun vrlv2-interp-run (cpu stop max)
  (declare (type isa.mips::mips cpu) (type u64 stop) (type u32 max))
  (vrlv2-run-mode cpu stop max 0))

(defun vrlv2-rec-run (cpu stop max)
  (declare (type isa.mips::mips cpu) (type u64 stop) (type u32 max))
  (vrlv2-run-mode cpu stop max 1))

(define-cpu-bench vrlv2b
  :guest-name "vr4300-lv2"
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
  :run-fn vrlv2-interp-run
  :rec-run-fn vrlv2-rec-run
  :code-write vrlv2-w32
  :mem-write-u8 vrlv2-w8
  :mem-read-u8 vrlv2-r8
  :mem-write-ptr vrlv2-w32
  :org #x80001000
  :data #x80040000
  :smoke-iters 200
  :warm-iters 50000
  :mem-warm-iters 4096
  :host-insn-bytes 4
  :extra-init-fn vrlv2-extra-init)

(define-entry main "main" ()
  (host-write-string "cpubench_vr4300_lv2: start") (host-newline)
  (let ((ok (vrlv2b-run-all 0)))
    (declare (type u8 ok))
    (host-write-string (if (= ok 1) "cpubench_vr4300_lv2: PASS" "cpubench_vr4300_lv2: FAIL"))
    (host-newline)
    (if (= ok 1) 0 1)))
