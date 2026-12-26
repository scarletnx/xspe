;;;; cpubenchr3klv2.lisp - zero-argument standalone PS3 LV2 R3000A -> PPC64 CPU micro-benchmark.
;;;; Runs natively on Cell PPU (GameOS/LV2), timing with mftb (host-dev-now-ns) and writing
;;;; summary and CSV lines directly to xspe.log via host-write-string.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

(defun r3klv2-w32 (addr val)
  (declare (type u64 addr) (type u32 val))
  (mem-write 32 (logand addr #x1FFFFF) (bswap 32 val))
  nil)

(defun r3klv2-w8 (addr val)
  (declare (type u64 addr) (type u8 val))
  (mem-write 8 (logand addr #x1FFFFF) val)
  nil)

(defun r3klv2-r8 (addr)
  (declare (type u64 addr))
  (mem-read 8 (logand addr #x1FFFFF)))

(defun r3klv2-extra-init (cpu kind org)
  (declare (type isa.mips::mips cpu) (type u8 kind) (type u64 org) (ignore kind))
  (dotimes (c 32) (setf (aref (isa.mips::mips-cop0 cpu) c) 0))
  (setf (isa.mips::mips-npc cpu) (wrap 32 (+ org 4))
        (isa.mips::mips-nnpc cpu) (wrap 32 (+ org 8))
        (isa.mips::mips-bd cpu) 0
        (isa.mips::mips-jmp cpu) 0
        (isa.mips::mips-ldr cpu) 0
        (isa.mips::mips-ldv cpu) 0
        (isa.mips::mips-lfr cpu) 0
        (isa.mips::mips-lfv cpu) 0
        (isa.mips::mips-bt cpu) 0)
  (setq sys.ps1::*now* 0 sys.ps1::*insns* 0 sys.ps1::*next-event* #x3FFFFFFFFFFFFFFF)
  nil)

(defun r3klv2-run-mode (cpu stop max enabled)
  (declare (type isa.mips::mips cpu) (type u64 stop) (type u32 max) (type u8 enabled))
  (setq *rec-enabled* enabled
        sys.ps1::*now* 0
        sys.ps1::*insns* 0
        sys.ps1::*next-event* #x3FFFFFFFFFFFFFFF)
  (loop
    (let ((pc (isa.mips::mips-pc cpu))
          (n sys.ps1::*insns*))
      (declare (type u32 pc) (type u64 n))
      (when (or (>= n max) (= pc #x80000080) (= pc stop))
        (setq *rec-enabled* 1)
        (return (wrap 32 n)))
      (sys.ps1::ps1-cpu-run cpu)
      (when (and (= enabled 0) (/= (isa.mips::mips-exc cpu) 0))
        (isa.mips::r3000a-take-exception cpu)))))

(defun r3klv2-interp-run (cpu stop max)
  (declare (type isa.mips::mips cpu) (type u64 stop) (type u32 max))
  (r3klv2-run-mode cpu stop max 0))

(defun r3klv2-rec-run (cpu stop max)
  (declare (type isa.mips::mips cpu) (type u64 stop) (type u32 max))
  (r3klv2-run-mode cpu stop max 1))

(define-cpu-bench r3klv2b
  :guest-name "r3000a-lv2"
  :isa isa.mips::r3000a
  :abi core::mips-o32
  :state-type isa.mips::mips
  :make-cpu isa.mips::make-mips
  :gpr-accessor isa.mips::mips-gpr
  :pc-accessor isa.mips::mips-pc
  :npc-accessor isa.mips::mips-npc
  :exc-accessor isa.mips::mips-exc
  :run-fn r3klv2-interp-run
  :rec-run-fn r3klv2-rec-run
  :code-write r3klv2-w32
  :mem-write-u8 r3klv2-w8
  :mem-read-u8 r3klv2-r8
  :mem-write-ptr r3klv2-w32
  :org #x80001000
  :data #x80040000
  :smoke-iters 200
  :warm-iters 50000
  :mem-warm-iters 4096
  :host-insn-bytes 4
  :extra-init-fn r3klv2-extra-init)

(define-entry main "main" ()
  (host-write-string "cpubench_r3000a_lv2: start") (host-newline)
  (let ((ok (r3klv2b-run-all 0)))
    (declare (type u8 ok))
    (host-write-string (if (= ok 1) "cpubench_r3000a_lv2: PASS" "cpubench_r3000a_lv2: FAIL"))
    (host-newline)
    (if (= ok 1) 0 1)))
