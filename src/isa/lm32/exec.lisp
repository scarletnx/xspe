;;;; exec.lisp - LatticeMico32 guest executor, decoder, step and run loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.lm32)

(defun lm32-illegal (cpu insn)
  (declare (type lm32 cpu) (type (unsigned-byte 32) insn) (ignore insn))
  (with-isa (lm32) (raise :illegal)))

(define-executor lm32-execute lm32 :illegal lm32-illegal)
(define-decoder lm32-decode lm32)

(defun lm32-fetch (addr)
  "Fetch 32-bit big-endian instruction word at ADDR."
  (declare (type (unsigned-byte 32) addr))
  (lm32-load 32 addr))

(defun lm32-reset-pc (cpu addr)
  "Set PC to ADDR, NPC = ADDR + 4, EXC = 0."
  (declare (type lm32 cpu) (type (unsigned-byte 32) addr))
  (setf (lm32-pc cpu) (wrap 32 addr)
        (lm32-npc cpu) (wrap 32 (+ addr 4))
        (lm32-exc cpu) 0)
  nil)

(defun lm32-step (cpu)
  (declare (type lm32 cpu))
  (with-isa (lm32)
    (let ((insn (lm32-fetch (insn-pc))))
      (step-begin)
      (lm32-execute cpu insn)
      (when (= (lm32-exc cpu) 0)
        (setf (aref (lm32-csr cpu) +csr-cc+) (wrap 32 (+ (aref (lm32-csr cpu) +csr-cc+) 1)))
        (step-end)))))

(defun lm32-run (cpu stop max)
  "Step until pc = STOP, an exception is pending, or MAX steps ran; -> steps run."
  (declare (type lm32 cpu) (type (unsigned-byte 32) stop max))
  (let ((n 0))
    (declare (type (unsigned-byte 32) n))
    (loop
      (when (or (= (lm32-pc cpu) stop) (/= (lm32-exc cpu) 0) (>= n max)) (return n))
      (lm32-step cpu)
      (setq n (+ n 1)))))
