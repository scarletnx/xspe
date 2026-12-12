;;;; exec.lisp - NEC V810 / VUE guest executor, decoder, step and run loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.v810)

(defun v810-illegal (cpu insn)
  (declare (type v810 cpu) (type (unsigned-byte 32) insn) (ignore insn))
  (with-isa (v810) (raise :illegal)))

(define-executor v810-execute v810 :illegal v810-illegal)
(define-decoder v810-decode v810)

(defun v810-fetch (addr)
  "Fetch V810 instruction at ADDR as unified 32-bit word: (w0 << 16) for 16-bit, (w0 << 16) | w1 for 32-bit."
  (declare (type (unsigned-byte 32) addr))
  (let* ((a (logand addr #xFFFFFFFE))
         (w0 (v810-load 16 a)))
    (if (>= (ash w0 -10) #x28)
        (logior (ash w0 16) (v810-load 16 (wrap 32 (+ a 2))))
        (ash w0 16))))

(defun v810-reset-pc (cpu addr)
  "Set PC to ADDR (halfword-aligned), NPC = ADDR, EXC = 0."
  (declare (type v810 cpu) (type (unsigned-byte 32) addr))
  (let ((a (logand addr #xFFFFFFFE)))
    (setf (v810-pc cpu) a
          (v810-npc cpu) a
          (v810-exc cpu) 0
          (v810-trap-vec cpu) 0))
  nil)

(defun v810-step (cpu)
  (declare (type v810 cpu))
  (with-isa (v810)
    (let* ((pc (logand (insn-pc) #xFFFFFFFE))
           (w0 (v810-load 16 pc))
           (wide (>= (ash w0 -10) #x28))
           (len (if wide 4 2))
           (word (if wide
                     (logior (ash w0 16) (v810-load 16 (wrap 32 (+ pc 2))))
                     (ash w0 16))))
      (step-begin len)
      (v810-execute cpu word)
      (when (= (v810-exc cpu) 0)
        (step-end)))))

(defun v810-run (cpu stop max)
  "Step until pc = STOP, an exception is pending, or MAX steps ran; -> steps run."
  (declare (type v810 cpu) (type (unsigned-byte 32) stop max))
  (let ((n 0) (st (logand stop #xFFFFFFFE)))
    (declare (type (unsigned-byte 32) n st))
    (loop
      (when (or (= (v810-pc cpu) st) (/= (v810-exc cpu) 0) (>= n max)) (return n))
      (v810-step cpu)
      (setq n (+ n 1)))))
