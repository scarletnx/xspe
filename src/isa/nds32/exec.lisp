;;;; exec.lisp - NDS32 big-endian mixed 16/32-bit fetch, decoder, executor and run loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nds32)

(defun nds32-illegal (cpu insn)
  (declare (type nds32 cpu) (type (unsigned-byte 32) insn) (ignore insn))
  (with-isa (nds32) (raise :illegal)))

(defun nds16-illegal (cpu insn)
  (declare (type nds32 cpu) (type (unsigned-byte 16) insn) (ignore insn))
  (with-isa (nds16) (raise :illegal)))

(define-decoder nds32-decode nds32)
(define-decoder nds16-decode nds16)
(define-executor nds32-exec nds32 :illegal nds32-illegal)
(define-executor nds16-exec nds16 :illegal nds16-illegal)

(defun nds-load-be16 (addr)
  "Fetch big-endian 16-bit instruction halfword at ADDR."
  (declare (type (unsigned-byte 32) addr))
  (with-isa (nds32)
    (logior (ash (mem 8 addr) 8)
            (mem 8 (wrap 32 (+ addr 1))))))

(defun nds-load-be32 (addr)
  "Fetch big-endian 32-bit instruction word at ADDR."
  (declare (type (unsigned-byte 32) addr))
  (logior (ash (nds-load-be16 addr) 16)
          (nds-load-be16 (wrap 32 (+ addr 2)))))

(defun nds-step (cpu)
  "Fetch, decode and execute one 16-bit (bit 15 = 1) or 32-bit (bit 15 = 0)
   big-endian NDS32 instruction at PC."
  (declare (type nds32 cpu))
  (let* ((pc (nds32-pc cpu))
         (h0 (nds-load-be16 pc)))
    (if (/= (logand h0 #x8000) 0)
        (progn
          (setf (nds32-npc cpu) (wrap 32 (+ pc 2)))
          (nds16-exec cpu h0))
        (let ((word (logior (ash h0 16) (nds-load-be16 (wrap 32 (+ pc 2))))))
          (setf (nds32-npc cpu) (wrap 32 (+ pc 4)))
          (nds32-exec cpu word)))
    (setf (nds32-pc cpu) (nds32-npc cpu))
    nil))

(defun nds-run (cpu limit)
  "Execute at most LIMIT instructions, stopping on any pending exception."
  (declare (type nds32 cpu) (type (unsigned-byte 32) limit))
  (let ((n 0))
    (declare (type (unsigned-byte 32) n))
    (loop while (and (< n limit) (= (nds32-exc cpu) +exc-none+))
          do (nds-step cpu)
             (setf n (+ n 1)))
    n))
