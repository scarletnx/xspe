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

;;; The hardware loop. PSW.AEN (bit 13) turns it on ([GCC-NDS32] libgcc
;;; adj_intr_lvl.inc), MTLBI, MTLEI and MTUSR set LB, LE and LC. No public source
;;; says whether LE is the last instruction or the one after it, nor how LC counts,
;;; so the step stops with :refused where a loop that is on reaches LE.

(defun nds-at-loop-end-p (cpu)
  (declare (type nds32 cpu) (ignorable cpu))
  (with-isa (nds32)
    (feature-case
      (:zol (and (/= (bit-at (aref (nds32-sr cpu) +sr-psw+) 13) 0)
                 (/= (aref (nds32-usr cpu) +usr-lc+) 0)
                 (= (aref (nds32-usr cpu) +usr-le+) (nds32-pc cpu))))
      (t nil))))

(defun nds-step (cpu)
  "Fetch, decode and execute one 16-bit (bit 15 = 1) or 32-bit (bit 15 = 0)
   big-endian NDS32 instruction at PC. One that raises leaves PC on itself, but
   standby, which is done."
  (declare (type nds32 cpu))
  (when (nds-at-loop-end-p cpu)
    (with-isa (nds32) (raise :refused))
    (return-from nds-step nil))
  (let* ((pc (nds32-pc cpu))
         (h0 (nds-load-be16 pc)))
    (if (/= (logand h0 #x8000) 0)
        (progn
          (setf (nds32-npc cpu) (wrap 32 (+ pc 2)))
          (nds16-exec cpu h0))
        (let ((word (logior (ash h0 16) (nds-load-be16 (wrap 32 (+ pc 2))))))
          (setf (nds32-npc cpu) (wrap 32 (+ pc 4)))
          (nds32-exec cpu word)))
    (when (or (= (nds32-exc cpu) +exc-none+) (= (nds32-exc cpu) +exc-standby+))
      (setf (nds32-pc cpu) (nds32-npc cpu)))
    nil))

(define-isa-run-loop nds-run :state nds32 :step nds-step :while (= (nds32-exc cpu) +exc-none+))
