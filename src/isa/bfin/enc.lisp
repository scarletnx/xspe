;;;; enc.lisp - Blackfin run-time encoders made from DEFBFIN16/DEFBFIN32 records, and emitters.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.bfin)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun bfin-encoder-name (insn-name)
    (intern (concatenate 'string "BFIN-ENC/" (symbol-name insn-name)) :isa.bfin)))

(defmacro define-bfin-encoders ()
  `(progn
     ,@(loop for i in (isa-insn-list 'bfin16)
             collect `(defun ,(bfin-encoder-name (insn-name i)) ,(mapcar #'first (insn-fields i))
                        (declare ,@(mapcar (lambda (f) `(type (unsigned-byte 16) ,(first f))) (insn-fields i)))
                        (logior ,(insn-match i)
                                ,@(mapcar (lambda (f)
                                            `(ash (ldb (byte ,(third f) 0) ,(first f)) ,(second f)))
                                          (insn-fields i)))))
     ,@(loop for i in (isa-insn-list 'bfin32)
             collect `(defun ,(bfin-encoder-name (insn-name i)) ,(mapcar #'first (insn-fields i))
                        (declare ,@(mapcar (lambda (f) `(type (unsigned-byte 32) ,(first f))) (insn-fields i)))
                        (logior ,(insn-match i)
                                ,@(mapcar (lambda (f)
                                            `(ash (ldb (byte ,(third f) 0) ,(first f)) ,(second f)))
                                          (insn-fields i)))))))

(define-bfin-encoders)

(defun bfin-emit16 (code pos hw)
  "Write 16-bit halfword HW at byte offset POS of CODE (little-endian); -> POS + 2."
  (declare (type (simple-array (unsigned-byte 8) (16384)) code)
           (type (unsigned-byte 32) pos)
           (type (unsigned-byte 16) hw))
  (setf (aref code pos) (ldb (byte 8 0) hw))
  (setf (aref code (+ pos 1)) (ldb (byte 8 8) hw))
  (+ pos 2))

(defun bfin-emit32 (code pos w32)
  "Write 32-bit Blackfin instruction W32 (iw0 in high 16, iw1 in low 16) at POS; -> POS + 4."
  (declare (type (simple-array (unsigned-byte 8) (16384)) code)
           (type (unsigned-byte 32) pos w32))
  (let ((iw0 (ldb (byte 16 16) w32))
        (iw1 (ldb (byte 16 0) w32)))
    (bfin-emit16 code (bfin-emit16 code pos iw0) iw1)))
