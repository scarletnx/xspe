;;;; enc.lisp - M32R run-time encoders made from the DEFM32R encodings, and emitters.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; DEFINE-M32R-ENCODERS builds (m32r-enc/<name> fields...) for every instruction
;;;; defined in the active model, returning the 32-bit unified encoding word
;;;; (for 16-bit instructions, the 16-bit halfword in bits 31..16).

(in-package :isa.m32r)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun m32r-encoder-name (insn-name)
    (intern (concatenate 'string "M32R-ENC/" (symbol-name insn-name)) :isa.m32r)))

(defmacro define-m32r-encoders ()
  `(progn
     ,@(loop for i in (isa-insn-list 'm32r)
             collect `(defun ,(m32r-encoder-name (insn-name i)) ,(mapcar #'first (insn-fields i))
                        (declare ,@(mapcar (lambda (f) `(type (unsigned-byte 32) ,(first f))) (insn-fields i)))
                        (logior ,(insn-match i)
                                ,@(mapcar (lambda (f)
                                            `(ash (ldb (byte ,(third f) 0) ,(first f)) ,(second f)))
                                          (insn-fields i)))))))

(define-m32r-encoders)

(defun m32r-emit16 (code pos hw)
  "Write 16-bit big-endian halfword HW at byte offset POS of CODE; -> POS + 2."
  (declare (type (simple-array (unsigned-byte 8) (16384)) code)
           (type (unsigned-byte 32) pos)
           (type (unsigned-byte 16) hw))
  (setf (aref code pos) (ldb (byte 8 8) hw))
  (setf (aref code (+ pos 1)) (ldb (byte 8 0) hw))
  (+ pos 2))

(defun m32r-emit32 (code pos word)
  "Write 32-bit big-endian word WORD at byte offset POS of CODE; -> POS + 4."
  (declare (type (simple-array (unsigned-byte 8) (16384)) code)
           (type (unsigned-byte 32) pos word))
  (setf (aref code pos) (ldb (byte 8 24) word))
  (setf (aref code (+ pos 1)) (ldb (byte 8 16) word))
  (setf (aref code (+ pos 2)) (ldb (byte 8 8) word))
  (setf (aref code (+ pos 3)) (ldb (byte 8 0) word))
  (+ pos 4))
