;;;; enc.lisp - Axis CRIS run-time encoders made from the DEFCRIS encodings, and emitters.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cris)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun cris-encoder-name (insn-name)
    (intern (concatenate 'string "CRIS-ENC/" (symbol-name insn-name)) :isa.cris)))

(defmacro define-cris-encoders ()
  `(progn
     ,@(loop for i in (isa-insn-list 'cris)
             collect `(defun ,(cris-encoder-name (insn-name i)) ,(mapcar #'first (insn-fields i))
                        (declare ,@(mapcar (lambda (f) `(type (unsigned-byte 16) ,(first f))) (insn-fields i)))
                        (logior ,(insn-match i)
                                ,@(mapcar (lambda (f)
                                            `(ash (ldb (byte ,(third f) 0) ,(first f)) ,(second f)))
                                          (insn-fields i)))))))

(define-cris-encoders)

(defun cris-emit16 (code pos hw)
  "Write 16-bit little-endian halfword HW at byte offset POS of CODE; -> POS + 2."
  (declare (type (simple-array (unsigned-byte 8) (16384)) code)
           (type (unsigned-byte 32) pos)
           (type (unsigned-byte 16) hw))
  (setf (aref code pos) (ldb (byte 8 0) hw))
  (setf (aref code (+ pos 1)) (ldb (byte 8 8) hw))
  (+ pos 2))

(defun cris-emit32 (code pos word)
  "Write 32-bit little-endian dword WORD at byte offset POS of CODE; -> POS + 4."
  (declare (type (simple-array (unsigned-byte 8) (16384)) code)
           (type (unsigned-byte 32) pos word))
  (setf (aref code pos) (ldb (byte 8 0) word))
  (setf (aref code (+ pos 1)) (ldb (byte 8 8) word))
  (setf (aref code (+ pos 2)) (ldb (byte 8 16) word))
  (setf (aref code (+ pos 3)) (ldb (byte 8 24) word))
  (+ pos 4))
