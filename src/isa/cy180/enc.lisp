;;;; enc.lisp - CDC Cyber 180 run-time encoders made from DEFC180 encodings, and emitter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cy180)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun cy180-encoder-name (insn-name)
    (intern (concatenate 'string "CY180-ENC/" (symbol-name insn-name)) :isa.cy180)))

(defmacro define-cy180-encoders ()
  `(progn
     ,@(loop for i in (isa-insn-list 'cy180)
             collect `(defun ,(cy180-encoder-name (insn-name i)) ,(mapcar #'first (insn-fields i))
                        (declare ,@(mapcar (lambda (f) `(type (unsigned-byte 32) ,(first f))) (insn-fields i)))
                        (logior ,(insn-match i)
                                ,@(mapcar (lambda (f)
                                            `(ash (ldb (byte ,(third f) 0) ,(first f)) ,(second f)))
                                          (insn-fields i)))))))

(define-cy180-encoders)

(defun cy180-emit16 (code pos half)
  "Write 16-bit halfword HALF at byte offset POS of CODE, big-endian; -> POS + 2."
  (declare (type (simple-array (unsigned-byte 8) (16384)) code)
           (type (unsigned-byte 32) pos) (type (unsigned-byte 16) half))
  (setf (aref code pos) (ldb (byte 8 8) half)
        (aref code (+ pos 1)) (ldb (byte 8 0) half))
  (+ pos 2))
