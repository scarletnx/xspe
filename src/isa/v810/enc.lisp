;;;; enc.lisp - NEC V810 / VUE run-time encoders made from DEFV810 encodings, and emitter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.v810)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun v810-encoder-name (insn-name)
    (intern (concatenate 'string "V810-ENC/" (symbol-name insn-name)) :isa.v810)))

(defmacro define-v810-encoders ()
  `(progn
     ,@(loop for i in (isa-insn-list 'v810)
             collect `(defun ,(v810-encoder-name (insn-name i)) ,(mapcar #'first (insn-fields i))
                        (declare ,@(mapcar (lambda (f) `(type (unsigned-byte 32) ,(first f))) (insn-fields i)))
                        (logior ,(insn-match i)
                                ,@(mapcar (lambda (f)
                                            `(ash (ldb (byte ,(third f) 0) ,(first f)) ,(second f)))
                                          (insn-fields i)))))))

(define-v810-encoders)

(defun v810-emit16 (code pos half)
  "Write 16-bit halfword HALF at byte offset POS of CODE, little-endian; -> POS + 2."
  (declare (type (simple-array (unsigned-byte 8) (16384)) code)
           (type (unsigned-byte 32) pos) (type (unsigned-byte 16) half))
  (setf (aref code pos) (ldb (byte 8 0) half)
        (aref code (+ pos 1)) (ldb (byte 8 8) half))
  (+ pos 2))
