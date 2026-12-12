;;;; enc.lisp - CDC Cyber 200 / Model 205 run-time encoders made from DEFINSN encodings, and emitter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cy200)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun cy200-encoder-name (insn-name)
    (intern (concatenate 'string "CY200-ENC/" (symbol-name insn-name)) :isa.cy200)))

(defmacro define-cy200-encoders ()
  `(progn
     ,@(loop for i in (isa-insn-list 'cy200)
             collect `(defun ,(cy200-encoder-name (insn-name i)) ,(mapcar #'first (insn-fields i))
                        (declare ,@(mapcar (lambda (f) `(type (unsigned-byte 64) ,(first f))) (insn-fields i)))
                        (logior ,(insn-match i)
                                ,@(mapcar (lambda (f)
                                            `(ash (ldb (byte ,(third f) 0) ,(first f)) ,(second f)))
                                          (insn-fields i)))))))

(define-cy200-encoders)

(defun cy200-emit32 (code pos word)
  "Write 32-bit parcel WORD at byte offset POS of CODE, big-endian; -> POS + 4."
  (declare (type (simple-array (unsigned-byte 8) (16384)) code)
           (type (unsigned-byte 32) pos) (type (unsigned-byte 32) word))
  (setf (aref code pos)       (ldb (byte 8 24) word)
        (aref code (+ pos 1)) (ldb (byte 8 16) word)
        (aref code (+ pos 2)) (ldb (byte 8 8) word)
        (aref code (+ pos 3)) (ldb (byte 8 0) word))
  (+ pos 4))
