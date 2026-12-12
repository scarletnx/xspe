;;;; enc.lisp - FR-V run-time encoders made from DEFFRV records, and emitter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.frv)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun frv-encoder-name (insn-name)
    (intern (concatenate 'string "FRV-ENC/" (symbol-name insn-name)) :isa.frv)))

(defmacro define-frv-encoders ()
  `(progn
     ,@(loop for i in (isa-insn-list 'frv)
             collect `(defun ,(frv-encoder-name (insn-name i)) ,(mapcar #'first (insn-fields i))
                        (declare ,@(mapcar (lambda (f) `(type (unsigned-byte 32) ,(first f))) (insn-fields i)))
                        (logior ,(insn-match i)
                                ,@(mapcar (lambda (f)
                                            `(ash (ldb (byte ,(third f) 0) ,(first f)) ,(second f)))
                                          (insn-fields i)))))))

(define-frv-encoders)

(defun frv-emit32 (code pos word)
  "Write 32-bit big-endian instruction WORD at byte offset POS of CODE; -> POS + 4."
  (declare (type (simple-array (unsigned-byte 8) (16384)) code)
           (type (unsigned-byte 32) pos word))
  (setf (aref code pos)       (ldb (byte 8 24) word))
  (setf (aref code (+ pos 1)) (ldb (byte 8 16) word))
  (setf (aref code (+ pos 2)) (ldb (byte 8 8) word))
  (setf (aref code (+ pos 3)) (ldb (byte 8 0) word))
  (+ pos 4))
