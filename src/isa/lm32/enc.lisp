;;;; enc.lisp - LatticeMico32 run-time encoders made from DEFLM32 encodings, and emitter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.lm32)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun lm32-encoder-name (insn-name)
    (intern (concatenate 'string "LM32-ENC/" (symbol-name insn-name)) :isa.lm32)))

(defmacro define-lm32-encoders ()
  `(progn
     ,@(loop for i in (isa-insn-list 'lm32)
             collect `(defun ,(lm32-encoder-name (insn-name i)) ,(mapcar #'first (insn-fields i))
                        (declare ,@(mapcar (lambda (f) `(type (unsigned-byte 32) ,(first f))) (insn-fields i)))
                        (logior ,(insn-match i)
                                ,@(mapcar (lambda (f)
                                            `(ash (ldb (byte ,(third f) 0) ,(first f)) ,(second f)))
                                          (insn-fields i)))))))

(define-lm32-encoders)

(defun lm32-emit32 (code pos word)
  "Write 32-bit instruction WORD at byte offset POS of CODE, big-endian; -> POS + 4."
  (declare (type (simple-array (unsigned-byte 8) (16384)) code)
           (type (unsigned-byte 32) pos word))
  (setf (aref code pos) (ldb (byte 8 24) word)
        (aref code (+ pos 1)) (ldb (byte 8 16) word)
        (aref code (+ pos 2)) (ldb (byte 8 8) word)
        (aref code (+ pos 3)) (ldb (byte 8 0) word))
  (+ pos 4))
