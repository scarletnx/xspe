;;;; enc.lisp - TI MSP430 / MSP430X run-time encoders made from DEFMSP430 encodings.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.msp430)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun msp430-encoder-name (insn-name)
    (intern (concatenate 'string "MSP430-ENC/" (symbol-name insn-name)) :isa.msp430)))

(defmacro define-msp430-encoders ()
  `(progn
     ,@(loop for i in (isa-insn-list 'msp430)
             collect `(defun ,(msp430-encoder-name (insn-name i)) ,(mapcar #'first (insn-fields i))
                        (declare ,@(mapcar (lambda (f) `(type (unsigned-byte 16) ,(first f))) (insn-fields i)))
                        (logior ,(insn-match i)
                                ,@(mapcar (lambda (f)
                                            `(ash (ldb (byte ,(third f) 0) ,(first f)) ,(second f)))
                                          (insn-fields i)))))))

(define-msp430-encoders)

(defun msp430-emit16 (code pos word)
  "Write 16-bit instruction WORD at byte offset POS of CODE, little-endian; -> POS + 2."
  (declare (type (simple-array (unsigned-byte 8) (16384)) code)
           (type (unsigned-byte 32) pos) (type (unsigned-byte 16) word))
  (setf (aref code pos) (ldb (byte 8 0) word)
        (aref code (+ pos 1)) (ldb (byte 8 8) word))
  (+ pos 2))
