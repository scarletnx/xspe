;;;; enc.lisp - AVR run-time encoders made from the DEFAVR encodings, and emitter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; DEFINE-AVR-ENCODERS builds (avr-enc/<name> fields...) for every instruction
;;;; defined in the active model, taking fields MSB first from the one encoding
;;;; table the decoder reads.

(in-package :isa.avr)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun avr-encoder-name (insn-name)
    (intern (concatenate 'string "AVR-ENC/" (symbol-name insn-name)) :isa.avr)))

(defmacro define-avr-encoders ()
  `(progn
     ,@(loop for i in (isa-insn-list 'avr)
             collect `(defun ,(avr-encoder-name (insn-name i)) ,(mapcar #'first (insn-fields i))
                        (declare ,@(mapcar (lambda (f) `(type (unsigned-byte 16) ,(first f))) (insn-fields i)))
                        (logior ,(insn-match i)
                                ,@(mapcar (lambda (f)
                                            `(ash (ldb (byte ,(third f) 0) ,(first f)) ,(second f)))
                                          (insn-fields i)))))))

(define-avr-encoders)

(defun avr-emit16 (code pos word)
  "Write 16-bit instruction WORD at byte offset POS of CODE, little-endian; -> POS + 2."
  (declare (type (simple-array (unsigned-byte 8) (16384)) code)
           (type (unsigned-byte 32) pos)
           (type (unsigned-byte 16) word))
  (setf (aref code pos) (ldb (byte 8 0) word))
  (setf (aref code (+ pos 1)) (ldb (byte 8 8) word))
  (+ pos 2))
