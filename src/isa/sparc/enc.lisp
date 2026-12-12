;;;; enc.lisp - SPARC run-time encoders made from DEFSPARC encodings, and emitter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.sparc)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun sparc-encoder-name (insn-name)
    (intern (concatenate 'string "SPARC-ENC/" (symbol-name insn-name)) :isa.sparc)))

(defmacro define-sparc-encoders ()
  `(progn
     ,@(loop for i in (isa-insn-list 'sparc)
             collect `(defun ,(sparc-encoder-name (insn-name i)) ,(mapcar #'first (insn-fields i))
                        (declare ,@(mapcar (lambda (f) `(type (unsigned-byte 32) ,(first f))) (insn-fields i)))
                        (logior ,(insn-match i)
                                ,@(mapcar (lambda (f)
                                            `(ash (ldb (byte ,(third f) 0) ,(first f)) ,(second f)))
                                          (insn-fields i)))))))

(define-sparc-encoders)

(defun sparc-emit32 (code pos word)
  "Write 32-bit instruction WORD at byte offset POS of CODE, big-endian; -> POS + 4."
  (declare (type (simple-array (unsigned-byte 8) (16384)) code)
           (type (unsigned-byte 32) pos word))
  (setf (aref code pos) (ldb (byte 8 24) word)
        (aref code (+ pos 1)) (ldb (byte 8 16) word)
        (aref code (+ pos 2)) (ldb (byte 8 8) word)
        (aref code (+ pos 3)) (ldb (byte 8 0) word))
  (+ pos 4))
