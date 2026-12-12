;;;; enc.lisp - H8/300 family encoders: build the 32-bit opcode word(s) at run time from gen/opcodes.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.h8300)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun h8300-encoder-name (insn-name)
    (intern (concatenate 'string "H8300-ENC/" (symbol-name insn-name)) :isa.h8300)))

(defmacro define-h8300-encoders ()
  (let ((done nil) (out nil))
    (dolist (m (h8300-models))
      (dolist (i (isa-insn-list (h8300-model-isa m)))
        (unless (member (insn-name i) done)
          (push (insn-name i) done)
          (push `(defun ,(h8300-encoder-name (insn-name i)) ,(mapcar #'first (insn-fields i))
                   (declare ,@(mapcar (lambda (f) `(type (unsigned-byte 32) ,(first f))) (insn-fields i)))
                   (logior ,(insn-match i)
                           ,@(mapcar (lambda (f) `(ash (ldb (byte ,(third f) 0) ,(first f)) ,(second f)))
                                     (insn-fields i))))
                out))))
    `(progn ,@(nreverse out))))

(define-h8300-encoders)

(defun h8300-emit16 (code pos word)
  "write big-endian 16-bit WORD at POS of CODE; -> POS + 2"
  (declare (type (simple-array (unsigned-byte 8) (16384)) code)
           (type (unsigned-byte 32) pos) (type (unsigned-byte 16) word))
  (setf (aref code pos) (ldb (byte 8 8) word)
        (aref code (+ pos 1)) (ldb (byte 8 0) word))
  (+ pos 2))
