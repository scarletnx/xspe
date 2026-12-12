;;;; enc.lisp - PA-RISC encoders from gen/opcodes.lisp and big-endian word emitter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.hppa)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun hppa-encoder-name (insn-name)
    "the encoder function name for instruction INSN-NAME"
    (intern (concatenate 'string "HPPA-ENC/" (symbol-name insn-name)) :isa.hppa)))

(defmacro define-hppa-encoders ()
  (let ((done nil) (out nil))
    (dolist (m (hppa-models))
      (dolist (i (isa-insn-list (hppa-model-isa m)))
        (unless (member (insn-name i) done)
          (push (insn-name i) done)
          (push `(defun ,(hppa-encoder-name (insn-name i)) ,(mapcar #'first (insn-fields i))
                   (declare ,@(mapcar (lambda (f) `(type (signed-byte 64) ,(first f))) (insn-fields i)))
                   (logior ,(insn-match i)
                           ,@(mapcar (lambda (f) `(ash (ldb (byte ,(third f) 0) ,(first f)) ,(second f)))
                                     (insn-fields i))))
                out))))
    `(progn ,@(nreverse out))))

(define-hppa-encoders)

(defun hppa-emit32 (code pos word)
  "write 32-bit WORD at POS of CODE, big-endian; -> POS + 4"
  (declare (type (simple-array (unsigned-byte 8) (16384)) code)
           (type (unsigned-byte 32) pos) (type (unsigned-byte 32) word))
  (setf (aref code pos)       (ldb (byte 8 24) word)
        (aref code (+ pos 1)) (ldb (byte 8 16) word)
        (aref code (+ pos 2)) (ldb (byte 8 8) word)
        (aref code (+ pos 3)) (ldb (byte 8 0) word))
  (+ pos 4))
