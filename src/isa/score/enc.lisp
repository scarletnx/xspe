;;;; enc.lisp - Sunplus S+core runtime encoders generated from active model ISAs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.score)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun score-encoder-name (pfx insn-name)
    (intern (concatenate 'string pfx "/" (symbol-name insn-name)) :isa.score)))

(defmacro define-score-encoders ()
  `(progn
     ,@(loop for (isa pfx wid) in '((score16 "ENC/S16" 16)
                                    (score32 "ENC/S32" 32)
                                    (score48 "ENC/S48" 48))
             append (loop for i in (isa-insn-list isa)
                          collect `(defun ,(score-encoder-name pfx (insn-name i)) ,(mapcar #'first (insn-fields i))
                                     (declare ,@(mapcar (lambda (f) `(type (unsigned-byte ,wid) ,(first f))) (insn-fields i)))
                                     (logior ,(insn-match i)
                                             ,@(mapcar (lambda (f)
                                                         `(ash (ldb (byte ,(third f) 0) ,(first f)) ,(second f)))
                                                       (insn-fields i))))))))

(define-score-encoders)
