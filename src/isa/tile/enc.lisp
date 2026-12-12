;;;; enc.lisp - Tilera per-pipe runtime encoders generated from active model ISAs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.tile)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun tile-encoder-name (pipe-prefix insn-name)
    (intern (concatenate 'string pipe-prefix "/" (symbol-name insn-name)) :isa.tile)))

(defmacro define-tile-encoders ()
  `(progn
     ,@(loop for (isa pfx wid) in '((tile-x0 "ENC/X0" 32)
                                    (tile-x1 "ENC/X1" 32)
                                    (tile-y0 "ENC/Y0" 32)
                                    (tile-y1 "ENC/Y1" 32)
                                    (tile-y2 "ENC/Y2" 16))
             append (loop for i in (isa-insn-list isa)
                          collect `(defun ,(tile-encoder-name pfx (insn-name i)) ,(mapcar #'first (insn-fields i))
                                     (declare ,@(mapcar (lambda (f) `(type (unsigned-byte ,wid) ,(first f))) (insn-fields i)))
                                     (logior ,(insn-match i)
                                             ,@(mapcar (lambda (f)
                                                         `(ash (ldb (byte ,(third f) 0) ,(first f)) ,(second f)))
                                                       (insn-fields i))))))))

(define-tile-encoders)
