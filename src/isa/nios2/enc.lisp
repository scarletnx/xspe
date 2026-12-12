;;;; enc.lisp - Altera/Intel Nios II run-time encoders derived from gen/opcodes.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nios2)

(defmacro define-nios2-encoders ()
  `(progn
     ,@(loop for e in (nios2-encodings)
             for rev = (first e)
             for name = (second e)
             for enc = (third e)
             for bits = (fourth e)
             for fn = (intern (format nil "~A-ENC/~A" (symbol-name rev) (symbol-name name)) :isa.nios2)
             collect (multiple-value-bind (mask match fields) (parse-encoding enc bits)
                       (declare (ignore mask))
                       (let ((params (mapcar #'first fields)))
                         `(defun ,fn ,params
                            (declare ,@(mapcar (lambda (f) `(type (unsigned-byte ,(third f)) ,(first f))) fields))
                            (logior ,match
                                    ,@(mapcar (lambda (f) `(ash (logand ,(first f) ,(1- (ash 1 (third f)))) ,(second f)))
                                              fields))))))))

(define-nios2-encoders)
