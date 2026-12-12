;;;; enc.lisp - Infineon TriCore run-time encoders derived from gen/opcodes.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.tricore)

(defmacro define-tc-encoders ()
  `(progn
     ,@(loop for e in (tc-encodings)
             for name = (first e)
             for enc = (second e)
             for bits = (third e)
             for fn = (intern (format nil "TC-ENC/~A" (symbol-name name)) :isa.tricore)
             collect (multiple-value-bind (mask match fields) (parse-encoding enc bits)
                       (declare (ignore mask))
                       (let ((params (mapcar #'first fields)))
                         `(defun ,fn ,params
                            (declare ,@(mapcar (lambda (f) `(type (unsigned-byte ,(third f)) ,(first f))) fields))
                            (logior ,match
                                    ,@(mapcar (lambda (f) `(ash (logand ,(first f) ,(1- (ash 1 (third f)))) ,(second f)))
                                              fields))))))))

(define-tc-encoders)
