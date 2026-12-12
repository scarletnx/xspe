;;;; enc.lisp - S/390 and z/Architecture run-time encoders derived from gen/opcodes.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.s390)

(defmacro define-s390-encoders ()
  `(progn
     ,@(loop for e in (s390-encodings)
             for name = (first e)
             for enc = (second e)
             for len = (third e)
             for nbits = (* len 8)
             for fn = (intern (format nil "S390-ENC/~A" (symbol-name name)) :isa.s390)
             collect (multiple-value-bind (mask match fields) (parse-encoding enc nbits)
                       (declare (ignore mask))
                       (let ((params (mapcar #'first fields)))
                         `(defun ,fn ,params
                            (declare ,@(mapcar (lambda (f) `(type (unsigned-byte ,(third f)) ,(first f))) fields))
                            (logior ,match
                                    ,@(mapcar (lambda (f) `(ash (logand ,(first f) ,(1- (ash 1 (third f)))) ,(second f)))
                                              fields))))))))

(define-s390-encoders)
