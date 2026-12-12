;;;; defns32k.lisp - encoding registry and instruction definition macro for the NS32000 family.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ns32k)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defstruct (ns32k-enc (:conc-name ne-))
    name pattern models hbytes idbits seed ops im also)

  (defparameter *ns32k-encs* (make-hash-table :test #'eq)
    "generated NS32000 encodings keyed by instruction symbol")

  (defparameter *ns32k-enc-list* nil
    "generated NS32000 encodings in table order")

  (defun ns32k-enc-of (name)
    (or (gethash name *ns32k-encs*)
        (error "ns32k: unknown instruction encoding ~S" name)))

  (defun ns32k-encodings (model)
    "all generated encodings present on MODEL keyword"
    (remove-if-not (lambda (e) (member model (ne-models e))) (reverse *ns32k-enc-list*))))

(defmacro defns32kenc (name pattern &key in hbytes idbits seed ops im also)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (let ((e (make-ns32k-enc :name ',name :pattern ,pattern :models ',in
                              :hbytes ,hbytes :idbits ,idbits :seed ,seed
                              :ops ,ops :im ,im :also ',also)))
       (setf (gethash ',name *ns32k-encs*) e)
       (push e *ns32k-enc-list*))))

(defmacro defns32k (name (&key models) &body body)
  "attach semantics BODY to generated encoding NAME on every applicable model"
  (let* ((e (ns32k-enc-of name))
         (hb (ne-hbytes e))
         (active (ns32k-models))
         (target-models (remove-if-not
                         (lambda (m)
                           (and (member m (ne-models e))
                                (or (null models) (member m models))))
                         active)))
    `(progn
       ,@(mapcar (lambda (m)
                   `(definsn ,(ns32k-model-isa m) ,name ,(ne-pattern e)
                      (setf (ns32k-npc cpu) (n32 (+ (ns32k-pc cpu) ,hb)))
                      ,@body
                      0))
                 target-models))))
