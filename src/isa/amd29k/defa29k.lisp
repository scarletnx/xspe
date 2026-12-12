;;;; defa29k.lisp - encoding registry and instruction definition macro for the Am29000 family.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.amd29k)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defstruct (a29k-enc (:conc-name ae-))
    name pattern models op args also)

  (defparameter *a29k-encs* (make-hash-table :test #'eq)
    "generated Am29000 encodings keyed by instruction symbol")

  (defparameter *a29k-enc-list* nil
    "generated Am29000 encodings in table order")

  (defun a29k-enc-of (name)
    (or (gethash name *a29k-encs*)
        (error "amd29k: unknown instruction encoding ~S" name)))

  (defun a29k-encodings (model)
    (remove-if-not (lambda (e) (member model (ae-models e))) (reverse *a29k-enc-list*))))

(defmacro defa29kenc (name pattern &key in op args also)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (let ((e (make-a29k-enc :name ',name :pattern ,pattern :models ',in
                             :op ,op :args ,args :also ',also)))
       (setf (gethash ',name *a29k-encs*) e)
       (push e *a29k-enc-list*))))

(defmacro defa29k (name (&key models) &body body)
  "attach semantics BODY to generated encoding NAME on every applicable model"
  (let* ((e (a29k-enc-of name))
         (active (amd29k-models))
         (target-models (remove-if-not
                         (lambda (m)
                           (and (member m (ae-models e))
                                (or (null models) (member m models))))
                         active)))
    `(progn
       ,@(mapcar (lambda (m)
                   `(definsn ,(amd29k-model-isa m) ,name ,(ae-pattern e)
                      ,@body
                      0))
                 target-models))))
