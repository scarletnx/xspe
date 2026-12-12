;;;; defc6x.lisp - encoding registry (DEFC6XENC) and predicated instruction macro (DEFC6X).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.c6x)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defstruct c6x-enc-rec
    name pattern predp fu models syntax also)

  (defvar *c6x-encs* (make-hash-table :test #'eq))
  (defvar *c6x-enc-order* nil)

  (defun c6x-encodings (m)
    "List of (name pattern predp fu syntax) for model keyword M in definition order."
    (let ((out nil))
      (dolist (rec (reverse *c6x-enc-order*))
        (when (member m (c6x-enc-rec-models rec))
          (push (list (c6x-enc-rec-name rec)
                      (c6x-enc-rec-pattern rec)
                      (c6x-enc-rec-predp rec)
                      (c6x-enc-rec-fu rec)
                      (c6x-enc-rec-syntax rec))
                out)))
      (nreverse out)))

  (defun find-c6x-enc (name)
    (or (gethash name *c6x-encs*)
        (error "unknown TI C6x encoding ~S" name))))

(defmacro defc6xenc (name pattern &key (pred nil) fu in syntax also)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (let ((rec (make-c6x-enc-rec :name ',name :pattern ,pattern :predp ,pred
                                  :fu ,fu :models ',in :syntax ,syntax :also ',also)))
       (unless (gethash ',name *c6x-encs*)
         (push rec *c6x-enc-order*))
       (setf (gethash ',name *c6x-encs*) rec))
     ',name))

(defmacro defc6x (name options &body body)
  "Define TI C6x instruction NAME for every loaded model whose encoding table contains it.
   Automatically wraps predicated encodings (:pred t) in (when (= (c6x-pred-ok cpu creg z) 1) ...)."
  (let* ((rec (find-c6x-enc name))
         (pat (c6x-enc-rec-pattern rec))
         (predp (c6x-enc-rec-predp rec))
         (models (remove-if-not (lambda (m) (member m (c6x-enc-rec-models rec)))
                                (c6x-models)))
         (doc (if (and (consp options) (eq (first options) :doc))
                  (second options)
                  (c6x-enc-rec-syntax rec)))
         (inner (if predp
                    `((when (= (c6x-pred-ok cpu creg z) 1) ,@body))
                    body)))
    `(progn
       ,@(mapcar (lambda (m)
                   `(definsn ,(c6x-model-isa m) ,name ,pat
                      (:doc ,doc)
                      (block c6x-sem
                        (setf (c6x-npc cpu) (wrap 32 (+ (c6x-pc cpu) 4)))
                        ,@inner
                        0)))
                 models)
       ',name)))
