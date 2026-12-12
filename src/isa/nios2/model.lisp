;;;; model.lisp - Nios II CPU model family (R1 classic and R2 with CDX).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nios2)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *nios2-models* nil "Loaded Nios II model names, in load order.")
  (defvar *nios2-model-props* (make-hash-table :test 'eq))

  (defun nios2-models () *nios2-models*)

  (defun nios2-model-prop (m key &optional default)
    (getf (gethash m *nios2-model-props*) key default))

  (defun nios2-sym (m suffix)
    (intern (format nil "~A-~A" (symbol-name m) (symbol-name suffix)) :isa.nios2))

  (defun nios2-model-isa (m bits)
    (intern (format nil "~A-I~D" (symbol-name m) bits) :isa.nios2)))

(defmacro define-nios2-model (name &key rev cpuid cdx features doc)
  (let* ((i32 (nios2-model-isa name 32))
         (i16 (and cdx (nios2-model-isa name 16)))
         (isas (if cdx (list i16 i32) (list i32))))
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (unless (member ',name *nios2-models*)
           (setq *nios2-models* (append *nios2-models* (list ',name))))
         (setf (gethash ',name *nios2-model-props*)
               (list :rev ,rev :cpuid ,cpuid :cdx ,cdx :features ',features :doc ,doc)))
       ,@(when cdx `((defisa ,i16 :width 16 :endian :le :state nios2)))
       (defisa ,i32 :width 32 :endian :le :state nios2)
       (defmodel ,name :family nios2 :isa ,isas :features ,features :doc ,doc))))
