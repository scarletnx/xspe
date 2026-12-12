;;;; model.lisp - Infineon TriCore CPU models (TC1.3, TC1.3.1, TC1.6, TC1.6.1, TC1.6.2).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each model defines two little-endian ISAs sharing the TRICORE state struct:
;;;; <model>-16 (16-bit compressed instructions, bit 0 = 0) and <model>-32 (32-bit
;;;; instructions, bit 0 = 1).

(in-package :isa.tricore)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *tc-models* nil "TriCore models loaded in this build, as keywords, last first")
  (defvar *tc-model-props* (make-hash-table :test 'eq) "model keyword -> plist")

  (defparameter *tc-rev-order* '(:tc13 :tc131 :tc16 :tc161 :tc162))

  (defun tc-rev-rank (r)
    (or (position r *tc-rev-order*) (error "unknown TriCore revision ~S" r)))

  (defun tc-models ()
    (reverse *tc-models*))

  (defun tc-model-prop (m key &optional default)
    (getf (gethash m *tc-model-props*) key default))

  (defun tc-model-isa (m bits)
    (intern (format nil "~A-~D" (symbol-name m) bits) :isa.tricore))

  (defun tc-sym (m suffix)
    (intern (format nil "~A-~A" (symbol-name m) (symbol-name suffix)) :isa.tricore)))

(defmacro define-tc-model (name &key rev features cpu-id doc)
  (let ((kw (intern (symbol-name name) :keyword))
        (i16 (intern (format nil "~A-16" (symbol-name name)) :isa.tricore))
        (i32 (intern (format nil "~A-32" (symbol-name name)) :isa.tricore)))
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (unless (member ,kw *tc-models*) (push ,kw *tc-models*))
         (setf (gethash ,kw *tc-model-props*)
               (list :rev ,rev :features ',features :cpu-id ,cpu-id :doc ,doc)))
       (defisa ,i16 :width 16 :endian :little :state tricore :doc ,(format nil "~A (16-bit)" doc))
       (defisa ,i32 :width 32 :endian :little :state tricore :doc ,(format nil "~A (32-bit)" doc))
       (defmodel ,name :family tricore :isa (,i16 ,i32)
         :doc ,doc :features ,features :rev ,rev :cpu-id ,cpu-id)
       ',name)))
