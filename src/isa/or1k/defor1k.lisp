;;;; defor1k.lisp - OpenRISC 1000 encodings (gen/opcodes.lisp) and DEFOR1K wrapper.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.or1k)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *or1k-encodings* nil "((name encoding ext mnem delay also) ...), last defined first")

  (defun or1k-encoding-entry (name)
    (or (assoc name *or1k-encodings*)
        (error "no OR1K encoding ~S in src/isa/or1k/gen/opcodes.lisp" name)))

  (defun or1k-encoding (name)
    (second (or1k-encoding-entry name)))

  (defun or1k-feature (name)
    (third (or1k-encoding-entry name)))

  (defun or1k-encodings ()
    (reverse *or1k-encodings*)))

(defmacro defor1kenc (name encoding &key ext mnem delay also)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *or1k-encodings*
           (cons (list ',name ,encoding ,ext ,mnem ,delay ',also)
                 (remove ',name *or1k-encodings* :key #'first)))
     ',name))

(defmacro defor1k (name &rest options-and-body)
  `(definsn or1k ,name ,(or1k-encoding name) (:feature ,(or1k-feature name)) ,@options-and-body))
