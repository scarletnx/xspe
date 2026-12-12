;;;; defsparc.lisp - SPARC encodings (gen/opcodes.lisp) and DEFSPARC wrapper.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.sparc)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *sparc-encodings* nil "((name encoding ext mnem delay) ...), last defined first")

  (defun sparc-encoding-entry (name)
    (or (assoc name *sparc-encodings*)
        (error "no SPARC encoding ~S in src/isa/sparc/gen/opcodes.lisp" name)))

  (defun sparc-encoding (name)
    (second (sparc-encoding-entry name)))

  (defun sparc-feature (name)
    (third (sparc-encoding-entry name)))

  (defun sparc-encodings ()
    (reverse *sparc-encodings*)))

(defmacro defsparcenc (name encoding &key ext mnem delay)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *sparc-encodings*
           (cons (list ',name ,encoding ,ext ,mnem ,delay)
                 (remove ',name *sparc-encodings* :key #'first)))
     ',name))

(defmacro defsparc (name &rest options-and-body)
  `(definsn sparc ,name ,(sparc-encoding name) (:feature ,(sparc-feature name)) ,@options-and-body))
