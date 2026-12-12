;;;; defv810.lisp - NEC V810 / VUE encodings (gen/opcodes.lisp) and DEFV810 wrapper.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.v810)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *v810-encodings* nil "((name encoding ext mnem len) ...), last defined first")

  (defun v810-encoding-entry (name)
    (or (assoc name *v810-encodings*)
        (error "no V810 encoding ~S in src/isa/v810/gen/opcodes.lisp" name)))

  (defun v810-encoding (name)
    (second (v810-encoding-entry name)))

  (defun v810-feature (name)
    (third (v810-encoding-entry name)))

  (defun v810-len (name)
    (fifth (v810-encoding-entry name)))

  (defun v810-encodings ()
    (reverse *v810-encodings*)))

(defmacro defv810enc (name encoding &key ext mnem (len 2))
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *v810-encodings*
           (cons (list ',name ,encoding ,ext ,mnem ,len)
                 (remove ',name *v810-encodings* :key #'first)))
     ',name))

(defmacro defv810 (name &rest options-and-body)
  `(definsn v810 ,name ,(v810-encoding name) (:feature ,(v810-feature name)) ,@options-and-body))
