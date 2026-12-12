;;;; defmb.lisp - MicroBlaze encodings (gen/opcodes.lisp) and DEFMB wrapper.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.microblaze)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *mb-encodings* nil "((name encoding ext delay) ...), last defined first")

  (defun mb-encoding-entry (name)
    (or (assoc name *mb-encodings*)
        (error "no MicroBlaze encoding ~S in src/isa/microblaze/gen/opcodes.lisp" name)))

  (defun mb-encoding (name)
    (second (mb-encoding-entry name)))

  (defun mb-feature (name)
    (third (mb-encoding-entry name)))

  (defun mb-encodings ()
    (reverse *mb-encodings*)))

(defmacro defmbenc (name encoding &key ext delay)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *mb-encodings*
           (cons (list ',name ,encoding ,ext ,delay)
                 (remove ',name *mb-encodings* :key #'first)))
     ',name))

(defmacro defmb (name &rest options-and-body)
  `(definsn microblaze ,name ,(mb-encoding name) (:feature ,(mb-feature name)) ,@options-and-body))
