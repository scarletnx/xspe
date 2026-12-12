;;;; deffrv.lisp - FR-V generated encodings (gen/opcodes.lisp) and DEFFRV wrapper.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.frv)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *frv-encodings* nil "((name encoding ext mnem) ...), last defined first")

  (defun frv-encoding-entry (name)
    (or (assoc name *frv-encodings*)
        (error "no FR-V encoding ~S in src/isa/frv/gen/opcodes.lisp" name)))

  (defun frv-encoding (name)
    (second (frv-encoding-entry name)))

  (defun frv-feature (name)
    (third (frv-encoding-entry name)))

  (defun frv-encodings ()
    (reverse *frv-encodings*)))

(defmacro deffrvenc (name encoding &key (ext :base) (mnem ""))
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *frv-encodings*
           (cons (list ',name ,encoding ,ext ,mnem)
                 (remove ',name *frv-encodings* :key #'first)))
     ',name))

(defmacro deffrv (name &rest options-and-body)
  `(definsn frv ,name ,(frv-encoding name) (:feature ,(frv-feature name)) ,@options-and-body))
