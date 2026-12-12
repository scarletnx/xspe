;;;; deflm32.lisp - LatticeMico32 encodings (gen/opcodes.lisp) and DEFLM32 wrapper.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.lm32)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *lm32-encodings* nil "((name encoding ext mnem) ...), last defined first")

  (defun lm32-encoding-entry (name)
    (or (assoc name *lm32-encodings*)
        (error "no LM32 encoding ~S in src/isa/lm32/gen/opcodes.lisp" name)))

  (defun lm32-encoding (name)
    (second (lm32-encoding-entry name)))

  (defun lm32-feature (name)
    (third (lm32-encoding-entry name)))

  (defun lm32-encodings ()
    (reverse *lm32-encodings*)))

(defmacro deflm32enc (name encoding &key ext mnem)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *lm32-encodings*
           (cons (list ',name ,encoding ,ext ,mnem)
                 (remove ',name *lm32-encodings* :key #'first)))
     ',name))

(defmacro deflm32 (name &rest options-and-body)
  `(definsn lm32 ,name ,(lm32-encoding name) (:feature ,(lm32-feature name)) ,@options-and-body))
