;;;; defmsp430.lisp - MSP430/MSP430X encodings (gen/opcodes.lisp) and DEFMSP430 wrapper.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.msp430)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *msp430-encodings* nil "((name encoding ext mnem) ...), last defined first")

  (defun msp430-encoding-entry (name)
    (or (assoc name *msp430-encodings*)
        (error "no MSP430 encoding ~S in src/isa/msp430/gen/opcodes.lisp" name)))

  (defun msp430-encoding (name)
    (second (msp430-encoding-entry name)))

  (defun msp430-feature (name)
    (third (msp430-encoding-entry name)))

  (defun msp430-encodings ()
    (reverse *msp430-encodings*)))

(defmacro defmsp430enc (name encoding &key ext mnem)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *msp430-encodings*
           (cons (list ',name ,encoding ,ext ,mnem)
                 (remove ',name *msp430-encodings* :key #'first)))
     ',name))

(defmacro defmsp430 (name &rest options-and-body)
  `(definsn msp430 ,name ,(msp430-encoding name) (:feature ,(msp430-feature name)) ,@options-and-body))
