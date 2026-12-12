;;;; defscore.lisp - Generated Sunplus S+core encoding registry and DEFSCORE wrapper.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.score)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *score-encodings* nil "((name width feat mnem enc) ...), last defined first")

  (defun score-encoding-entry (name)
    (or (assoc name *score-encodings*)
        (error "no S+core encoding ~S in src/isa/score/gen/opcodes.lisp" name)))

  (defun score-encodings (&optional feat)
    (let ((all (reverse *score-encodings*)))
      (if feat
          (remove-if-not (lambda (e) (or (eq (third e) :both) (eq (third e) feat))) all)
          all)))

  (defun score-width-isa (width)
    (ecase width (16 'score16) (32 'score32) (48 'score48))))

(defmacro defscoreenc (name &key width feat mnem enc)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *score-encodings*
           (cons (list ',name ,width ,feat ,mnem ,enc)
                 (remove ',name *score-encodings* :key #'first)))
     ',name))

(defmacro defscore (name &rest options-and-body)
  "Define a Sunplus S+core instruction on score16/score32/score48 using gen/opcodes.lisp."
  (let* ((e (score-encoding-entry name))
         (width (second e))
         (feat (third e))
         (enc (fifth e))
         (isa (score-width-isa width)))
    (if (eq feat :both)
        `(definsn ,isa ,name ,enc ,@options-and-body)
        `(definsn ,isa ,name ,enc (:feature ,feat) ,@options-and-body))))
