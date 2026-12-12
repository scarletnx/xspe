;;;; defh8.lisp - H8/300 encodings (generated, gen/opcodes.lisp) and DEFH8, instantiated per model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.h8300)

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; each entry: (name encoding models opwords bytes args also)
  (defvar *h8300-encodings* nil "generated encodings, last defined first")

  (defun h8300-encoding-entry (name m)
    (find-if (lambda (e) (and (eq (first e) name) (member m (third e)))) *h8300-encodings*))

  (defun h8300-encoding (name m)
    (second (h8300-encoding-entry name m)))

  (defun h8300-encodings (&optional m)
    (remove-if-not (lambda (e) (or (null m) (member m (third e)))) (reverse *h8300-encodings*))))

(defmacro defh8enc (name encoding &key in (opwords 1) (bytes 2) args also)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *h8300-encodings*
           (cons (list ',name ,encoding ',in ,opwords ,bytes ,args ',also)
                 (remove-if (lambda (e) (and (eq (first e) ',name) (equal (third e) ',in)))
                            *h8300-encodings*)))
     ',name))

(defmacro defh8 (name &rest options-and-body)
  "define semantics for NAME in every active H8 model whose table contains it.
   For 2-opcode-word instructions (:opwords 2), automatically advances NPC past word 1."
  (let ((opts nil) (only nil) (body options-and-body))
    (loop while (and (consp (car body)) (keywordp (caar body)))
          do (let ((o (pop body)))
               (case (car o)
                 (:only (setq only (cdr o)))
                 (t (push o opts)))))
    (setq opts (nreverse opts))
    (unless (find name *h8300-encodings* :key #'first)
      (error "DEFH8 ~S: no such encoding in gen/opcodes.lisp" name))
    `(progn
       ,@(loop for m in (h8300-models)
               for e = (h8300-encoding-entry name m)
               when (and e (or (null only) (member m only)))
                 collect `(definsn ,(h8300-model-isa m) ,name ,(second e) ,@opts
                            (block h8-sem
                              ,@(when (= (fourth e) 2)
                                  `((setf (h8-npc cpu) (addr-mask (+ (h8-npc cpu) 2)))))
                              ,@body
                              0)))
       ',name)))
