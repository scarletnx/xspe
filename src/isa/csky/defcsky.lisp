;;;; defcsky.lisp - encoding registry (DEFCSKYENC) and instruction definition macro (DEFCSKY).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; gen/opcodes.lisp calls (defcskyenc NAME PATTERN :len N :in (MODELS...) :syntax ...).
;;;; Instruction files call (defcsky NAME (:doc ...) body...) which expands to one
;;;; DEFINSN per loaded model whose encoding table contains NAME, advancing NPC by
;;;; :len bytes (2 or 4) before running BODY in (block csky-sem ...).

(in-package :isa.csky)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defstruct csky-enc-rec
    name pattern len models syntax also)

  (defvar *csky-encs* (make-hash-table :test #'eq)
    "Map from instruction symbol name -> csky-enc-rec.")
  (defvar *csky-enc-order* nil
    "List of csky-enc-rec in definition order (reversed until read).")

  (defun csky-encodings (m)
    "List of (name pattern len syntax) for model keyword M in definition order."
    (let ((out nil))
      (dolist (rec (reverse *csky-enc-order*))
        (when (member m (csky-enc-rec-models rec))
          (push (list (csky-enc-rec-name rec)
                      (csky-enc-rec-pattern rec)
                      (csky-enc-rec-len rec)
                      (csky-enc-rec-syntax rec))
                out)))
      (nreverse out)))

  (defun find-csky-enc (name)
    (or (gethash name *csky-encs*)
        (error "unknown C-SKY encoding ~S" name))))

(defmacro defcskyenc (name pattern &key (len 2) in syntax also)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (let ((rec (make-csky-enc-rec :name ',name :pattern ,pattern :len ,len
                                   :models ',in :syntax ,syntax :also ',also)))
       (unless (gethash ',name *csky-encs*)
         (push rec *csky-enc-order*))
       (setf (gethash ',name *csky-encs*) rec))
     ',name))

(defmacro defcsky (name options &body body)
  "Define C-SKY instruction NAME for every loaded model whose encoding table contains it."
  (let* ((rec (find-csky-enc name))
         (pat (csky-enc-rec-pattern rec))
         (len (csky-enc-rec-len rec))
         (models (remove-if-not (lambda (m) (member m (csky-enc-rec-models rec)))
                                (csky-models)))
         (doc (if (and (consp options) (eq (first options) :doc))
                  (second options)
                  (csky-enc-rec-syntax rec))))
    `(progn
       ,@(mapcar (lambda (m)
                   `(definsn ,(csky-model-isa m) ,name ,pat
                      (:doc ,doc)
                      (block csky-sem
                        (setf (csky-npc cpu) (wrap 32 (+ (csky-pc cpu) ,len)))
                        ,@body
                        0)))
                 models)
       ',name)))
