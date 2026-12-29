;;;; deftc.lisp - TriCore generated encodings/CSFRs and DEFTRICORE per-model instruction definer.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.tricore)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *tc-encodings* nil "((name encoding bits fmt) ...), last first")
  (defvar *tc-enc-by-name* (make-hash-table :test 'eq))
  (defvar *tc-csfrs* nil "((name offset access since) ...), last first")

  (defvar *tc-since* (make-hash-table :test 'eq) "instruction -> the first revision that has it (DEFTRICORE)")

  (defun tc-name (fmt &rest parts)
    "The instruction symbol FMT.PARTS, as in gen/opcodes.lisp: (tc-name :rr :add) is RR.ADD."
    (intern (format nil "~A.~{~A~}" fmt parts) :isa.tricore))

  (defun tc-encoding-entry (name)
    (gethash name *tc-enc-by-name*))

  (defun tc-encoding (name)
    (second (tc-encoding-entry name)))

  (defun tc-encodings (&optional bits)
    (remove-if-not (lambda (e) (or (null bits) (= (third e) bits)))
                   (reverse *tc-encodings*)))

  (defun tc-csfrs ()
    (reverse *tc-csfrs*))

  (defun tc-csfr-offset (name)
    (second (assoc name *tc-csfrs*))))

(defmacro deftricoreenc (name encoding &key bits fmt)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (let ((entry (list ',name ,encoding ,bits ',fmt)))
       (setq *tc-encodings* (cons entry (remove ',name *tc-encodings* :key #'first)))
       (setf (gethash ',name *tc-enc-by-name*) entry))
     ',name))

(defmacro deftricorecsfr (name offset &key access since)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *tc-csfrs* (cons (list ',name ,offset ',access ',since)
                            (remove ',name *tc-csfrs* :key #'first)))
     ',name))

(defmacro deftricore (name &rest options-and-body)
  "Define the instruction NAME of gen/opcodes.lisp in each model from (:since REV) on (TC1.3 by default).
   A model before REV has no such opcode: EXEC.LISP leaves it to the illegal-opcode trap."
  (let ((opts nil) (since :tc13) (body options-and-body))
    (loop while (and (consp (car body)) (keywordp (caar body)))
          do (let ((o (pop body)))
               (if (eq (car o) :since)
                   (setq since (second o))
                   (push o opts))))
    (setq opts (nreverse opts))
    (let ((e (tc-encoding-entry name)))
      (unless e (error "DEFTRICORE ~S: no such encoding in gen/opcodes.lisp" name))
      (let ((enc (second e))
            (bits (third e))
            (min-rank (tc-rev-rank since)))
        `(progn
           (eval-when (:compile-toplevel :load-toplevel :execute)
             (setf (gethash ',name *tc-since*) ,since))
           ,@(loop for m in (tc-models)
                   when (>= (tc-rev-rank (tc-model-prop m :rev)) min-rank)
                     collect `(definsn ,(tc-model-isa m bits) ,name ,enc ,@opts
                                (block tc-sem ,@body 0)))
           ',name)))))
