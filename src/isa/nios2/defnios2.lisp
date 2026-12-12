;;;; defnios2.lisp - Nios II generated encoding table and DEFNIOS2 per-model definer.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nios2)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *nios2-encodings* nil "((rev name encoding bits fmt) ...), last first")
  (defvar *nios2-enc-by-key* (make-hash-table :test 'equal))

  (defun nios2-encoding-entry (rev name)
    (gethash (cons rev name) *nios2-enc-by-key*))

  (defun nios2-encoding (rev name)
    (third (nios2-encoding-entry rev name)))

  (defun nios2-encodings (&optional rev bits)
    (remove-if-not (lambda (e)
                     (cl:and (or (null rev) (eq (first e) rev))
                             (or (null bits) (= (fourth e) bits))))
                   (reverse *nios2-encodings*))))

(defmacro defnios2enc (rev name encoding &key bits fmt)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (let ((entry (list ,rev ',name ,encoding ,bits ',fmt)))
       (setq *nios2-encodings*
             (cons entry (remove-if (lambda (x) (cl:and (eq (first x) ,rev) (eq (second x) ',name)))
                                    *nios2-encodings*)))
       (setf (gethash (cons ,rev ',name) *nios2-enc-by-key*) entry))
     ',name))

(defmacro defnios2 (name &rest options-and-body)
  "Define declarative semantics for Nios II instruction NAME across all matching loaded models.
   Supports optional (:only :r1) or (:only :r2) to restrict to one revision when encodings differ."
  (let ((opts nil) (only nil) (body options-and-body))
    (loop while (cl:and (consp (car body)) (keywordp (caar body)))
          do (let ((o (pop body)))
               (if (eq (car o) :only)
                   (setq only (second o))
                   (push o opts))))
    (setq opts (nreverse opts))
    (let ((have-any (or (and (or (null only) (eq only :r1)) (nios2-encoding-entry :r1 name))
                        (and (or (null only) (eq only :r2)) (nios2-encoding-entry :r2 name))))
          (forms nil))
      (unless have-any
        (error "DEFNIOS2 ~S (only=~S): no such encoding in gen/opcodes.lisp" name only))
      (dolist (m (nios2-models))
        (let ((rev (nios2-model-prop m :rev)))
          (when (or (null only) (eq rev only))
            (let ((e (nios2-encoding-entry rev name)))
              (when e
                (let ((enc (third e)) (bits (fourth e)))
                  (push `(definsn ,(nios2-model-isa m bits) ,name ,enc ,@opts
                           (block n2-sem ,@body 0))
                        forms)))))))
      `(progn ,@(nreverse forms) ',name))))
