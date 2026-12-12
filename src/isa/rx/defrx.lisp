;;;; defrx.lisp - Renesas RX encodings (generated, gen/opcodes.lisp) and DEFRX instantiating per model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.rx)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *rx-encodings* nil "((name encoding op len args) ...), last defined first")

  (defun rx-encodings ()
    "every encoding read from gen/opcodes.lisp, in source order"
    (reverse *rx-encodings*))

  (defun rx-encoding (name)
    (second (find name *rx-encodings* :key #'first)))

  (defun rx-entries-for-op (op)
    (remove-if-not (lambda (e) (eq (third e) op)) (rx-encodings)))

  (defun rx-slice-expr (slices)
    (let* ((total (reduce #'+ slices :key #'second))
           (signed (third (first slices)))
           (shift total)
           (parts nil))
      (dolist (sl slices)
        (destructuring-bind (pos w s) sl
          (declare (ignore s))
          (decf shift w)
          (let ((ext `(ldb (byte ,w ,pos) insn)))
            (push (if (zerop shift) ext `(ash ,ext ,shift)) parts))))
      (let ((raw (if (= (length parts) 1)
                     (first parts)
                     `(logior ,@(nreverse parts)))))
        (if signed
            `(sext ,total ,raw)
            raw))))

  (defun rx-arg-expr (spec)
    (let ((kind (second spec)))
      (ecase kind
        (const (third spec))
        (slices
         (let* ((slices (third spec))
                (fn (getf (cdddr spec) :fn))
                (expr (rx-slice-expr slices)))
           (if fn
               (let ((mac (intern (concatenate 'string "DT-FN-" (symbol-name fn)) :isa.rx)))
                 `(,mac ,expr))
               expr)))))))

(defmacro defrxenc (name encoding &key op len args)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *rx-encodings*
           (cons (list ',name ,encoding ,op ,len ',args)
                 (remove ',name *rx-encodings* :key #'first)))
     ',name))

(defmacro defrx (op &rest options-and-body)
  "define semantics for every encoding whose :op is OP, across every loaded RX model"
  (let ((opts nil)
        (body options-and-body)
        (op-kw (intern (symbol-name op) :keyword)))
    (loop while (and (consp (car body)) (keywordp (caar body)))
          do (push (pop body) opts))
    (setq opts (nreverse opts))
    (let ((entries (rx-entries-for-op op-kw)))
      (unless entries
        (error "DEFRX ~S: no encoding with :op ~S in gen/opcodes.lisp" op op-kw))
      `(progn
         ,@(loop for m in (rx-models)
                 for isa = (rx-model-isa m)
                 append
                 (loop for e in entries
                       for name = (first e)
                       for enc = (second e)
                       for len = (fourth e)
                       for args = (fifth e)
                       for bindings = (mapcar (lambda (a) (list (first a) (rx-arg-expr a))) args)
                       for decls = (mapcar (lambda (a) `(type s64 ,(first a))) args)
                       collect
                       `(definsn ,isa ,name ,enc ,@opts
                          (block rx-sem
                            (setf (rx-npc cpu) (wrap 32 (+ (rx-pc cpu) ,len)))
                            (let* ,bindings
                              ,@(when decls
                                  `((declare ,@decls (ignorable ,@(mapcar #'first args)))))
                              ,@body)
                            0))))
         ',op))))
