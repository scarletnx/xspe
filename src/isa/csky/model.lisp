;;;; model.lisp - C-SKY CPU models: ABIv1 (CK610) and ABIv2 (CK801..CK860) from one description.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each model is a DEFMODEL in the CSKY family and its own DEFISA over the
;;;; shared CSKY-CPU state:
;;;;   :abi     1 (ABIv1, fixed 16-bit, 16 GPRs, r0=SP, r15=LR) or
;;;;            2 (ABIv2, mixed 16/32-bit, 32 GPRs, r14=SP, r15=LR)
;;;;   :ngpr    16 or 32
;;;;   :fpu     nil, :v2 (16 FP regs, ck810), or :v3 (32 FP regs, ck860)

(in-package :isa.csky)

(define-model-family csky)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun csky-models ()
    "The build's C-SKY models, as keywords, in load order."
    (mapcar (lambda (m) (intern (symbol-name m) :keyword)) (family-models 'csky)))

  (defun csky-model-isa (m)
    "The ISA symbol of model M (:ck810 -> CK810), as DEFISA names it."
    (model-isa-of m (intern (symbol-name m) :isa.csky)))

  (defun csky-sym (m suffix)
    "The symbol M-SUFFIX in ISA.CSKY (e.g. CK810-STEP)."
    (intern (concatenate 'string (symbol-name m) "-" (symbol-name suffix)) :isa.csky)))

(defmacro with-csky-model ((m) &body body)
  `(with-isa (,(csky-model-isa m)) ,@body))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *csky-fn-types* (make-hash-table :test #'equal)
    "Result type of each model-instantiated function, by name."))

(defmacro defcskyfn (name-spec args &body body)
  (let ((decls (loop while (and (consp (car body)) (eq (caar body) 'declare)) collect (pop body)))
        (name (if (consp name-spec) (first name-spec) name-spec))
        (type (if (consp name-spec) (second name-spec) '(unsigned-byte 32))))
    (setf (gethash (symbol-name name) *csky-fn-types*) type)
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (setf (gethash ,(symbol-name name) *csky-fn-types*) ',type))
       ,@(mapcar (lambda (m)
                   `(defun ,(csky-sym m name) (cpu ,@(mapcar (lambda (a) (if (consp a) (first a) a)) args))
                      (declare (type csky-cpu cpu)
                               ,@(loop for a in args
                                       collect (if (consp a)
                                                   `(type ,(second a) ,(first a))
                                                   `(type (unsigned-byte 32) ,a))))
                      ,@decls
                      (the ,type
                           (with-isa (,(csky-model-isa m))
                             (block csky-sem ,@body)))))
                 (csky-models))
       ',name)))

(defmacro mcall (name &rest args &environment env)
  (let* ((isa (isa-in-scope env))
         (m (intern (symbol-name isa) :keyword))
         (fn (csky-sym m name))
         (ty (gethash (symbol-name name) *csky-fn-types* '(unsigned-byte 32))))
    `(the ,ty (,fn cpu ,@args))))
