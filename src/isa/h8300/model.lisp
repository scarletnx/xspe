;;;; model.lisp - H8/300 family CPU models: H8/300, H8/300H, H8S and H8SX from one description.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each model is a defmodel (model/<name>.lisp) and its own 32-bit big-endian
;;;; ISA sharing one state struct (H8-CPU). Model differences resolve at
;;;; transpile time via prop-case:
;;;;
;;;;   :level      1 (H8/300), 2 (H8/300H), 3 (H8S), 4 (H8SX)
;;;;   :addr-bits  16 (H8/300), 24 (H8/300H, H8S), 32 (H8SX)
;;;;   :addr-mask  #xFFFF, #xFFFFFF or #xFFFFFFFF
;;;;   :reg-bits   16 (H8/300) or 32 (H8/300H, H8S, H8SX)
;;;;   :has-exr    t on H8S and H8SX
;;;;   :has-mac    t on H8S and H8SX
;;;;   :has-vbr    t on H8SX (VBR and SBR)

(in-package :isa.h8300)

(define-model-family h8300)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun h8300-models ()
    "the build's H8/300 models, as keywords, in load order"
    (mapcar (lambda (m) (intern (symbol-name m) :keyword)) (family-models 'h8300)))

  (defun h8300-model-isa (m)
    "the ISA symbol of model M (:h8s -> H8S)"
    (model-isa-of m (intern (symbol-name m) :isa.h8300)))

  (defun h8-sym (m suffix)
    "the symbol M-SUFFIX in ISA.H8300: e.g. h8s-step"
    (intern (concatenate 'string (symbol-name m) "-" (symbol-name suffix)) :isa.h8300))

  (defvar *h8-fn-types* (make-hash-table :test #'equal) "model function result type by name"))

(defmacro with-h8300-model ((m) &body body)
  `(with-isa (,(h8300-model-isa m)) ,@body))

(defmacro defh8fn (name-spec args &body body)
  (let ((decls (loop while (and (consp (car body)) (eq (caar body) 'declare)) collect (pop body)))
        (name (if (consp name-spec) (first name-spec) name-spec))
        (type (if (consp name-spec) (second name-spec) '(unsigned-byte 32))))
    (setf (gethash (symbol-name name) *h8-fn-types*) type)
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (setf (gethash ,(symbol-name name) *h8-fn-types*) ',type))
       ,@(mapcar (lambda (m)
                   `(defun ,(h8-sym m name) (cpu ,@(mapcar (lambda (a) (if (consp a) (first a) a)) args))
                      (declare (type h8-cpu cpu)
                               ,@(loop for a in args
                                       collect (if (consp a)
                                                   `(type ,(second a) ,(first a))
                                                   `(type (unsigned-byte 32) ,a))))
                      ,@decls
                      (the ,type
                           (with-isa (,(h8300-model-isa m))
                             (block h8-sem ,@body)))))
                 (h8300-models))
       ',name)))

(defmacro defh8fn-1 (m name args &body body)
  `(defun ,(h8-sym m name) (cpu ,@args)
     (declare (type h8-cpu cpu))
     (with-isa (,(h8300-model-isa m))
       (block h8-sem ,@body 0))))

(defmacro mcall (name &rest args &environment env)
  `(the ,(gethash (symbol-name name) *h8-fn-types* '(unsigned-byte 32))
        (,(h8-sym (isa-in-scope env `(mcall ,name)) name) cpu ,@args)))

(defmacro prop-case (key &rest clauses &environment env)
  (let* ((v (model-prop (isa-model (isa-in-scope env `(prop-case ,key))) key))
         (c (find-if (lambda (c) (or (eq (car c) t) (eql (car c) v)
                                     (and (consp (car c)) (member v (car c)))))
                     clauses)))
    (and c `(progn ,@(cdr c)))))
