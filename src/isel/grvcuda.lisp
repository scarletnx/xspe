;;;; grvcuda.lisp - grv's declarative CUDA/PTX back end, derived from DEFISA/DEFREGS/DEFINSN cuda via core:grvdecl.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Proving GPU back end for issues #3988 and #4365:
;;;;   - Register-file classification (gpr %r vs pred %p) for every destination and operand is derived
;;;;     directly from DEFREGS + DEFINSN cuda (core:grv-insn-reg-files), verified against tile kinds.
;;;;   - Host tile projection, leaf predicate, recursive plan-tree emission, exact-model NaN wrapping,
;;;;     expand table, plan switch, refusal state, straight-line IR traversal, and compile driver come
;;;;     from src/core/grvdecl.lisp (GRV-DECL-PROJECT-TILES, GRV-DECL-PLAN-FORM, DEFINE-GRV-BACKEND).
;;;;   - NaN canonicalization emits through the same DEFINSN-derived emitter (setp.nan.f + selp).
;;;;   - CUDA/PTX-specific facts kept here: PTX host tile list, text punctuation, and .entry container.

(in-package :isel)

;;; ---- build time: host table and DEFINSN-derived PTX instruction emitter

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *grvcuda-fenv* '(:denorm :preserve :nan :preserve) "the float environment: IEEE's")
  (defvar *grvcuda-tiles* nil)

  (defun grvcuda-approx-p (op rk oks tl)
    (declare (ignore tl))
    (mentions-p (isa.cuda:cuda-sem-lambda op (cuda-lane-type rk 1)
                                          :ops (mapcar (lambda (k) (cuda-lane-type k 1)) oks)
                                          :fenv *grvcuda-fenv*)
                '(isa.cuda::cuda-ulp isa.cuda::cuda-inexact)))

  (defun grvcuda-tiles ()
    "cuda.lisp's scalar int and float tiles (plus int->float cvts), projected via core:grv-decl-project-tiles."
    (or *grvcuda-tiles*
        (setq *grvcuda-tiles*
              (grv-decl-project-tiles
               (append (cuda-scalar-int-tiles) (cuda-scalar-float-tiles *grvcuda-fenv*)
                       (remove nil (list (cuda-tile "cvt.rn.f.u" :f32 '(:u32) :fenv *grvcuda-fenv* :lanes 1)
                                         (cuda-tile "cvt.rn.f.s" :f32 '(:u32) :fenv *grvcuda-fenv* :lanes 1))))
               :approx-p #'grvcuda-approx-p :dedup-op t :orig-rkind-key :cuda-rkind))))

  (defun grvcuda-leaf-p (expr kind leaves) (grv-decl-leaf-p expr kind leaves))

  (define-isel-host :cuda-grv
    :tiles grvcuda-tiles :leaf-p grvcuda-leaf-p :cost cuda-scalar-tile-cost :operand cuda-operand-value
    :fenv (:denorm :preserve :nan :preserve) :partial t :expand t :floats t :trees t)

  (defun grvcuda-emit-form (op rkind vars)
    "Emit PTX instruction OP on VARS using DEFINSN/DEFREGS-derived register files and PTX mnemonic."
    (multiple-value-bind (dst-cls arg-clss) (grv-insn-reg-files 'isa.cuda::cuda op)
      (unless (and dst-cls (= (length arg-clss) (length vars)))
        (error "grvcuda: DEFINSN ~A register-file arity mismatch (~D vs ~D)" op (length arg-clss) (length vars)))
      (let ((mnem (isa.cuda::cuda-emit-op-ptx op (cuda-lane-type rkind 1))))
        `(progn
           (isa.cuda::cuda-put-lit *gc-body* ,(concatenate 'string "    " mnem " "))
           (let ((d (gc-dst ,(if (eq dst-cls :pred) 1 0))))
             (declare (type u32 d))
             ,@(loop for cls in arg-clss for v in vars collect `(gc-arg ,(if (eq cls :pred) 1 0) ,v))
             (gc-end) d)))))

  (defun grvcuda-call (op vars oks)
    (declare (ignore oks))
    (let ((tl (or (find op (grvcuda-tiles) :key (lambda (tl) (getf tl :op)) :test #'equal)
                  (error "grvcuda: no tile ~S" op))))
      (grvcuda-emit-form op (getf tl :cuda-rkind) vars)))

  (defun grvcuda-gen (plan &optional (ekind :u32))
    (grv-decl-plan-form plan
                        :ekind ekind
                        :okinds-fn (lambda (op) (grv-insn-okinds 'isa.cuda::cuda op))
                        :leaf-fn (lambda (i k) (declare (ignore k)) `(gc-val (grv-arg-of x ,i)))
                        :const-fn (lambda (v k)
                                    (if (eq k :bool) `(gc-const-bool ,(logand v 1))
                                        `(gc-const-u32 ,(ldb (byte 32 0) v))))
                        :call-fn #'grvcuda-call))

  (defun grvcuda-kind-form (name plan)
    (grv-decl-kind-form name plan :dst-place '(aref *gc-id* x) :gen-fn #'grvcuda-gen :canon-nan-fn (lambda (f) `(gc-canon-nan ,f)))))

(defmacro grvcuda-emit-op (op rkind &rest arg-vars)
  "Static-subset PTX instruction emission derived from DEFINSN/DEFREGS cuda."
  (grvcuda-emit-form op rkind arg-vars))

;;; ---- run time: PTX module buffer + shared declarative backend

(defvar *gc-m* (isa.cuda:make-cuda-module) "the PTX module written last")
(defvar *gc-body* (isa.cuda:make-cuda-module) "instruction body scratch buffer (assembled after .reg counts)")

(defun gc-reset-mod (m)
  (declare (type isa.cuda:cuda-module m))
  (setf (isa.cuda::cudm-len m) 0 (isa.cuda::cudm-next-reg m) 0
        (isa.cuda::cudm-next-pred m) 0 (isa.cuda::cudm-overflow m) 0)
  nil)

(define-grv-backend grvcuda
  :short gc :backend :cuda :mode :linear :value-mode :ssa :count-insns t
  :kind-fn grvcuda-kind-form
  :const-u32 ((v) (gc-const-u32 v))
  :const-bool ((v) (gc-const-bool v))
  :addr ((x) (grv-decl-const-addr x gc-refuse 0))
  :load ((x addr) (gc-inc) (isa.cuda::cuda-emit-global-load *gc-body* addr))
  :store ((x addr val) (gc-inc) (isa.cuda::cuda-emit-global-store *gc-body* addr val))
  :begin (() (gc-reset-mod *gc-body*) (gc-reset-mod *gc-m*))
  :overflow-p (() (/= (isa.cuda::cudm-overflow *gc-body*) 0))
  :finish (() (isa.cuda::cuda-emit-buf-kernel *gc-m* *gc-body*)))

(defun gc-end () (isa.cuda::cuda-put-lit *gc-body* ";
"))

(defun gc-dst (is-pred)
  (declare (type u8 is-pred))
  (gc-inc)
  (let ((d (if (= is-pred 1) (isa.cuda::cuda-alloc-pred *gc-body*) (isa.cuda::cuda-alloc-reg *gc-body*))))
    (declare (type u32 d))
    (isa.cuda::cuda-put-reg-ref *gc-body* is-pred d) d))

(defun gc-arg (is-pred reg)
  (declare (type u8 is-pred) (type u32 reg))
  (isa.cuda::cuda-put-lit *gc-body* ", ") (isa.cuda::cuda-put-reg-ref *gc-body* is-pred reg))

(defun gc-const-u32 (v) (declare (type u32 v)) (gc-inc) (isa.cuda::cuda-emit-const-u32 *gc-body* v))
(defun gc-const-bool (v) (declare (type u32 v)) (gc-inc) (isa.cuda::cuda-emit-const-pred *gc-body* v))

(defun gc-canon-nan (v)
  "V, or the quiet NaN #x7FC00000 where V is a NaN (derived via DEFINSN setp.nan.f + selp)."
  (declare (type u32 v))
  (let* ((q (gc-const-u32 #x7FC00000))
         (nan (grvcuda-emit-op "setp.nan.f" :bool v v)))
    (declare (type u32 q nan))
    (grvcuda-emit-op "selp" :u32 q v nan)))
