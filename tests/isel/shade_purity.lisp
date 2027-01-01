;;;; shade_purity.lisp - fail-safe pure-by-declaration, runtime shade-* sweep, effectful DCE/CSE guards.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(defun dummy-unregistered-stub (x)
  "Undeclared stub returning a constant: must NEVER be treated as pure/static."
  (declare (ignore x))
  0)

(let ((fails 0))
  (flet ((check (what ok)
           (format t "~A: ~:[FAIL~;ok~]~%" what ok)
           (unless ok (incf fails))))

    ;; 1. Fail-safe default: an undeclared function (even a constant-returning stub) is never static/plain
    (check "undeclared not pure-op-p" (not (pure-op-p 'dummy-unregistered-stub)))
    (check "undeclared not static-p" (not (static-p '(dummy-unregistered-stub 1))))
    (check "undeclared not plain-calls-p" (not (plain-calls-p '(dummy-unregistered-stub 1))))
    (check "undeclared static-fold keeps call"
           (equal (static-fold '(dummy-unregistered-stub 1)) '(dummy-unregistered-stub 1)))
    (check "declared pure static-p" (and (pure-op-p '+) (pure-op-p 'wrap) (static-p '(wrap 32 (+ 1 2)))))
    (check "declared pure plain-calls-p" (plain-calls-p '(wrap 32 (+ 1 2))))
    (check "eval-safe-p rejects shade-* and undeclared"
           (and (not (eval-safe-p '(shade-warp-ballot 1)))
                (not (eval-safe-p '(shade-surf-store 0 0 0 0 0 0 0 0)))
                (not (eval-safe-p '(dummy-unregistered-stub 1)))
                (eval-safe-p '(wrap 32 (+ 1 2)))))
    (check "gf2-walk descends WHEN/UNLESS and rejects CL macros/effects"
           (and (equal (gf2-walk '(when (:reg 1) (logxor (:reg 2) 1)) nil) '((:reg 1) (:reg 2)))
                (equal (gf2-walk '(unless (:reg 1) (logxor (:reg 2) 1)) nil) '((:reg 1) (:reg 2)))
                (eq (gf2-walk '(cond ((:reg 1) 1) (t 0)) nil) :none)
                (eq (gf2-walk '(shade-surf-store 0 0 0 0 0 0 0 0) nil) :none)
                (equal (gf2-walk '(logxor (shade-warp-ballot 1) (:reg 1)) nil)
                       '((shade-warp-ballot 1) (:reg 1)))))
    (check "commute-pair-needed-p skips keyword IR leaves and flags impure calls"
           (and (not (core:commute-pair-needed-p '(:reg 0) '(:reg 1) #'static-p nil))
                (not (core:commute-pair-needed-p '(:vreg 1) '(:vreg 2) #'static-p nil))
                (not (core:commute-pair-needed-p '(:slot pc 64) '(:reg 0) #'static-p nil))
                (not (core:commute-pair-needed-p '(+ (:reg 0) 1) '(:reg 1) #'static-p nil))
                (core:commute-pair-needed-p '(le-mem 32 (:reg 0)) '(:reg 1) #'static-p nil)
                (core:commute-pair-needed-p '(shade-warp-ballot 1) '(:reg 1) #'static-p nil)
                (core:commute-pair-needed-p '(dummy-unregistered-stub 1) '(:reg 1) #'static-p nil)))

    ;; 2. Sweep EVERY runtime shading primitive registered via DEFSHADE-OP with all-constant arguments
    (let ((n-rt (length *shade-runtime-ops*))
          (n-eff 0) (n-read 0)
          (bad-pure nil) (bad-static nil) (bad-plain nil) (bad-fold nil)
          (bad-pform nil) (bad-eff nil) (bad-dce nil))
      (dolist (entry *shade-runtime-ops*)
        (let* ((op (car entry))
               (eff (cdr entry))
               (def #+ctil (core::%fn-lambda op) #-ctil nil)
               (arity (if def (length (car def)) 1))
               (call (cons op (make-list arity :initial-element 0))))
          (when (pure-op-p op) (push op bad-pure))
          (when (static-p call) (push op bad-static))
          (when (plain-calls-p call) (push op bad-plain))
          (unless (equal (static-fold call) call) (push op bad-fold))
          (when (pure-form-p call nil) (push op bad-pform))
          (if eff
              (progn
                (incf n-eff)
                (unless (and (effect-op-p op)
                             (member (symbol-name op) *effectful-vocabulary* :test #'string=))
                  (push op bad-eff))
                (let* ((w (symexec (list `(let ((unused ,call)) (setf (:reg 1) 5)))))
                       (kept (loop for (place) in w
                                   when (and (consp place) (eq (car place) :effect) (eq (second place) op))
                                     collect op)))
                  (unless kept (push op bad-dce))))
              (progn
                (incf n-read)
                (when (effect-op-p op) (push op bad-eff))))))
      (check "runtime shade-* count >= 32" (>= n-rt 32))
      (check "runtime shade-* effectful count >= 11" (>= n-eff 11))
      (check "runtime shade-* value-op count >= 21" (>= n-read 21))
      (check "runtime shade-* none pure-op-p" (null bad-pure))
      (check "runtime shade-* none static-p" (null bad-static))
      (check "runtime shade-* none plain-calls-p" (null bad-plain))
      (check "runtime shade-* none static-fold" (null bad-fold))
      (check "runtime shade-* none pure-form-p" (null bad-pform))
      (check "runtime shade-* effect flags exact" (null bad-eff))
      (check "runtime shade-* effectful kept by symexec DCE" (null bad-dce)))

    ;; 3. Explicitly pure shade-* math/packing helpers remain pure & foldable
    (let ((pure-shade '(shade-cond-mask shade-atomic-step shade-pack-unorm8 shade-pack-snorm8
                        shade-pack-unorm16 shade-pack-half shade-unpack-unorm8 shade-unpack-snorm8
                        shade-unpack-unorm16 shade-unpack-half shade-srgb-encode shade-srgb-decode
                        shade-texel shade-texel-code shade-texel-signed shade-texel-value
                        shade-twice-if shade-half-nearest)))
      (check "pure shade-* helpers declared pure" (every #'pure-op-p pure-shade)))

    ;; 4. E-graph marks undeclared & runtime shade-* ops never-static
    (let* ((g (eg-new))
           (c-bal (eg-add g '(shade-warp-ballot 1)))
           (c-act (eg-add g '(shade-warp-active)))
           (c-unk (eg-add g '(dummy-unregistered-stub 1)))
           (c-add (eg-add g '(+ 1 2))))
      (check "egraph shade-warp-ballot non-static" (= (egc-static c-bal) 0))
      (check "egraph shade-warp-active non-static" (= (egc-static c-act) 0))
      (check "egraph undeclared stub non-static" (= (egc-static c-unk) 0))
      (check "egraph pure (+ 1 2) static" (= (egc-static c-add) 1)))

    ;; 5. GRV side-effect and subgroup CSE/DCE invariants
    (let ((eff-kinds '("store" "image-store" "image-store4" "lds-store" "local-store"
                       "atomic-add" "atomic-and" "atomic-or" "atomic-binop" "atomic-cas"
                       "lds-atomic-binop" "lds-atomic-cas" "image-atomic" "bar-red"
                       "mesh-set-counts" "mesh-emit-prim" "mesh-out-store" "mesh-prim-store"
                       "task-emit-mesh" "tess-patch-store" "tess-out-store" "kill"))
          (nocse-kinds '("ballot" "shfl" "quad-swap" "quad-bcast" "bar-red"
                         "atomic-binop" "atomic-cas" "lds-atomic-binop" "lds-atomic-cas"
                         "image-atomic")))
      (check "grv effectful kinds marked :effect t :fold nil"
             (every (lambda (nm)
                      (let ((k (core::grv-kind-number nm)))
                        (and (= (aref *grv-kind-effect* k) 1)
                             (= (aref *grv-kind-folds* k) 0))))
                    eff-kinds))
      (check "grv subgroup/atomic kinds marked :cse nil :fold nil"
             (every (lambda (nm)
                      (let ((k (core::grv-kind-number nm)))
                        (and (= (aref *grv-kind-cse* k) 0)
                             (= (aref *grv-kind-folds* k) 0))))
                    nocse-kinds))))

  (format t "shade_purity: ~:[FAIL (~D)~;ok~]~%" (= fails 0) fails)
  (unless (= fails 0) (error "shade_purity failed: ~D" fails)))
