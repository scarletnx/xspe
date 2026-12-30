;;;; veccover.lisp - host-neutral isel wiring for DEFINSN-derived SAT-verified vector covers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Connects core/veccover.lisp to the selector (PROVE-SAME, PERM-TILE-BYTES, PERM-COVER, GF2-COVER,
;;;; VEC-LANE-COVER-BODY, and effort-neutral per-tile-list caches) so any host layer delegates splat,
;;;; bit-gather, bit-expand, widened lanes, nibble/LUT lookup, and GF(2) covering in one call.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(isel-vec-prove isel-vec-splat-tiles isel-vec-special-tiles isel-vec-byte-lookup-tile
            isel-vec-widened-cover isel-vec-lane-cover))

  (defun vec-lane-width (body w params)
    (let* ((outer *uwidth-leaf*)
           (*uwidth-leaf* (lambda (x) (if (member x params) w (and outer (funcall outer x))))))
      (uwidth body)))

  (defvar *isel-vec-splat-cache* nil "((tiles . ((tile width) ...)) ...), <= 8 cached tile sets")
  (defvar *isel-vec-special-cache* nil "(((tiles prefer-p cost-fn cost-cpu) . plist) ...), <= 8 cached tile sets")

  (defun isel-vec-prove (a b fields reg-width)
    "SAT equivalence check for DEFINSN-derived vector tile classification."
    (eq (car (prove-same a b :fields fields :reg-width reg-width)) :proved))

  (defun isel-vec-splat-tiles (tiles)
    "((tile w) ...): SAT-verified :v128 splat tiles discovered from TILES's DEFINSN bodies, cached per tile list."
    (let* ((ct (canonical-tiles tiles))
           (hit (assoc ct *isel-vec-splat-cache* :test #'eq)))
      (if hit
          (cdr hit)
          (let ((found (perm-uncounted
                        (lambda ()
                          (vec-splat-tiles ct #'perm-tile-bytes *lane-widths* #'isel-vec-prove)))))
            (setq *isel-vec-splat-cache*
                  (cons (cons ct found)
                        (if (>= (length *isel-vec-splat-cache*) 8)
                            (subseq *isel-vec-splat-cache* 0 7)
                            *isel-vec-splat-cache*)))
            found))))

  (defun isel-vec-special-tiles (tiles &key prefer-p (cost-fn *tile-cost*))
    "SAT-verified special vector tiles (:shl16 :b2m :mskb :k2r :m2b :byte-lookup :byte-lookup-oob)
     discovered from TILES's DEFINSN bodies, cached per (tiles prefer-p cost-fn cost-cpu)."
    (let* ((ct (canonical-tiles tiles))
           (hit (find-if (lambda (e)
                           (and (eq (first (car e)) ct)
                                (eq (second (car e)) prefer-p)
                                (eq (third (car e)) cost-fn)
                                (eq (fourth (car e)) core:*cost-cpu*)))
                         *isel-vec-special-cache*)))
      (if hit
          (cdr hit)
          (let ((found (perm-uncounted
                        (lambda ()
                          (vec-special-tiles ct cost-fn :prefer-p prefer-p :prove-fn #'isel-vec-prove)))))
            (setq *isel-vec-special-cache*
                  (cons (cons (list ct prefer-p cost-fn core:*cost-cpu*) found)
                        (if (>= (length *isel-vec-special-cache*) 8)
                            (subseq *isel-vec-special-cache* 0 7)
                            *isel-vec-special-cache*)))
            found))))

  (defun isel-vec-byte-lookup-tile (tiles &key prefer-p (cost-fn *tile-cost*))
    "-> (values tile oob-kind) for the host's SAT-verified 16-byte lookup tile in TILES."
    (let ((sp (isel-vec-special-tiles tiles :prefer-p prefer-p :cost-fn cost-fn)))
      (values (getf sp :byte-lookup) (getf sp :byte-lookup-oob))))

  (defun isel-vec-cover-ops ()
    "Selector callback table passed to core/veccover.lisp."
    (list :static-p #'static-p
          :plan-cost *plan-cost*
          :tile-cost *tile-cost*
          :leaf-cost *leaf-cost*
          :tile-source *tile-source*
          :cover #'cover
          :simp #'simp
          :cover-lane-body #'cover-lane-body
          :perm-plan #'perm-plan
          :whole-plan #'vec-whole-plan
          :perm-cover #'perm-cover
          :perm-split-cover #'perm-split-cover
          :perm-gather-bytes #'perm-gather-bytes
          :perm-lane-hoist #'perm-lane-gather-hoist
          :perm-lane-bytes #'perm-lane-gather-bytes
          :even-odd-plan (lambda (w params body lane arg-plans &key require-written parts)
                           (vec-split-plan w params body lane arg-plans :parts parts :require-written require-written
                                           :whole-plan-fn #'vec-whole-plan :width-fn #'vec-lane-width))
          :shared-cost #'writes-shared-cost
          :mentions-p #'mentions-p
          :lane-normal #'lane-normal
          :lane-values #'lane-values
          :lane-registers #'lane-registers
          :byte-table #'byte-function-table
          :nibble-split #'nibble-split
          :nibble-sign-sym #'nibble-sign-symmetric-p
          :byte-chunks #'byte-table-chunks
          :whole-plan #'vec-whole-plan
          :vmap-parts #'vmap-parts
          :bitwise-as-lanes #'bitwise-as-lanes
          :lane-cover-body #'vec-lane-cover-body))

  (defun isel-vec-widened-cover (tiles w params body arg-plans width-tiles-fn leaf-cost-fn alts-fn wide-tiles
                                 &key tile-filter bind-target (require-written t) simp-body-p)
    "Host-neutral widened lane cover (2*W bits: halves, even/odd, or wide vector registers)."
    (vec-widened-cover (isel-vec-cover-ops) tiles w params body arg-plans
                       width-tiles-fn leaf-cost-fn alts-fn wide-tiles
                       :tile-filter tile-filter :bind-target bind-target
                       :require-written require-written :simp-body-p simp-body-p))

  (defun isel-vec-lane-cover (tiles width-tiles-fn leaf-cost-fn alts-fn expr kind leaves memo
                              &key wide-tiles-fn prefer-p (cost-fn *tile-cost*) static-vmap-leaf
                                   widened-tile-filter widened-bind-target
                                   (widened-require-written t) widened-simp-body-p)
    "Host-neutral :v128 vector lane cover (splat, permute, bit-gather, bit-expand, lane/widened,
     nibble/LUT lookup, and GF(2) affine holes) derived from TILES's DEFINSN semantics."
    (let ((ops (isel-vec-cover-ops)))
      (multiple-value-bind (c p exact)
          (vec-lane-cover-1 ops tiles *lane-widths*
                            (lambda () (isel-vec-splat-tiles tiles))
                            (lambda () (isel-vec-special-tiles tiles :prefer-p prefer-p :cost-fn cost-fn))
                            (lambda () (isel-vec-byte-lookup-tile tiles :prefer-p prefer-p :cost-fn cost-fn))
                            width-tiles-fn leaf-cost-fn alts-fn wide-tiles-fn
                            expr kind leaves memo
                            :static-vmap-leaf static-vmap-leaf
                            :widened-tile-filter widened-tile-filter
                            :widened-bind-target widened-bind-target
                            :widened-require-written widened-require-written
                            :widened-simp-body-p widened-simp-body-p)
        (if exact
            (values c p t)
            (multiple-value-bind (gc gp) (gf2-cover tiles expr kind leaves memo c)
              (if gc (values gc gp) (values c p))))))))
