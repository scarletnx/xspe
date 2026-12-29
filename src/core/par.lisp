;;;; par.lisp - independent loops: the declaration that lets ctil run a loop's iterations in lanes and workers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;;   (dotimes (i n)
;;;;     (declare (independent))
;;;;     body)
;;;;
;;;; says what the algorithm is: no iteration reads what another writes, and the body leaves only by
;;;; its end. It is a fact of the description, not a plan: a loop over the pixels of a tile, over
;;;; the tiles of a picture. ctil's planner maps the loop onto the host (docs/ctil.md, "Independent
;;;; loops"): a leaf body (arithmetic, arrays and slots, no call, no loop) into the host's SIMD lanes,
;;;; the outermost other one onto the resolute's workers (threads), each iteration a call of the body
;;;; with the outer variables it reads, by value. The evaluator and ECL run it as the DOTIMES it is.
;;;;
;;;; (declare (independent :lanes)) says besides that the loop is not for workers: it is the short inner part of a loop
;;;; that is run often, and to hand its iterations out costs more than they do, whatever the body is.
;;;;
;;;; A worker's own state (a scratch struct, a row of lanes) is an element of an array indexed by
;;;; (PAR-WORKER): the number of the worker that runs the iteration, 0 to +PAR-WORKERS-MAX+ - 1, and 0
;;;; outside a loop, in the evaluator and in ECL. Two iterations on one worker run one after the
;;;; other, so a worker's element is never shared.

(in-package :core)

;; ECL and ctil's evaluator take it as a declaration of no meaning; ctil's lowering reads it
(declaim (declaration independent))

(defconstant +par-workers-max+ 32 "the workers at most (CTIL_PAR_WORKERS_MAX, ctilrt.h)")

(defun par-worker ()
  "the number of the worker that runs the current iteration of an independent loop: 0 here (ctil
   lowers the call to the resolute's)"
  0)

(define-host-setting "PAR_WORKERS" "N"
  "the worker threads of the description's independent loops (docs/ctil.md; default: the online CPUs, at most 32)"
  :when (:not (:os :dos)))

(defun scan-into (dst fn seq &key (initial-value 0) inclusive)
  "Prefix scan of SEQ into DST using binary associative FN (exclusive by default, or :INCLUSIVE T).
   Returns the total reduction across all processed elements. ctil lowers this directly over fused
   sequence views (e.g. (scan-into dst #'+ (reverse src)) for zero-allocation suffix sums)."
  (let ((acc initial-value)
        (n (min (length dst) (length seq))))
    (dotimes (i n acc)
      (let ((v (elt seq i)))
        (cond (inclusive
               (setq acc (funcall fn acc v))
               (setf (aref dst i) acc))
              (t
               (setf (aref dst i) acc)
               (setq acc (funcall fn acc v))))))))
