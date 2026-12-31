;;;; eqearly.lisp - the prover's equality of two vectors ends at the first bit that cannot agree (BV-EQ).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ACKERMANN compares each two addresses that a question reads: 32 loads from one register make 496 pairs. Two sums of
;;;; one base and constants of their own have a bit in which they cannot agree, known from the graph alone. The bits
;;;; above it, built as before, filled the graph of A32's VLD1 of four registers, so that it had no plan.
(in-package :isel)

(aig-reset)
(let* ((x (bv-input 32)) (n0 0) (known 0) (pairs 0)
       (at (loop for k below 64 collect (byte-address x k))))
  (setq n0 (aig-nodes))
  (loop for (a . rest) on at
        do (dolist (b rest) (incf pairs) (when (eql (bv-eq a b) 0) (incf known))))
  ;; 71043 nodes; 182949 when the comparison goes on to the top bit
  (format t "~D pairs of 64 addresses, ~D known to differ, at most 100000 nodes made: ~A~%" pairs known
          (<= (- (aig-nodes) n0) 100000))
  (format t "an address is itself: ~D; two registers may be equal: ~A~%" (bv-eq (first at) (first at))
          (if (> (bv-eq x (bv-input 32)) 1) "a question" "no question")))
