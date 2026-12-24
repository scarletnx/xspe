;;;; dotstep.lisp - the steps of a weighted sum of bytes: products of small numbers, added up in lanes (core/step.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Adler-32 is two sums of bytes, one with weights (src/lib/adler.lisp). A CPU may have the whole step (BYTES-DOT: A64's
;;;; UDOT, x86's VPDPBUSD, AltiVec's VMSUMUBM) or parts of it: x86 adds products in pairs, to 16 bits and to 32, older A64
;;;; multiplies to 16 bits and adds pairs up. A word's width here says how large it may be (core/step.lisp): the weights
;;;; have 5 bits, so that two products stay under 15.

(in-package :core)

;; A plus the products of the first four of X and Y, B plus those of the next four, and so on
(define-step bytes-dot (32 (a b c d) (8 x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15)
                           (5 y0 y1 y2 y3 y4 y5 y6 y7 y8 y9 y10 y11 y12 y13 y14 y15))
  (multiple-value-bind (p0 p1 p2 p3 p4 p5 p6 p7) (bytes-pairs x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15
      y0 y1 y2 y3 y4 y5 y6 y7 y8 y9 y10 y11 y12 y13 y14 y15)
    (pairs-add a b c d p0 p1 p2 p3 p4 p5 p6 p7)))

;; X0 Y0 + X1 Y1, X2 Y2 + X3 Y3, and so on
(define-step bytes-pairs (16 (8 x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15)
    (5 y0 y1 y2 y3 y4 y5 y6 y7 y8 y9 y10 y11 y12 y13 y14 y15))
  (multiple-value-bind (p0 p1 p2 p3 p4 p5 p6 p7) (bytes-times-low x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14
      x15 y0 y1 y2 y3 y4 y5 y6 y7 y8 y9 y10 y11 y12 y13 y14 y15)
    (multiple-value-bind (q0 q1 q2 q3 q4 q5 q6 q7) (bytes-times-high x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13
        x14 x15 y0 y1 y2 y3 y4 y5 y6 y7 y8 y9 y10 y11 y12 y13 y14 y15)
      (pairs-sum p0 p1 p2 p3 p4 p5 p6 p7 q0 q1 q2 q3 q4 q5 q6 q7))))
(define-step bytes-times-low (16 (8 x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15)
    (5 y0 y1 y2 y3 y4 y5 y6 y7 y8 y9 y10 y11 y12 y13 y14 y15))
  (values (* x0 y0) (* x1 y1) (* x2 y2) (* x3 y3) (* x4 y4) (* x5 y5) (* x6 y6) (* x7 y7)))
(define-step bytes-times-high (16 (8 x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15)
    (5 y0 y1 y2 y3 y4 y5 y6 y7 y8 y9 y10 y11 y12 y13 y14 y15))
  (values (* x8 y8) (* x9 y9) (* x10 y10) (* x11 y11) (* x12 y12) (* x13 y13) (* x14 y14) (* x15 y15)))
(define-step pairs-sum (16 (p0 p1 p2 p3 p4 p5 p6 p7) (q0 q1 q2 q3 q4 q5 q6 q7))
  (values (wrap 16 (+ p0 p1)) (wrap 16 (+ p2 p3)) (wrap 16 (+ p4 p5)) (wrap 16 (+ p6 p7)) (wrap 16 (+ q0 q1))
      (wrap 16 (+ q2 q3)) (wrap 16 (+ q4 q5)) (wrap 16 (+ q6 q7))))

;; A plus the first two of P, B plus the next two, and so on
(define-step pairs-add (32 (a b c d) (15 p0 p1 p2 p3 p4 p5 p6 p7))
  (multiple-value-bind (q0 q1 q2 q3) (words-dot p0 p1 p2 p3 p4 p5 p6 p7 1 1 1 1 1 1 1 1)
      (words-add a b c d q0 q1 q2 q3)))
(define-step words-dot (32 (15 p0 p1 p2 p3 p4 p5 p6 p7) (15 q0 q1 q2 q3 q4 q5 q6 q7))
  (values (+ (* p0 q0) (* p1 q1)) (+ (* p2 q2) (* p3 q3)) (+ (* p4 q4) (* p5 q5)) (+ (* p6 q6) (* p7 q7))))
(define-step words-add (32 (a b c d) (q0 q1 q2 q3))
  (values (wrap 32 (+ a q0)) (wrap 32 (+ b q1)) (wrap 32 (+ c q2)) (wrap 32 (+ d q3))))
