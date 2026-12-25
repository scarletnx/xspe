;;;; adlerstep.lisp - the steps of Adler-32: byte sums and weighted byte dot products (core/step.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each step is a pure function of words over a 16-byte block; the build finds the host instructions
;;;; that compute it (core/stepplan.lisp). Sixteen bytes contribute their sum to A and their linearly
;;;; weighted sum (weights 16 down to 1, which fit in 6 bits and stay non-negative in signed lanes)
;;;; to B. lib/adlerhw.lisp writes Adler-32 once in these steps and falls back to 8-byte parallel Lisp
;;;; where no host step is present.

(in-package :core)

;; four 32-bit accumulators plus four 4-byte dot products of 16 unsigned bytes and 16 6-bit weights
(define-step adler-dot4
  (32 (a0 a1 a2 a3)
      (8 x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15)
      (6 y0 y1 y2 y3 y4 y5 y6 y7 y8 y9 y10 y11 y12 y13 y14 y15))
  (values (wrap 32 (+ a0 (* x0 y0) (* x1 y1) (* x2 y2) (* x3 y3)))
          (wrap 32 (+ a1 (* x4 y4) (* x5 y5) (* x6 y6) (* x7 y7)))
          (wrap 32 (+ a2 (* x8 y8) (* x9 y9) (* x10 y10) (* x11 y11)))
          (wrap 32 (+ a3 (* x12 y12) (* x13 y13) (* x14 y14) (* x15 y15)))))

;; eight 16-bit pairwise sums of unsigned-byte times 6-bit-weight products (max 2*255*63 = 32130 < 32768)
(define-step adler-mad-u8
  (16 (8 x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15)
      (6 y0 y1 y2 y3 y4 y5 y6 y7 y8 y9 y10 y11 y12 y13 y14 y15))
  (values (+ (* x0 y0) (* x1 y1))
          (+ (* x2 y2) (* x3 y3))
          (+ (* x4 y4) (* x5 y5))
          (+ (* x6 y6) (* x7 y7))
          (+ (* x8 y8) (* x9 y9))
          (+ (* x10 y10) (* x11 y11))
          (+ (* x12 y12) (* x13 y13))
          (+ (* x14 y14) (* x15 y15))))

;; four 32-bit pairwise sums of 15-bit products
(define-step adler-mad-s16
  (32 (15 x0 x1 x2 x3 x4 x5 x6 x7)
      (15 y0 y1 y2 y3 y4 y5 y6 y7))
  (values (wrap 32 (+ (* x0 y0) (* x1 y1)))
          (wrap 32 (+ (* x2 y2) (* x3 y3)))
          (wrap 32 (+ (* x4 y4) (* x5 y5)))
          (wrap 32 (+ (* x6 y6) (* x7 y7)))))

;; sums of absolute differences of low 8 and high 8 bytes against the bytes of two 60-bit words, as two 64-bit lanes
(define-step adler-sad2
  (64 (8 x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15)
      (60 z0 z1))
  (values (+ (abs (- x0 (ldb (byte 8 0) z0))) (abs (- x1 (ldb (byte 8 8) z0)))
             (abs (- x2 (ldb (byte 8 16) z0))) (abs (- x3 (ldb (byte 8 24) z0)))
             (abs (- x4 (ldb (byte 8 32) z0))) (abs (- x5 (ldb (byte 8 40) z0)))
             (abs (- x6 (ldb (byte 8 48) z0))) (abs (- x7 (ldb (byte 8 56) z0))))
          (+ (abs (- x8 (ldb (byte 8 0) z1))) (abs (- x9 (ldb (byte 8 8) z1)))
             (abs (- x10 (ldb (byte 8 16) z1))) (abs (- x11 (ldb (byte 8 24) z1)))
             (abs (- x12 (ldb (byte 8 32) z1))) (abs (- x13 (ldb (byte 8 40) z1)))
             (abs (- x14 (ldb (byte 8 48) z1))) (abs (- x15 (ldb (byte 8 56) z1))))))

;; widening pairwise unsigned byte sums into eight 16-bit lanes
(define-step adler-pad-u8
  (16 (8 x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15))
  (values (+ x0 x1) (+ x2 x3) (+ x4 x5) (+ x6 x7)
          (+ x8 x9) (+ x10 x11) (+ x12 x13) (+ x14 x15)))

;; widening pairwise 16-bit sums accumulated into four 32-bit lanes
(define-step adler-pad-u16-acc
  (32 (a0 a1 a2 a3)
      (16 p0 p1 p2 p3 p4 p5 p6 p7))
  (values (wrap 32 (+ a0 p0 p1))
          (wrap 32 (+ a1 p2 p3))
          (wrap 32 (+ a2 p4 p5))
          (wrap 32 (+ a3 p6 p7))))

;; widening products of 8 unsigned bytes and 8 6-bit weights accumulated into eight 16-bit lanes
(define-step adler-mlal8
  (16 (a0 a1 a2 a3 a4 a5 a6 a7)
      (8 x0 x1 x2 x3 x4 x5 x6 x7)
      (6 y0 y1 y2 y3 y4 y5 y6 y7))
  (values (wrap 16 (+ a0 (* x0 y0)))
          (wrap 16 (+ a1 (* x1 y1)))
          (wrap 16 (+ a2 (* x2 y2)))
          (wrap 16 (+ a3 (* x3 y3)))
          (wrap 16 (+ a4 (* x4 y4)))
          (wrap 16 (+ a5 (* x5 y5)))
          (wrap 16 (+ a6 (* x6 y6)))
          (wrap 16 (+ a7 (* x7 y7)))))
