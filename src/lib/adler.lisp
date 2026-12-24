;;;; adler.lisp - Adler-32 [RFC1950] over guest memory.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One text for every host (core/step.lisp) in the steps of core/crypto/dotstep.lisp: the instructions that the build found
;;;; for them, or the sums as they stand.

(in-package :lib)

;; the Adler-32 of the N bytes at EA after INIT's. A is 1 and the bytes' sum, B the sum of all the values that A had: over
;; 16 bytes 16 times the A before them and the bytes with the weights 16 to 1. So three sums in four lanes go on: of the
;; bytes (S), of S before each 16 bytes (T), of the weighted bytes (V). In 5552 bytes no sum passes 32 bits (zlib's NMAX);
;; then both are taken modulo 65521
(define-kernel adler32-update (init ea n)
  (declare (type u32 init ea n))
  (let ((a (logand init #xFFFF)) (b (ash init -16)) (p ea) (rem n))
    (declare (type u32 a b p rem))
    (loop while (> rem 0) do
      (let ((many (min 5552 rem)) (s0 0) (s1 0) (s2 0) (s3 0) (t0 0) (t1 0) (t2 0) (t3 0) (v0 0) (v1 0) (v2 0) (v3 0))
        (declare (type u32 many s0 s1 s2 s3 t0 t1 t2 t3 v0 v1 v2 v3))
        (setq rem (- rem many) b (+ b (* a (logand many #xFFFFFFF0))))
        (dotimes (i (ash many -4))
          (with-step-words (8 p x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15)
            (multiple-value-setq (t0 t1 t2 t3) (words-add t0 t1 t2 t3 s0 s1 s2 s3))
            (multiple-value-setq (s0 s1 s2 s3)
              (bytes-dot s0 s1 s2 s3 x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15 1 1 1 1 1 1 1 1 1 1 1 1 1
                  1 1 1))
            (multiple-value-setq (v0 v1 v2 v3)
              (bytes-dot v0 v1 v2 v3 x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15 16 15 14 13 12 11 10 9 8 7
                  6 5 4 3 2 1)))
          (setq p (+ p 16)))
        (setq a (+ a s0 s1 s2 s3) b (+ b (* 16 (+ t0 t1 t2 t3)) v0 v1 v2 v3))
        (dotimes (i (logand many 15))
          (setq a (+ a (mem-read 8 p)) b (+ b a) p (+ p 1)))
        (setq a (mod a 65521) b (mod b 65521))))
    (logior (ash b 16) a)))

(defun adler32 (ea n)
  "RFC 1950 Adler-32 checksum over N guest bytes at EA."
  (declare (type u32 ea n))
  (adler32-update 1 ea n))
