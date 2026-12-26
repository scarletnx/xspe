;;;; before.lisp - the reference PICA200's texels and pixel formats as they were written by hand, kept to judge the instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :pica-before
  (:use :cl :core)
  (:import-from :isa.pica #:pica-read32 #:pica-read-bytes #:pica-rgba #:pica-c5to8 #:pica-c8to5 #:pica-c8to1 #:pica-tile-bytes #:pica-morton8)
  (:export #:pica-pixel-decode #:pica-pixel-encode #:pica-etc1 #:pica-texel))
(in-package :pica-before)

(defun pica-c4to8 (v) (declare (type u32 v)) (logior (ash (ldb (byte 4 0) v) 4) (ldb (byte 4 0) v)))
(defun pica-c1to8 (v) (declare (type u32 v)) (* 255 (ldb (byte 1 0) v)))
(defun pica-c6to8 (v) (declare (type u32 v)) (logior (ash (ldb (byte 6 0) v) 2) (ldb (byte 2 4) v)))

(defun pica-pixel-decode (n v)
  "a pixel of colour buffer format N (its bytes as a little-endian value V) as #xAABBGGRR (common/color.h)"
  (declare (type u32 n v))
  (case n
    (0 (pica-rgba (ldb (byte 8 24) v) (ldb (byte 8 16) v) (ldb (byte 8 8) v) (ldb (byte 8 0) v)))
    (1 (pica-rgba (ldb (byte 8 16) v) (ldb (byte 8 8) v) (ldb (byte 8 0) v) 255))
    (2 (pica-rgba (pica-c5to8 (ldb (byte 5 11) v)) (pica-c6to8 (ldb (byte 6 5) v)) (pica-c5to8 (ldb (byte 5 0) v)) 255))
    (3 (pica-rgba (pica-c5to8 (ldb (byte 5 11) v)) (pica-c5to8 (ldb (byte 5 6) v)) (pica-c5to8 (ldb (byte 5 1) v))
                  (pica-c1to8 (ldb (byte 1 0) v))))
    (4 (pica-rgba (pica-c4to8 (ldb (byte 4 12) v)) (pica-c4to8 (ldb (byte 4 8) v)) (pica-c4to8 (ldb (byte 4 4) v))
                  (pica-c4to8 (ldb (byte 4 0) v))))
    (otherwise 0)))

(defun pica-pixel-encode (n c)
  "the colour C (#xAABBGGRR) as a pixel of colour buffer format N: its bytes as a little-endian value"
  (declare (type u32 n c))
  (let ((r (ldb (byte 8 0) c)) (g (ldb (byte 8 8) c)) (b (ldb (byte 8 16) c)) (a (ldb (byte 8 24) c)))
    (case n
      (0 (logior (ash r 24) (ash g 16) (ash b 8) a))
      (1 (logior (ash r 16) (ash g 8) b))
      (2 (logior (ash (ash r -3) 11) (ash (ash g -2) 5) (ash b -3)))
      (3 (logior (ash (pica-c8to5 r) 11) (ash (pica-c8to5 g) 6) (ash (pica-c8to5 b) 1) (pica-c8to1 a)))
      (4 (logior (ash (ash r -4) 12) (ash (ash g -4) 8) (ash (ash b -4) 4) (ash a -4)))
      (otherwise 0))))

(defun pica-etc1 (hi lo x y)
  "texel (X, Y) of a 4x4 ETC1 block whose 64-bit word is HI:LO, as #x00BBGGRR [SCARLETNX] (snx_ctr_etc1, from
   Azahar's etc1.cpp)"
  (declare (type u32 hi lo x y))
  (let* ((texel (+ (* 4 x) y))
         (flip (ldb (byte 1 0) hi)) (diff (ldb (byte 1 1) hi))
         (u (if (= flip 1) y x))                ; the half's coordinate
         (second (if (>= u 2) 1 0))
         (table (if (= second 0) (ldb (byte 3 5) hi) (ldb (byte 3 2) hi)))
         (small (case table (0 2) (1 5) (2 9) (3 13) (4 18) (5 24) (6 33) (otherwise 47)))
         (large (case table (0 8) (1 17) (2 29) (3 42) (4 60) (5 80) (6 106) (otherwise 183)))
         (m (if (= (ldb (byte 1 texel) lo) 1) large small))
         (modifier (if (= (ldb (byte 1 (+ 16 texel)) lo) 1) (- m) m))
         (out 0))
    (declare (type u32 out) (type s32 modifier))
    (dotimes (i 3)
      (let* ((at (- 27 (* 8 i)))               ; bit 59 - 8i of the 64-bit word, in HI
             (c (if (= diff 1)
                    (let* ((base (ldb (byte 5 at) hi)) (d (ldb (byte 3 (- at 3)) hi))
                           (sum (if (= second 1) (+ base (if (>= d 4) (- d 8) d)) base)))
                      ;; the reference's c5to8 of the sum's low byte, out of range sums included
                      (let ((s8 (ldb (byte 8 0) sum))) (ldb (byte 8 0) (logior (ash s8 3) (ash s8 -2)))))
                    (pica-c4to8 (ldb (byte 4 (- 28 (* 8 i) (* 4 second))) hi))))
             (v (+ c modifier)))
        (declare (type s32 v))
        (setq out (logior out (ash (if (< v 0) 0 (if (> v 255) 255 v)) (* 8 i))))))
    out))

(defun pica-texel (address width n x y)
  "texel (X, Y) (Y from the tiles' first row, the image's bottom) of the texture of format N, WIDTH texels
   wide, at physical ADDRESS, as #xAABBGGRR [SCARLETNX] (snx_ctr_texel)"
  (declare (type u32 address width n x y))
  (let* ((tile (pica-tile-bytes n))
         (base (wrap 32 (+ address (* (floor y 8) tile (floor width 8)) (* (floor x 8) tile))))
         (fx (logand x 7)) (fy (logand y 7)))
    (cond
      ((= tile 0) 0)
      ((or (= n 12) (= n 13))
       (let* ((size (if (= n 13) 16 8)) (sub (+ (floor fx 4) (* 2 (floor fy 4))))
              (at (wrap 32 (+ base (* sub size)))) (bx (logand fx 3)) (by (logand fy 3))
              (alpha (if (= n 13)
                         (let ((k (* 4 (+ (* bx 4) by))))
                           (pica-c4to8 (if (< k 32) (ldb (byte 4 k) (pica-read32 at))
                                           (ldb (byte 4 (- k 32)) (pica-read32 (+ at 4))))))
                         255))
              (word (if (= n 13) (wrap 32 (+ at 8)) at)))
         (logior (pica-etc1 (pica-read32 (+ word 4)) (pica-read32 word) bx by) (ash alpha 24))))
      (t
       (let ((index (pica-morton8 fx fy)))
         (case n
           (0 (pica-pixel-decode 0 (pica-read-bytes (+ base (* 4 index)) 4)))
           (1 (pica-pixel-decode 1 (pica-read-bytes (+ base (* 3 index)) 3)))
           (2 (pica-pixel-decode 3 (pica-read-bytes (+ base (* 2 index)) 2)))
           (3 (pica-pixel-decode 2 (pica-read-bytes (+ base (* 2 index)) 2)))
           (4 (pica-pixel-decode 4 (pica-read-bytes (+ base (* 2 index)) 2)))
           (5 (let ((v (pica-read-bytes (+ base (* 2 index)) 2)))
                (pica-rgba (ldb (byte 8 8) v) (ldb (byte 8 8) v) (ldb (byte 8 8) v) (ldb (byte 8 0) v))))
           (6 (let ((v (pica-read-bytes (+ base (* 2 index)) 2))) (pica-rgba (ldb (byte 8 8) v) (ldb (byte 8 0) v) 0 255)))
           (7 (let ((v (pica-read-bytes (+ base index) 1))) (pica-rgba v v v 255)))
           (8 (pica-rgba 0 0 0 (pica-read-bytes (+ base index) 1)))
           (9 (let ((v (pica-read-bytes (+ base index) 1)))
                (let ((i (pica-c4to8 (ldb (byte 4 4) v)))) (pica-rgba i i i (pica-c4to8 (ldb (byte 4 0) v))))))
           (10 (let* ((v (pica-read-bytes (+ base (floor index 2)) 1))
                      (i (pica-c4to8 (if (= (logand index 1) 1) (ldb (byte 4 4) v) (ldb (byte 4 0) v)))))
                 (pica-rgba i i i 255)))
           (otherwise
            (let ((v (pica-read-bytes (+ base (floor index 2)) 1)))
              (pica-rgba 0 0 0 (pica-c4to8 (if (= (logand index 1) 1) (ldb (byte 4 4) v) (ldb (byte 4 0) v))))))))))))

