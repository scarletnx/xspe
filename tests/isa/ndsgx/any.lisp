;;;; any.lisp - random rendering registers, texture and palette memory and polygons of the DS's 3D engine, for the tests that draw
;;;; them two ways (draw.lisp, tests/present/dsrules.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ndsgx)

(declaim (type u64 *any-seed*) (type (simple-array (unsigned-byte 16) (262144)) *tex-mem*)
         (type (simple-array (unsigned-byte 16) (49152)) *pal-mem*))
(defvar *tex-mem* (make-array 262144 :element-type '(unsigned-byte 16) :initial-element 0))
(defvar *pal-mem* (make-array 49152 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *any-seed* 20261224)
(defun any-below (n)
  "a random number below N (xorshift64): a memory filled with them repeats at no distance"
  (declare (type u32 n))
  (let ((x *any-seed*))
    (declare (type u64 x))
    (setq x (logxor x (wrap 64 (ash x 13))))
    (setq x (logxor x (ash x -7)))
    (setq x (logxor x (wrap 64 (ash x 17))))
    (setq *any-seed* x)
    (wrap 32 (mod (ash x -16) n))))

;;; the board's memories: 512 KiB of texture image and 96 KiB of palette, 0 past their end (src/sys/nds/vram.lisp)
(defun gx-tex-read (gx width offset)
  (declare (type gx gx) (type u8 width) (type u32 offset) (ignore gx))
  (if (>= offset #x80000)
      0
      (let* ((i (ash offset -1)) (h (aref *tex-mem* i)))
        (case width
          (8 (bit-field h (* 8 (logand offset 1)) 8))
          (16 h)
          (t (logior h (ash (aref *tex-mem* (logior i 1)) 16)))))))
(defun gx-texpal-read (gx width offset)
  (declare (type gx gx) (type u8 width) (type u32 offset) (ignore gx))
  (if (>= offset #x18000)
      0
      (let ((h (aref *pal-mem* (ash offset -1))))
        (if (= width 8) (bit-field h (* 8 (logand offset 1)) 8) h))))

(defun any-registers (g)
  "the rendering registers and DISP3DCNT: textures in five states of six"
  (declare (type prim g))
  (dotimes (i 144) (setf (aref (gx-rraw g) i) (any-below 256)))
  (when (= (any-below 2) 0) (setf (aref (gx-rraw g) #x10) (any-below 4)))          ; a small alpha test reference
  (unless (= (any-below 3) 0) (setf (aref (gx-rraw g) #x24) 255 (aref (gx-rraw g) #x25) 127))          ; and the rear plane far
  (setf (gx-render-disp-cnt g) (logior (if (= (any-below 6) 0) 0 1) (ash (any-below 128) 1) (ash (any-below 16) 8)))
  (px-bind-textures g)
  (px-bind-toon g)
  (pass-bind g)
  nil)

(defmacro any-id () '(case (any-below 5) (0 0) (1 1) (2 32) (3 63) (t (any-below 64))))

(declaim (type s32 *x0* *y0* *x1* *y1*))
(defparameter *x0* 0) (defparameter *y0* 0) (defparameter *x1* 0) (defparameter *y1* 0)    ; the box about the last polygon

(defun any-polygon (g)
  "polygon 0 of G"
  (declare (type prim g))
  (let* ((n (+ 3 (any-below 8))) (cx (if (= (any-below 8) 0) (any-below 512) (any-below 256))) (cy (if (= (any-below 8) 0) (any-below 256) (any-below 192)))
         (reach (case (any-below 24) (0 300) (1 80) (t (+ 1 (any-below 20))))) (kind (any-below 12)) (w0 (any-below 65536)) (z0 (any-below 65536))
         (near-z (any-below 2)) (equal-w (any-below 3))
         (alpha (case (any-below 4) (0 0) (1 (any-below 32)) (t 31))))
    (declare (type u32 n cx cy reach kind w0 z0 near-z equal-w alpha))
    (setf (aref (gx-p-n g) 0) n
          (aref (gx-p-attr g) 0) (logior (any-below 16) (ash (any-below 4) 4) (ash (any-below 32) 6) (ash (any-below 8) 11)
                                         (ash (if (= (any-below 3) 0) 1 0) 14) (ash (any-below 2) 15) (ash alpha 16) (ash (any-id) 24))
          (aref (gx-p-texp g) 0) (logior (any-below 65536) (ash (any-below 16) 16) (ash (any-below 8) 20) (ash (any-below 8) 23)
                                         (ash (any-below 8) 26) (ash (any-below 2) 29))
          (aref (gx-p-pal g) 0) (any-below 8192)
          (aref (gx-p-flags g) 0) (logior (ash (any-below 2) 2) (ash (any-below 4) 5)))
    (setq *x0* 511 *y0* 255 *x1* 0 *y1* 0)
    (dotimes (i n)
      (flet ((near (c limit) (declare (type u32 c limit)) (max 0 (min limit (- (+ c (any-below (* 2 reach))) reach)))))
        (let ((x (near cx 511)) (y (near cy 255)))
          (declare (type s32 x y))
          (when (= kind 0) (setq y cy))                                          ; flat
          (when (and (= kind 1) (> i 1)) (setq x (vx g fx 1) y (vx g fy 1)))       ; a line: all corners but the first are one
          (setf (aref (gx-p-v g) i) i
                (aref (gx-p-z g) i) (if (= near-z 0) (any-below 65536) (min 65535 (+ z0 (any-below 16))))
                (aref (gx-p-w g) i) (case equal-w (0 w0) (1 (if (= (any-below 6) 0) 0 (any-below 65536))) (t (+ 1 (any-below 4096))))
                (vx g fx i) x (vx g fy i) y
                (vx g fr i) (any-below 512) (vx g fg i) (any-below 512) (vx g fb i) (any-below 512)
                (vx g ts i) (- (any-below 65536) 32768) (vx g tt i) (- (any-below 65536) 32768))
          (setq *x0* (min *x0* x) *y0* (min *y0* y) *x1* (max *x1* x) *y1* (max *y1* y))))))
  nil)
