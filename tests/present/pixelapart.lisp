;;;; pixelapart.lisp - sprites that the RSX draws over their own dots (src/core/layers.lisp LAYERS-APART, src/present/pixelpicture.lisp, rsxpixel.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Two pictures that no machine has. RINGED counts its sprites round at 32 dots on a line of 80, so that each is there two or
;;;; three times. THINNED has sprites whose width can be less than nothing, which is no rectangle. Each picture is the card's,
;;;; and is the processor's in every pixel. Then the room for the picture apart: an output has all of the arena again once the
;;;; picture is shown, and where only one of the two fits the output has it.

(defpackage :pixel-apart-test (:use :cl :core :lib :present))
(in-package :pixel-apart-test)

(defmacro sprites-only (name doc wide &rest left)
  `(deflayers ,name ,doc
     (:size 80 16) (:memory ram 256 8) (:colours 16)
     (:backdrop 1)
     (:sprites objects (n 12)
       (:size ,wide 4) (:row (- y (ram (* 4 n)))) (:most 4) ,@left
       (:let (paint (logand (ram (+ (* 4 n) 2)) 15)) (bits (ram (+ 128 (logand (+ (ram (+ (* 4 n) 3)) row) 127)))))
       (:dot (logand (ash bits (- (logand across 7))) 1))
       (:shows (= dot 1)) (:colour paint) (:rank 0))))
(sprites-only ringed "sprites counted round at less than the line" 8 (:left (ram (+ (* 4 n) 1))) (:around 32))
(sprites-only thinned "sprites of any width, none among them" (- (logand (ram (+ (* 4 n) 3)) 15) 4) (:left (- (ram (+ (* 4 n) 1)) 8)))

;; the place in the list goes through a float with a half on it: 23 bits of it are exact
(eval-when (:compile-toplevel :load-toplevel :execute)
  (flet ((apart (bits) (core::layers-apart '(:left 0 :wide 8 :values nil) 16 (ash 1 bits) 4 2)))
    (unless (apart 23) (error "pixelapart: a list of 2^23 words is not taken"))
    (when (apart 24) (error "pixelapart: a list of 2^24 words is taken"))))

(declaim (type (simple-array u8 (256)) *ram*))
(defvar *ram* (make-array 256 :element-type 'u8 :initial-element 0))
(define-layer-rows ringed ringed (ram i (aref *ram* i) :page 64) (colours i (* i #x0F1101)))
(define-layer-rows thinned thinned (ram i (aref *ram* i) :page 64) (colours i (* i #x0F1101)))

(in-package :isel)
(macrolet ((nodes () (written-pixel-nodes 'core::ringed-nodes 'pixel-apart-test::ringed))) (nodes))
(macrolet ((nodes () (written-pixel-nodes 'core::thinned-nodes 'pixel-apart-test::thinned))) (nodes))
(in-package :pixel-apart-test)

(define-pixel-picture ringed-picture :nodes core::ringed-nodes :rows ringed-rows)
(define-pixel-picture thinned-picture :nodes core::thinned-nodes :rows thinned-rows)
(define-picture-hash ringed-hash #x100050 (x y) (ringed-pixel x y))
(define-picture-hash thinned-hash #x100050 (x y) (thinned-pixel x y))

(defun random-sprites (k)
  (declare (type u32 k))
  (lib::random-from k 0)
  (dotimes (i 256) (setf (aref *ram* i) (logand (random-bits) 255)))
  (dotimes (n 12) (setf (aref *ram* (* 4 n)) (random-below 16) (aref *ram* (+ (* 4 n) 1)) (random-below 88)))
  (dotimes (y 16) (ringed-line y))
  (dotimes (y 16) (thinned-line y))
  nil)

(defmacro made-and-right (picture hash)
  "0: the card made PICTURE as the processor does; 1: it is another one; 2: the card did not make it"
  `(progn (setq *picture-hash-made* 0 *picture-hash-due* 1)
          (cond ((/= (,picture) 1) 2) ((/= *picture-hash-made* (,hash)) 1) (t 0))))

(define-entry main "main" ()
  (if (/= (present-open 80 16 2) 0)
      (say 0 "SKIP: no device")
      (let ((differ 0) (unmade 0) (base present::*rsxr-sf-base*) (limit present::*rsxr-sf-limit*))
        (declare (type u32 differ unmade base limit))
        (dotimes (k 12)
          (random-sprites k)
          (dotimes (which 2)
            (let ((r (if (= which 0) (made-and-right ringed-picture ringed-hash) (made-and-right thinned-picture thinned-hash))))
              (declare (type u32 r))
              (case r
                (0 nil)
                (1 (incf differ) (if (= which 0) (say 0 "picture " (udec k) " of the ringed differs") (say 0 "picture " (udec k) " of the thinned differs")))
                (t (incf unmade))))))
        (say 0 "pictures 24, not made " (udec unmade) ", differ " (udec differ) ", sprites on lines " (udec present::*rsxp-spans*))
        ;; a width below 0 is none: no rectangle
        (let ((before present::*rsxp-spans*))
          (declare (type u32 before))
          (dotimes (n 12) (setf (aref *ram* (+ (* 4 n) 3)) (random-below 5)))
          (dotimes (y 16) (thinned-line y))
          (say 0 "sprites of no width, 0 the card made it right: " (udec (made-and-right thinned-picture thinned-hash)) ", drawn " (udec (- present::*rsxp-spans* before))))
        ;; the arena is the output's alone once a picture with sprites was shown
        (made-and-right ringed-picture ringed-hash)
        (say 0 "an output of the whole arena after it: " (udec (present-raster-output 2048 (floor (- limit base) 8192))))
        (present-frame-end *present* 0)
        ;; 80 x 16 pixels are 5 KiB, the picture apart 8 KiB: 10 KiB hold either, not both
        (setq present::*rsxr-sf-limit* (+ base 10240))
        (say 0 "room for one of the two, 0 the card made it right: " (udec (made-and-right ringed-picture ringed-hash)))
        ;; 16 KiB hold both, but not beside an output of 40 lines that is there already
        (setq present::*rsxr-sf-limit* (+ base 16384))
        (let ((image (present-raster-output 80 40)))
          (declare (type u32 image))
          (say 0 "drawn into a higher output: " (udec (min 1 (ringed-picture-draw image 16)))
               ", the picture apart lies in it: " (udec (if (and (/= present::*rsxp-apart-off* 0) (< (- present::*rsxp-apart-off* base) (* 320 40))) 1 0)))
          (present-frame-end *present* image))
        (setq present::*rsxr-sf-limit* limit)
        (present-close)))
  0)
