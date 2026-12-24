;;;; video.lisp - Galaxian 224x256 portrait video: LFSR starfield, column-scroll tilemap, 8 sprites, 8 bullets.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.galaxian)

(defun gx-pal-init ()
  "initialize default 32-entry BBGGGRRR colour PROM"
  (dotimes (i 32)
    (let ((v (case (logand i 3)
               (0 #x00)
               (1 #x07) ; red
               (2 #x38) ; green
               (t #xFF)))) ; white
      (mem-write 8 (+ +pal-prom+ i) v)))
  nil)

(defun gx-prom-rgb (idx)
  "decode BBGGGRRR PROM byte at IDX (0..31) into 24-bit 00RRGGBB"
  (declare (type u8 idx))
  (let* ((v (mem-read 8 (+ +pal-prom+ (logand idx #x1F))))
         (r3 (logand v 7))
         (g3 (logand (ash v -3) 7))
         (b2 (logand (ash v -6) 3))
         (r (logior (ash r3 5) (ash r3 2) (ash r3 -1)))
         (g (logior (ash g3 5) (ash g3 2) (ash g3 -1)))
         (b (logior (ash b2 6) (ash b2 4) (ash b2 2) b2)))
    (declare (type u8 v r3 g3 b2) (type u32 r g b))
    (logior (ash r 16) (ash g 8) b)))

;; the 252 stars: a place (x in bits 0 to 7, y before the scroll in 8 to 15) and six bits of colour (16 to 21)
(declaim (type (simple-array u32 (252)) *stars*))
(defparameter *stars* (make-array 252 :element-type 'u32 :initial-element 0))

(defun gx-stars-init ()
  "the stars out of the 17-bit shift register, a step each"
  (let ((lfsr #x15A3B))
    (declare (type u32 lfsr))
    (dotimes (i 252)
      (let ((fb (logand (logxor (ash lfsr -16) (ash lfsr -13)) 1)))
        (setq lfsr (logand (logior (ash lfsr 1) fb) #x1FFFF)))
      (setf (aref *stars* i)
            (logior (mod (logand lfsr #xFF) +screen-w+) (ash (logand (ash lfsr -8) #xFF) 8) (ash (logand lfsr #x3F) 16)))))
  nil)

(defun gx-star-rgb (k)
  "the colour of a star's six bits, two of each primary"
  (declare (type u32 k))
  (logior (ash (* (+ (logand k 3) 1) 63) 16)
          (ash (* (+ (logand (ash k -2) 3) 1) 63) 8)
          (* (+ (logand (ash k -4) 3) 1) 63)))

;; the picture is ISA.GALAXVID:SCREEN (src/isa/galaxvid); it is made at once, on what the memories have when it is asked for
(define-layer-rows gx-vid isa.galaxvid:screen
  (vram i (mem-read 8 (+ +vram+ i)) :page 256)
  (objects i (mem-read 8 (+ +objram+ i)) :page 256)
  (tiles i (mem-read 8 (+ +tile-chr+ i)))
  (shapes i (mem-read 8 (+ +spr-chr+ i)))
  (r i (if (= i 0) *stars-on* *star-scroll*))
  (stars i (aref *stars* i))
  ;; 0 the black behind all, to 31 the PROM's, to 95 the stars', 96 and 97 the bullets'
  (colours i (cond ((= i 0) 0) ((< i 32) (gx-prom-rgb i)) ((< i 96) (gx-star-rgb (- i 32))) ((= i 96) #xFFFF00) (t #xFFFFFF))))

(defun gx-video-reset ()
  (gx-stars-init)
  (setq *nmi-en* 0 *stars-on* 0 *star-scroll* 0 *flip-x* 0 *flip-y* 0)
  nil)

(defun gx-pixel (x y)
  (declare (type u32 x y))
  (if (and (< x +screen-w+) (< y +screen-h+))
      (gx-vid-pixel x y)
      0))
