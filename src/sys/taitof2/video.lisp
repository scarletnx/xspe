;;;; video.lisp - Taito F2 320x224 picture: the TC0100SCN's words, the palette's and the memories behind the description.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.taitof2)

(declaim (type (simple-array u16 (8)) *scn-ctrl*))

(defparameter *scn-ctrl* (make-array 8 :element-type 'u16 :initial-element 0))

(defun tf2-video-reset ()
  (dotimes (i 8) (setf (aref *scn-ctrl* i) 0))
  (dotimes (i #x2000) (mem-write 8 (+ +palram+ i) 0))
  (dotimes (i #x10000) (mem-write 8 (+ +scnram+ i) 0))
  (dotimes (i #x4000) (mem-write 8 (+ +objram+ i) 0))
  nil)

(defun tf2-pal-rgb (idx)
  "convert 15-bit RGB555 big-endian palette entry IDX (0..4095) to 24-bit 00RRGGBB"
  (declare (type u16 idx))
  (let* ((off (* (logand idx #xFFF) 2))
         (w (logior (ash (mem-read 8 (+ +palram+ off)) 8)
                    (mem-read 8 (+ +palram+ off 1))))
         (r (ash (logand (ash w -10) #x1F) 3))
         (g (ash (logand (ash w -5) #x1F) 3))
         (b (ash (logand w #x1F) 3)))
    (declare (type u32 off r g b) (type u16 w))
    (logior (ash (logior r (ash r -5)) 16)
            (ash (logior g (ash g -5)) 8)
            (logior b (ash b -5)))))

;; the picture is ISA.TILEVID:F2 (src/isa/tilevid), made of the memories as they are when it is asked for
(define-layer-rows tf2 isa.tilevid:f2
  (tmap i (mem-read 8 (+ +scnram+ i)))
  (tchr i (mem-read 8 (+ +tchr+ i)) :still *rom-number*)
  (schr i (mem-read 8 (+ +schr+ i)) :still *rom-number*)
  (r i (aref *scn-ctrl* i))
  (obj i (mem-read 8 (+ +objram+ i)))
  (colours i (tf2-pal-rgb i)))

(defun tf2-video-render ()
  (dotimes (y +screen-h+) (tf2-line y))
  nil)
