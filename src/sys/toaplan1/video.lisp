;;;; video.lisp - Toaplan 1 320x240 picture: the registers, the palette's words and the memories behind the description.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.toaplan1)

(declaim (type (simple-array u16 (16)) *vid-regs*))

(defparameter *vid-regs* (make-array 16 :element-type 'u16 :initial-element 0))

(defun tp1-video-reset ()
  (dotimes (i 16) (setf (aref *vid-regs* i) 0))
  (dotimes (i #x0800) (mem-write 8 (+ +palram+ i) 0))
  (dotimes (i #x10000) (mem-write 8 (+ +tmap+ i) 0))
  (dotimes (i #x0800) (mem-write 8 (+ +sprram+ i) 0))
  nil)

(defun tp1-pal-rgb (idx)
  "convert 15-bit RGB555 big-endian palette entry IDX (0..1023) to 24-bit 00RRGGBB"
  (declare (type u16 idx))
  (let* ((off (* (logand idx #x3FF) 2))
         (w (logior (ash (mem-read 8 (+ +palram+ off)) 8)
                    (mem-read 8 (+ +palram+ off 1))))
         (r (ash (logand (ash w -10) #x1F) 3))
         (g (ash (logand (ash w -5) #x1F) 3))
         (b (ash (logand w #x1F) 3)))
    (declare (type u32 off r g b) (type u16 w))
    (logior (ash (logior r (ash r -5)) 16)
            (ash (logior g (ash g -5)) 8)
            (logior b (ash b -5)))))

;; the picture is ISA.TILEVID:TP1 (src/isa/tilevid), made of the memories as they are when it is asked for
(define-layer-rows tp1 isa.tilevid:tp1
  (tmap i (mem-read 8 (+ +tmap+ i)))
  (tchr i (mem-read 8 (+ +tchr+ i)) :still *rom-number*)
  (schr i (mem-read 8 (+ +schr+ i)) :still *rom-number*)
  (r i (aref *vid-regs* i))
  (obj i (mem-read 8 (+ +sprram+ i)))
  (colours i (tp1-pal-rgb i)))

(defun tp1-video-render ()
  (dotimes (y +screen-h+) (tp1-line y))
  nil)
