;;;; picture.lisp - random states of the Arcadia's picture (tests/grv/picstates.lisp), written through the bus.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

;; given: (< x +screen-w+): only the picture's dots are read
;; given: (< y +screen-h+): only the picture's lines are read
;; given: *uvi-font*: the character ROM, no program writes it
;; given: *uvi-pal*: the chip's eight colours, no program writes them
;; given: *vblank-flag* FE: a flag, 0 or 1
;; equal: 1 as 2 in (:cells: a second plane is the same bit, and no colour reads DOT
;; equal: 8 as 9 in (:size 8: the sprite's byte has no bit past its 8 dots
;; equal: 4 as 5 in (:most 4): there are four sprites

(in-package :sys.arcadia)

(declaim (type u32 *picture-line*))
(defparameter *picture-line* 0 "the line made last, for :ALSO")
(defun picture-byte (at v) (declare (type u32 at v)) (arc-write8 (+ #x1800 at) (logand v 255)) nil)

(define-picture-states arcadia-picture
  :size (128 208) :states 12
  :state ((k)
          (let ((near (random-below 180))
                (quiet (random-below 4)))
            (declare (type u32 near quiet))
            ;; the map and the cells: in some states most are empty, so that a sprite meets nothing
            (dotimes (i 768)
              (picture-byte i (if (and (= quiet 0) (/= (random-below 16) 0)) 0 (random-of (random-bits) (random-bits) (random-below 128) 0))))
            (dotimes (s 4)
              (picture-byte (+ #xF0 (* s 2)) (random-of (random-below 210) (+ near (random-below 12)) (+ 196 (random-below 16))))
              (picture-byte (+ #xF1 (* s 2)) (random-of (random-below 128) (+ 40 (random-below 16)) (+ 118 (random-below 14))))))
          (setq *vblank-flag* (logand (ash k -1) 1))
          (picture-byte #xF8 (random-bits))
          (picture-byte #xF9 (random-bits))
          (picture-byte #xFD (logior (logand (random-bits) #xFD) (ash (logand k 1) 1)))
          (picture-byte #xFF 0))
  :line ((y)
         (setq *picture-line* y)
         (arc-uvi-line y)
         (when (= y 207) (arc-uvi-latch)))
  :pixel ((x y) (arc-uvi-pixel x y))
  :also ((if (= *picture-line* 207) (mem-read 8 (+ +uvi-ram+ #xFF)) 0)))
