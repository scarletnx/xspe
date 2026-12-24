;;;; picture.lisp - random states of the Odyssey 2's picture (tests/grv/picstates.lisp), written through the VDC's port.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

;; given: (< x +screen-w+): only the picture's dots are read
;; given: (< y +screen-h+): only the picture's lines are read
;; given: *o2-font*: the character ROM, no program writes it
;; equal: 8 as 9 in (:cells glyph font: a sprite's dots end at 8
;; equal: 1 as 2 in (:cells glyph font: a second plane is the same bit, and no colour reads DOT
;; equal: 10 as 11 in (row (- (floor (+ y 10) 22): a line later the row is another only where DY is past the bar
;; equal: < as <= in (< row 8) (< dy 2): a register of 8 bits has no bit for row 8
;; equal: 8 as 9 in (< row 8): a register of 8 bits has no bit for row 8
;; equal: < as <= in (< col 10) (>= row 0): no dot has column 10
;; equal: 10 as 11 in (< col 10): no dot has column 10
;; equal: 16 as 17 in (wide (if: a place in 16 dots is below either
;; equal: 15 as 14 in (logand (+ x 8) 15): the bars are 2 or 16 dots, so the last bit of the place says nothing
;; equal: 16 as 17 in (:size (if big 16 8): the sprite's byte has no bit past its 8 dots
;; equal: 8 as 9 in (:size (if big 16 8): the sprite's byte has no bit past its 8 dots
;; equal: 4 as 5 in (:most 4): there are four sprites
;; equal: 12 as 13 in (:most 12): there are twelve characters
;; equal: 8 as 9 in (:size 8 8): no glyph of the font has a dot in its first column or its last

(in-package :sys.odyssey2)

(defun picture-reg (n v) (declare (type u32 n v)) (o2-vdc-write n (logand v 255)) nil)

(defun picture-place (at near)
  "a sprite's or character's line and dot at AT and after it: some on a few lines about NEAR, some at the edges"
  (declare (type u32 at near))
  (picture-reg at (random-of (random-below 200) (+ near (random-below 12)) (+ 194 (random-below 4)) near))
  (picture-reg (+ at 1) (random-of (random-below 160) (+ 40 (random-below 24)) (+ 154 (random-below 4))))
  nil)

(define-picture-states odyssey2-picture
  :size (160 200) :states 12
  :state ((k)
          (o2-vdc-reset)
          (let ((near (random-below 180)))
            (declare (type u32 near))
            (dotimes (s 4)
              (picture-place (* s 4) near)
              (picture-reg (+ (* s 4) 2) (random-of (random-bits) (random-bits) (random-bits) 0)))
            (dotimes (i 32) (picture-reg (+ #x80 i) (random-of (random-bits) (random-bits) #xFF 0)))
            (dotimes (i 13)
              (picture-place (+ #x10 (* i 4)) near)
              (picture-reg (+ #x12 (* i 4)) (random-of (random-bits) (random-bits) 0))
              (picture-reg (+ #x13 (* i 4)) (random-of (random-bits) (random-bits) 0))))
          (dotimes (i 10) (picture-reg (+ #xC0 i) (random-of (random-bits) (random-bits) #xFF 0)))
          (dotimes (i 10) (picture-reg (+ #xE0 i) (random-of (random-bits) (random-bits) #xFF 0)))
          ;; grid and foreground are on in most states, the wide bars in half
          (picture-reg #xA0 (logior (if (= (logand k 7) 7) 0 #x08) (if (= (logand k 7) 6) 0 #x20) (logand (random-bits) #xD7)))
          (picture-reg #xA3 (random-bits)))
  :line ((y) (o2-line y))
  :pixel ((x y) (o2-pixel x y)))
