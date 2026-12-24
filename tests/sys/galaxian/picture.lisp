;;;; picture.lisp - random states of the star field board's picture (tests/grv/picstates.lisp), written through the bus.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;; given: *stars-on* FE: the port keeps one bit (gx-mem-write)
;; equal: 16 as 17 in (:cells sprite: the sprite's own (:size 16 16) bounds and turns the dots that are asked
;; equal: 8 as 9 in (:most 8): there are 8 sprites and 8 bullets
;; equal: 97 as 98 in (:colour (if (= n 7): every number from 97 on is the same white

(in-package :sys.galaxian)

(defun picture-objects (near)
  "the columns' scroll and colour, then sprites and bullets about the line NEAR and at the edges"
  (declare (type u32 near))
  (dotimes (i 256) (isa.z80::z80-bus-write8 (+ #x5800 i) (logand (random-bits) 255)))
  (dotimes (n 8)
    (let ((at (+ #x5840 (* 4 n))) (shot (+ #x5860 (* 4 n))))
      (declare (type u32 at shot))
      (isa.z80::z80-bus-write8 at (logand (random-of (random-bits) (+ near (random-below 16)) (+ near (random-below 16)) (random-of 0 1 247 248 255)) 255))
      (isa.z80::z80-bus-write8 (+ at 3) (logand (random-of (random-bits) (+ 200 (random-below 32)) (random-below 224) (random-of 223 224 0)) 255))
      (isa.z80::z80-bus-write8 (+ shot 1) (logand (random-of (random-bits) (+ near (random-below 16)) (+ near (random-below 16)) (random-of 0 1 252 253 255)) 255))
      (isa.z80::z80-bus-write8 (+ shot 3) (logand (random-of (random-bits) (random-below 224) (random-of 223 224 0)) 255))))
  ;; the last bullet on the first one, whose colour it takes
  (when (evenp (random-bits))
    (let ((top (logand (+ near (random-below 16)) 255)) (left (random-below 224)))
      (isa.z80::z80-bus-write8 #x5861 top)
      (isa.z80::z80-bus-write8 #x587D top)
      (isa.z80::z80-bus-write8 #x5863 left)
      (isa.z80::z80-bus-write8 #x587F left)))
  nil)

(define-picture-states galaxian-picture
  :size (224 256) :states 12
  :state ((k)
          (gx-video-reset)
          ;; the ROMs as the loader fills them: in some states rows of one colour
          (dotimes (i 4096) (mem-write 8 (+ +tile-chr+ i) (logand (random-of (random-bits) (random-bits) 0 255) 255)))
          (dotimes (i 4096) (mem-write 8 (+ +spr-chr+ i) (logand (random-of (random-bits) (random-bits) 0 255) 255)))
          (dotimes (i 32) (mem-write 8 (+ +pal-prom+ i) (logand (random-bits) 255)))
          (dotimes (i 1024) (isa.z80::z80-bus-write8 (+ #x5000 i) (logand (random-bits) 255)))
          (picture-objects (random-below 256))
          (isa.z80::z80-bus-write8 #x7004 (logand (random-of 1 1 1 0 (random-bits)) 255))
          ;; no port writes the scroll: the frames count it on
          (setq *star-scroll* (logand (random-bits) 255)))
  :line ((y) (gx-vid-line y))
  :pixel ((x y) (gx-pixel x y)))
