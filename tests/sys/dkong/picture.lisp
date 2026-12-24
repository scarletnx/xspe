;;;; picture.lisp - random states of the TKG4 board's picture (tests/grv/picstates.lisp), written through the bus.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;; given: (< y +screen-h+): a sprite's first line is below 240, so its 16 lines end by 255
;; given: *pal-bank* FC: a write keeps two bits (Z80-BUS-WRITE8)

;; equal: 16 as 17 in (:cells sprite: a sprite's column and row are 0 to 15 by its :SIZE, so the cell's size cuts nothing
;; equal: 0 as 1 in (bank 0): the bank's memory has one word, and a place past it wraps round
;; equal: 128 as 129 in (:most 128): the table has 128 sprites, no line has more

(in-package :sys.dkong)

(defun picture-sprites (near)
  "a table of sprites: many about the line NEAR, some at the edges of what the board shows"
  (declare (type u32 near))
  (dotimes (n 128)
    (let ((at (+ #x7000 (* 4 n))))
      (declare (type u32 at))
      (isa.z80::z80-bus-write8 at (logand (random-of (random-bits) (+ near (random-below 24)) (+ near (random-below 100)) (random-of 0 1 239 240 241 255)) 255))
      (isa.z80::z80-bus-write8 (+ at 1) (logand (random-bits) 255))
      (isa.z80::z80-bus-write8 (+ at 2) (logand (random-bits) 255))
      (isa.z80::z80-bus-write8 (+ at 3) (logand (random-of (random-bits) (+ 200 (random-below 32)) (random-below 16) (random-bits)) 255))))
  nil)

(define-picture-states dkong-picture
  :size (224 256) :states 12
  :state ((k)
          (dk-video-reset)
          ;; the ROMs as the loader fills them: in some states rows of one colour
          (dotimes (i 4096) (mem-write 8 (+ +tile-chr+ i) (logand (random-of (random-bits) (random-bits) 0 255) 255)))
          (dotimes (i 8192) (mem-write 8 (+ +spr-chr+ i) (logand (random-of (random-bits) (random-bits) 0 255) 255)))
          (dotimes (i 256) (mem-write 32 (+ +pal-prom+ (* i 4)) (logand (random-bits) #xFFFFFF)))
          (dotimes (i 1024) (isa.z80::z80-bus-write8 (+ #x7400 i) (logand (random-bits) 255)))
          (dotimes (i 512) (isa.z80::z80-bus-write8 (+ #x7200 i) (logand (random-bits) 255)))
          (isa.z80::z80-bus-write8 (random-of #x7D85 #x7D86 #x7D87) (logand (random-bits) 255))
          (picture-sprites (random-below 256)))
  :line ((y)
         (dk-vid-line y))
  :pixel ((x y) (dk-pixel x y)))
