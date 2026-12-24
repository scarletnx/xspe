;;;; picture.lisp - random states of the 224 x 288 Z80 board's picture (tests/grv/picstates.lisp), written through the bus.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;; given: (>= dy 0): a sprite's first line is 272 less a byte, never above the picture
;; given: (< dy +screen-h+): and its 16 lines end by 286
;; given: (min r 255): three bits times 255 over 8 are at most 223 (PAC-COLOR-RGB)
;; given: (min g 255): likewise
;; given: (min b 255): two bits times 85 are at most 255
;; equal: 0 as 1 in (:backdrop 0): a cell has a colour at every dot, so what lies behind all never shows
;; equal: 16 as 17 in (:cells sprite: the sprite's own (:size 16 16) bounds and turns the dots that are asked
;; equal: 8 as 9 in (:sprites object: a ninth sprite's bytes lie past the 16 of attr and pos, read 0, and it is off
;; equal: 0 as 1 in (:skip: with a raw x of 0 or 1 the sprite stands at 240 or 239, past the 224 dots
;; equal: 8 as 9 in (:most 8): there are 8 sprites

(in-package :sys.pacman)

(defun picture-sprites ()
  "8 sprites: some off, some past each side of the picture"
  (dotimes (n 8)
    (pac-write8 (+ #x4FF0 (* 2 n)) (logand (random-bits) 255))
    (pac-write8 (+ #x4FF1 (* 2 n)) (logand (random-bits) 255))
    (pac-write8 (+ #x5060 (* 2 n)) (logand (random-of (random-bits) (random-bits) 0 (random-below 18) (+ 236 (random-below 20))) 255))
    (pac-write8 (+ #x5061 (* 2 n)) (logand (random-of (random-bits) (random-bits) (random-bits) 0 (random-of 1 17 255)) 255)))
  nil)

(define-picture-states pacman-picture
  :size (224 288) :states 12
  :state ((k)
          (pac-mem-power-on)
          ;; the ROMs as the loader fills them: in some states rows of one colour
          (dotimes (i 4096) (mem-write 8 (+ +tilerom+ i) (logand (random-of (random-bits) (random-bits) 0 255) 255)))
          (dotimes (i 4096) (mem-write 8 (+ +sprrom+ i) (logand (random-of (random-bits) (random-bits) 0 255) 255)))
          (dotimes (i 32) (setf (aref *col-prom* i) (logand (random-bits) 255)))
          (dotimes (i 256) (setf (aref *pal-prom* i) (logand (random-bits) 255)))
          (dotimes (i 1024)
            (pac-write8 (+ #x4000 i) (logand (random-bits) 255))
            (pac-write8 (+ #x4400 i) (logand (random-bits) 255)))
          (picture-sprites))
  :line ((y) (pac-vid-line y))
  :pixel ((x y) (pac-pixel x y)))
