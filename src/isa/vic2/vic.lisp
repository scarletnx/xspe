;;;; vic.lisp - the picture of MOS's VIC-II.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A window of 320 x 200 dots in a border: 40 x 25 cells of text of one or four colours, or a bitmap of two or four, by
;;;; the mode bits, and eight sprites of 24 x 21 dots, each once or twice as wide and as tall, the first in front. A
;;;; machine gives the 16 KiB that the chip sees, the colour memory, the chip's registers and the colours. A sprite is in
;;;; front of the window's dots, and what a sprite meets is not said here.

(in-package :isa.vic2)

(deflayers vic2 "the picture of a VIC-II: a window of cells or a bitmap in a border, and eight sprites, of 16 colours"
  (:size 384 272)
  (:memory vm 16384 8)
  (:memory cm 1024 8)
  (:chip r 64 8)
  (:colours 16)
  (:backdrop (logand (r #x20) 15))
  ;; the window's line 0 is the picture's line 36, its dot 0 the picture's dot 32
  (:layer window
    (:when (and (logbitp 4 (r #x11)) (>= y 36) (< y 236)))
    (:let (ax (logand (- x 32) 511)) (ay (logand (- y 36) 255))
          (cell (+ (* (ash ay -3) 40) (ash ax -3)))
          (line (logand ay 7))
          (screen (vm (+ (* (ash (r #x18) -4) #x400) cell)))
          (cram (logand (cm cell) 15))
          (bitmap (logbitp 5 (r #x11)))
          (many (logbitp 4 (r #x16)))
          (four (and many (or bitmap (logbitp 3 cram))))
          (byte (vm (if bitmap
                        (+ (* (logand (ash (r #x18) -3) 1) #x2000) (* cell 8) line)
                        (+ (* (logand (ash (r #x18) -1) 7) #x800) (* screen 8) line))))
          (pair (logand (ash byte (- (- 6 (logand ax 6)))) 3))
          (set (logbitp (- 7 (logand ax 7)) byte)))
    (:shows (and (>= x 32) (< x 352)))
    (:colour (if four
                 (case pair
                   (0 (logand (r #x21) 15))
                   (1 (if bitmap (ash screen -4) (logand (r #x22) 15)))
                   (2 (if bitmap (logand screen 15) (logand (r #x23) 15)))
                   (t (if bitmap cram (logand cram 7))))
                 (if set
                     (if bitmap (ash screen -4) cram)
                     (if bitmap (logand screen 15) (logand (r #x21) 15)))))
    (:rank 1))
  (:sprites object (n 8)
    (:when (and (logbitp 4 (r #x11)) (>= y 36) (< y 236)))
    (:let (wide (logbitp n (r #x1D))) (tall (logbitp n (r #x17))))
    (:skip (not (logbitp n (r #x15))))
    (:size (if wide 48 24) (if tall 42 21))
    (:row (- (+ y 15) (r (+ (* 2 n) 1))))
    (:most 8)
    (:left (+ (r (* 2 n)) (if (logbitp n (r #x10)) 256 0) 8))
    (:let (base (+ (* (vm (+ (* (ash (r #x18) -4) #x400) #x3F8 n)) 64) (* (if tall (ash row -1) row) 3)))
          (bits (logior (ash (vm base) 16) (ash (vm (+ base 1)) 8) (vm (+ base 2))))
          (src (if wide (ash across -1) across))
          (many (logbitp n (r #x1C))))
    (:dot (if many (logand (ash bits (* 2 (- (ash src -1) 11))) 3) (logand (ash bits (- src 23)) 1)))
    (:shows (and (>= x 32) (< x 352) (/= dot 0)))
    (:colour (if many
                 (case dot (1 (logand (r #x25) 15)) (2 (logand (r (+ #x27 n)) 15)) (t (logand (r #x26) 15)))
                 (logand (r (+ #x27 n)) 15)))
    (:rank 0)))
