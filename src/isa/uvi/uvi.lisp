;;;; uvi.lisp - the picture of Signetics' 2637 UVI.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A map of 16 by 13 or 26 cells of 8 x 8 dots, one bit a dot, out of a font or out of eight cells of the chip's own
;;;; memory, and four sprites of 8 x 8 or 8 x 16 dots over it, the later one in front; eight colours. A machine gives the
;;;; chip's memory, its registers in it, the font's bytes and the colours. What a sprite meets is not said here.

(in-package :isa.uvi)

(deflayers uvi "the picture of a 2637: a map of cells and four sprites over it, of 8 colours"
  (:size 128 208)
  (:memory font 256 8)
  (:memory v 1024 8)
  (:colours 8)
  (:cells glyph font (8 8) 1 (+ (* 64 cell) (* 8 row) (- 7 column)))
  (:cells udg v (8 8) 1 (+ (* 8 (+ #x180 (* 8 cell))) (* 8 row) (- 7 column)))
  (:backdrop (logand (v #xF8) 7))
  ;; a cell's byte: bit 6 takes one of the eight cells at #x180, bit 7 gives it a colour of its own
  (:layer glyphs
    (:at x (if (logbitp 7 (v #xF8)) y (ash y -1)))
    (:let (line (ash py -3)) (base (if (< line 13) (* line 16) (+ #x200 (* (- line 13) 16)))) (code (v (+ base (ash px -3)))))
    (:cell glyph (logand code 31))
    (:shows (and (= (logand code #x40) 0) (/= dot 0)))
    (:colour (if (logbitp 7 code) (logand (ash code -4) 7) (logand (v #xF9) 7)))
    (:rank 1))
  (:layer defined
    (:at x (if (logbitp 7 (v #xF8)) y (ash y -1)))
    (:let (line (ash py -3)) (base (if (< line 13) (* line 16) (+ #x200 (* (- line 13) 16)))) (code (v (+ base (ash px -3)))))
    (:cell udg (logand code 7))
    (:shows (and (/= (logand code #x40) 0) (/= dot 0)))
    (:colour (if (logbitp 7 code) (logand (ash code -4) 7) (logand (v #xF9) 7)))
    (:rank 1))
  (:sprites object (n 4 :last)
    (:let (top (v (+ #xF0 (* 2 n)))) (left (v (+ #xF1 (* 2 n)))) (tall (logbitp 1 (v #xFD))))
    (:size 8 (if tall 16 8))
    (:row (- y top))
    (:most 4)
    (:left left)
    (:let (bits (v (+ #x180 (* 8 n) (if tall (ash row -1) row)))))
    (:dot (logand (ash (ash bits across) -7) 1))
    (:colour (logand (ash (v (if (< n 2) #xF8 #xF9)) -3) 7))
    (:rank 0)))
