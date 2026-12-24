;;;; vdc.lisp - the picture of Intel's 8244/8245.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A grid of 9 x 8 horizontal bars and 10 x 8 vertical ones, twelve characters of 8 x 8 dots out of a font and four
;;;; sprites of 8 x 8 dots, one bit a dot, once or twice their size. The sprites are in front of the characters, those in
;;;; front of the grid; of two characters or two sprites the later one is in front. A machine gives the registers and the
;;;; font's bytes.

(in-package :isa.i8244)

(deflayers i8244 "the picture of an 8244: a grid, twelve characters of a font and four sprites, of 16 colours"
  (:size 160 200)
  (:memory font 128 8)
  (:memory r 256 8)
  (:colours 16)
  (:cells glyph font (8 8) 1 (+ (* 64 cell) (* 8 row) (- 7 column)))
  (:backdrop (logand (r #xA3) 7))
  ;; the grid's places are 16 dots by 22 lines from (8, 12): COL and ROW of them, DY a line in one
  (:layer across
    (:when (logbitp 3 (r #xA0)))
    (:let (col (- (ash (+ x 8) -4) 1)) (row (- (floor (+ y 10) 22) 1)) (dy (mod (+ y 10) 22)))
    (:shows (and (>= col 0) (< col 9) (>= row 0) (< row 8) (< dy 2) (logbitp (logand row 7) (r (+ #xC0 col)))))
    (:colour (logior (logand (ash (r #xA3) -3) 7) (if (logbitp 6 (r #xA3)) 8 0)))
    (:rank 2))
  (:layer down
    (:when (logbitp 3 (r #xA0)))
    (:let (col (- (ash (+ x 8) -4) 1)) (row (- (floor (+ y 10) 22) 1)) (wide (if (logbitp 7 (r #xA0)) 16 2)))
    (:shows (and (>= col 0) (< col 10) (>= row 0) (< row 8) (< (logand (+ x 8) 15) wide) (logbitp (logand row 7) (r (+ #xE0 col)))))
    (:colour (logior (logand (ash (r #xA3) -3) 7) (if (logbitp 6 (r #xA3)) 8 0)))
    (:rank 2))
  (:sprites object (n 4 :last)
    (:when (logbitp 5 (r #xA0)))
    (:let (attr (r (+ (* 4 n) 2))) (top (r (* 4 n))) (left (r (+ (* 4 n) 1))) (big (logbitp 2 attr)))
    (:skip (or (>= top 196) (>= left 156) (= attr 0)))
    (:size (if big 16 8) (if big 16 8))
    (:row (- y top))
    (:most 4)
    (:left left)
    (:let (bits (r (+ #x80 (* 8 n) (if big (ash row -1) row)))))
    (:dot (logand (ash bits (- (if big (ash across -1) across))) 1))
    (:colour (logior (logand (ash attr -3) 7) 8))
    (:rank 0))
  (:sprites character (n 12 :last)
    (:when (logbitp 5 (r #xA0)))
    (:let (top (r (+ #x10 (* 4 n)))) (left (r (+ #x11 (* 4 n)))) (code (r (+ #x12 (* 4 n)))) (attr (r (+ #x13 (* 4 n)))))
    (:skip (or (>= top 196) (>= left 156) (and (= code 0) (= attr 0))))
    (:size 8 8)
    (:row (- y top))
    (:most 12)
    (:left left)
    (:cell glyph (logand (ash code -3) 15))
    (:colour (logior (logand (ash attr -1) 7) 8))
    (:rank 1)))
