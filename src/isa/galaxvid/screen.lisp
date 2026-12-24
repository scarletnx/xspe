;;;; screen.lisp - the picture of the board with a star field.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The board has no video chip. Its logic shows one map of 28 x 32 cells of 8 x 8 dots, taken from a memory 32 cells wide
;;;; past its first two columns, each column with a scroll and a colour of its own; 8 sprites of 16 x 16 dots, both of 2 bits
;;;; a dot; 8 bullets, a column of 3 dots each; and a star field behind all, from a shift register. Of two sprites, two
;;;; bullets or two stars the later one is in front.
;;;;
;;;; The stars do not change but for the scroll, so the machine works them out once into a table of 252, a place and six bits
;;;; of colour each, and here each is a sprite of one dot.

(in-package :isa.galaxvid)

(deflayers screen
  "the picture of the board with a star field: a map of cells, 8 sprites, 8 bullets and 252 stars"
  (:size 224 256)
  (:memory vram 1024 8)
  (:memory objects 256 8)
  (:memory tiles 4096 8)
  (:memory shapes 4096 8)
  (:chip r 2 8)
  (:chip stars 252 24)
  (:colours 128)
  (:cells tile tiles (8 8) 2 (+ (* 128 cell) (* 64 plane) (* 8 row) (- 7 column)))
  (:cells sprite shapes (16 16) 2 (+ (* 512 cell) (* 256 plane) (* 16 row) (* 8 (ash column -3)) (- 7 (logand column 7))))
  (:backdrop 0)
  (:layer map
    (:at x (logand (+ y (objects (+ 4 (* 2 (ash x -3))))) 255))
    (:cell tile (vram (+ (* 32 (ash py -3)) (ash px -3) 2)))
    (:colour (logior (* 4 (logand (objects (+ 5 (* 2 (ash px -3)))) 7)) dot))
    (:rank 3))
  (:sprites object (n 8 :last)
    (:let (at (+ 64 (* 4 n))) (top (objects at)))
    (:skip (or (= top 0) (>= top 248)))
    (:size 16 16)
    (:row (- y top))
    (:most 8)
    (:left (objects (+ at 3)))
    (:let (code (objects (+ at 1))))
    (:cell sprite (logand code 63) :flip-x (logbitp 6 code) :flip-y (logbitp 7 code))
    (:colour (logior (* 4 (logand (objects (+ at 2)) 7)) dot))
    (:rank 2))
  (:sprites bullet (n 8 :last)
    (:let (at (+ 96 (* 4 n))) (top (objects (+ at 1))))
    (:skip (or (= top 0) (>= top 253)))
    (:size 1 3)
    (:row (- y top))
    (:most 8)
    (:left (objects (+ at 3)))
    (:colour (if (= n 7) 96 97))
    (:rank 1))
  (:sprites star (n 252 :last)
    (:when (= (r 0) 1))
    (:let (entry (stars n)))
    (:size 1 1)
    (:row (- y (logand (+ (ash entry -8) (r 1)) 255)))
    (:most 252)
    (:left (logand entry 255))
    (:colour (+ 32 (logand (ash entry -16) 63)))
    (:rank 4)))
