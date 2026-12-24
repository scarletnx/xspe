;;;; screen.lisp - the picture of the 224 x 288 Z80 board.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The board has no video chip. Its logic shows 28 x 36 cells of 8 x 8 dots, and 8 sprites of 16 x 16 dots, both of 2 bits
;;;; a dot, through a table of 256 colours (a number of 6 bits of the cell or sprite, and its dot) that PROMs hold. The
;;;; monitor stands on its side, so the cells' memory is in an order of its own: the two top and the two bottom rows run
;;;; along it, the middle 32 rows across. A cell's dot 0 has a colour, a sprite's is clear; the first sprite is in front.

(in-package :isa.pacvid)

(deflayers screen
  "the picture of the 224 x 288 Z80 board: 28 x 36 cells and 8 sprites, 2 bits a dot, out of 256 colours"
  (:size 224 288)
  (:memory vram 1024 8)
  (:memory cram 1024 8)
  (:memory tiles 4096 8)
  (:memory shapes 4096 8)
  (:chip attr 16 8)
  (:chip pos 16 8)
  (:colours 256)
  ;; a byte is four dots of a column, a plane a nibble; a cell's lower half is first, a sprite's strips go round
  (:cells tile tiles (8 8) 2 (+ (* 128 cell) (* 64 (- 1 (ash row -2))) (* 8 (- 7 column)) (logand row 3) (* 4 plane)))
  (:cells sprite shapes (16 16) 2 (+ (* 512 cell) (* 256 (- 1 (ash column -3))) (* 64 (logand (+ (ash row -2) 1) 3))
                                     (* 8 (- 7 (logand column 7))) (logand row 3) (* 4 plane)))
  (:backdrop 0)
  (:layer map
    (:at x y)
    (:let (tx (ash px -3)) (ty (ash py -3))
          (at (logand (cond ((< ty 2) (+ #x3C2 (- 27 tx) (* ty 32)))
                            ((< ty 34) (+ #x40 (* (- 27 tx) 32) (- ty 2)))
                            (t (+ 2 (- 27 tx) (* (- ty 34) 32))))
                      #x3FF)))
    (:cell tile (vram at))
    (:shows t)
    (:colour (logior (* 4 (logand (cram at) 63)) dot))
    (:rank 1))
  (:sprites object (n 8)
    (:let (raw-x (pos (* 2 n))) (raw-y (pos (+ (* 2 n) 1))) (flags (attr (* 2 n))))
    (:skip (or (= raw-x 0) (= raw-y 0)))
    (:size 16 16)
    (:row (- y (- 272 raw-y)))
    (:most 8)
    (:left (- 240 raw-x))
    (:cell sprite (ash flags -2) :flip-x (logbitp 1 flags) :flip-y (logbitp 0 flags))
    (:colour (logior (* 4 (logand (attr (+ (* 2 n) 1)) 63)) dot))
    (:rank 0)))
