;;;; screen.lisp - the picture of the TKG4 board.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The board has no video chip. Its logic shows one map of 28 x 32 cells of 8 x 8 dots, taken from a memory 32 cells wide
;;;; past its first two columns, and 128 sprites of 16 x 16 dots, both of 2 bits a dot, through a table of 256 colours that
;;;; a PROM holds. Dot 0 is clear; where nothing lies the picture is black. Of two sprites the later one is in front.

(in-package :isa.dkongvid)

(deflayers screen
  "the picture of the TKG4 board: a map of cells and 128 sprites, 2 bits a dot, out of 256 colours"
  (:size 224 256)
  (:memory vram 1024 8)
  (:memory tiles 4096 8)
  (:memory shapes 8192 8)
  (:chip oam 512 8)
  (:chip bank 1 8)
  (:colours 256)
  (:cells tile tiles (8 8) 2 (+ (* 128 cell) (* 64 plane) (* 8 row) (- 7 column)))
  (:cells sprite shapes (16 16) 2 (+ (* 512 cell) (* 256 plane) (* 16 row) (* 8 (ash column -3)) (- 7 (logand column 7))))
  (:backdrop 0)
  (:layer map
    (:at x y)
    (:cell tile (vram (+ (* 32 (ash py -3)) (ash px -3) 2)))
    ;; the three fields do not share a bit; LOGIOR says it, and the number stays in 8 bits where the graph takes a line's value as wide as its register
    (:colour (logior (* 64 (logand (bank 0) 3)) (* 4 (logand (+ (ash py -3) (ash px -3)) 15)) dot))
    (:rank 1))
  (:sprites object (n 128 :last)
    (:let (at (* 4 n)) (top (oam at)))
    (:skip (or (= top 0) (>= top 240)))
    (:size 16 16)
    (:row (- y top))
    (:most 128)
    (:left (oam (+ at 3)))
    (:let (code (oam (+ at 1))) (attr (oam (+ at 2))))
    (:cell sprite (logand code 127) :flip-x (logbitp 7 code) :flip-y (logbitp 7 attr))
    (:colour (logior (* 4 (logand attr 63)) dot))
    (:rank 0)))
