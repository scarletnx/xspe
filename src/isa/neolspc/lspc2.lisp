;;;; lspc2.lisp - the picture of SNK's LSPC2: the strips of sprites and the fixed layer in front of them.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; VRAM is words. A strip's cells are at 64 times its number, two words each: the tile's low 16 bits, and the palette in
;;;; the high byte, the tile's bits 16 to 19, and the turns. #x8200 + N says its top (496 - Y), its height in tiles (32 at
;;;; the most) and whether it hangs on the strip before it: then it keeps that one's top and height and stands 16 dots to
;;;; the right. #x8400 + N says where an unhung strip stands. The fixed layer's cells are at #x7000, column by column. A
;;;; tile whose number lies past its ROM lets through, as does dot 0. R says which palette bank is read and whether it is
;;;; dimmed: the colour number is the palette's colour, 4096 more for the second bank, 8192 more for the dimmed ones.

(in-package :isa.neolspc)

(deflayers lspc2
  "LSPC2: 380 strips of sprites that hang on one another, and the fixed layer"
  (:size 320 224)
  (:memory vram 34816 16)
  (:memory srom 524288 8)
  (:memory crom 16777216 8)
  (:chip r 1 8)
  (:chip sizes 2 32)
  (:colours 16384)
  (:let (bank (* 4096 (logand (r 0) 3))))
  (:cells tile srom (8 8) 4 (+ (* 256 cell) (* 64 (logxor (ash column -1) 2)) (* 8 row) (* 4 (logand column 1)) plane))
  (:backdrop (logior bank #xFFF))
  (:layer fix
    (:let (entry (vram (+ #x7000 (* 32 (ash x -3)) (ash (+ y 16) -3))))
          (code (logand entry 4095)))
    (:at x (+ y 16))
    (:cell tile code)
    (:shows (and (/= dot 0) (< code (ash (sizes 0) -5))))
    (:colour (logior bank (* 16 (ash entry -12)) dot))
    (:rank 1))
  (:sprites object (n 381 :last)
    (:let (look (vram (+ #x8200 n)))
          (place (vram (+ #x8400 n)))
          (hangs (logbitp 6 look)))
    (:skip (= n 0))
    (:along left 511 (if (= n 0) 0 (if hangs (logand (+ left 16) 511) (logand (ash place -7) 511))))
    (:along top 511 (if (= n 0) 0 (if hangs top (logand (- 496 (ash look -7)) 511))))
    (:along tiles 32 (if (= n 0) 0 (if hangs tiles (if (< (logand look 63) 32) (logand look 63) 32))))
    (:size 16 (* 16 tiles))
    (:row (logand (- (+ y 16) top) 511))
    (:most 381)
    (:around 512)
    (:left left)
    (:let (at (+ (* 64 n) (* 2 (ash row -4))))
          (low (vram at))
          (high (vram (+ at 1)))
          (code (logior low (ash (logand (ash high -4) 15) 16)))
          (tx (if (logbitp 0 high) (- 15 across) across))
          (ty (if (logbitp 1 high) (- 15 (logand row 15)) (logand row 15)))
          (from (+ (* 128 code) (if (< tx 8) 64 0) (* 4 ty)))
          (bit (logand tx 7)))
    (:dot (logior (logand (ash (crom from) (- bit)) 1)
                  (ash (logand (ash (crom (+ from 1)) (- bit)) 1) 1)
                  (ash (logand (ash (crom (+ from 2)) (- bit)) 1) 2)
                  (ash (logand (ash (crom (+ from 3)) (- bit)) 1) 3)))
    (:shows (and (/= dot 0) (< code (ash (sizes 1) -7))))
    (:colour (logior bank (* 16 (ash high -8)) dot))
    (:rank 2)))
