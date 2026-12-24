;;;; s16.lisp - the picture of Sega's System 16B: two planes of cells and 128 sprites, without a video chip of its own.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A plane is 64 x 32 cells of 8 x 8 dots out of one of four 4 KiB pages of tile RAM, whose last words say which page
;;;; each plane shows and how it scrolls. The back plane covers the picture; dot 0 of the front one lets through. A
;;;; sprite is as tall as its two lines say and as wide as twice its pitch, its dots 4 bits, 0 and 15 letting through.
;;;; SIZES says how many bytes of the cells' and the sprites' ROM there are: a dot past them lets through.

(in-package :isa.s16vid)

(deflayers s16b
  "Sega's System 16B: two planes of cells and 128 sprites"
  (:size 320 224)
  (:memory tram 65536 8)
  (:memory tchr 262144 8)
  (:memory schr 262144 8)
  (:chip sizes 2 32)
  (:chip obj 4096 8)
  (:colours 2048)
  (:let (bg-page (logand (tram #xFF81) 3))
        (fg-page (logand (tram #xFF83) 3))
        (fg-down (logand (logior (ash (tram #xFF90) 8) (tram #xFF91)) 511))
        (bg-down (logand (logior (ash (tram #xFF92) 8) (tram #xFF93)) 511))
        (fg-across (logand (logior (ash (tram #xFF98) 8) (tram #xFF99)) 511))
        (bg-across (logand (logior (ash (tram #xFF9A) 8) (tram #xFF9B)) 511)))
  (:cells tile tchr (8 8) 4 (+ (* 256 cell) (* 32 row) (* 8 (ash column -1)) (* 4 (logxor (logand column 1) 1)) plane))
  (:backdrop 0)
  (:layer back
    (:at (logand (+ x bg-across) 511) (logand (+ y bg-down) 255))
    (:let (at (+ (* 4096 bg-page) (* 128 (ash py -3)) (* 2 (ash px -3))))
          (entry (logior (ash (tram at) 8) (tram (+ at 1))))
          (number (logand entry 8191)))
    (:cell tile number)
    (:shows t)
    (:colour (logior (* 8 (logand (ash entry -5) 127)) (if (< (+ (* 32 number) (* 4 row) (ash column -1)) (sizes 0)) dot 0)))
    (:rank 3))
  (:layer front
    (:at (logand (+ x fg-across) 511) (logand (+ y fg-down) 255))
    (:let (at (+ (* 4096 fg-page) (* 128 (ash py -3)) (* 2 (ash px -3))))
          (entry (logior (ash (tram at) 8) (tram (+ at 1))))
          (number (logand entry 8191)))
    (:cell tile number)
    (:shows (and (/= dot 0) (< (+ (* 32 number) (* 4 row) (ash column -1)) (sizes 0))))
    (:colour (logior (* 8 (logand (ash entry -5) 127)) dot))
    (:rank 2))
  (:sprites object (n 128 :last)
    (:let (at (* 16 n))
          (lines (logior (ash (obj at) 8) (obj (+ at 1))))
          (top (logand lines 255))
          (bottom (ash lines -8))
          (pitch (max 1 (logand (obj (+ at 5)) 63)))
          (start (* 2 (logior (ash (obj (+ at 6)) 8) (obj (+ at 7))))))
    (:end (= lines #xFFFF))
    (:size (* 2 pitch) (max 0 (- bottom top)))
    (:row (- y top))
    (:most 128)
    (:left (- (logand (logior (ash (obj (+ at 2)) 8) (obj (+ at 3))) 511) 189))
    (:let (from (+ start (* pitch row))) (bank (logand (obj (+ at 8)) 63)) (place (+ from (ash across -1))))
    (:dot (if (logbitp 0 across) (logand (schr place) 15) (ash (schr place) -4)))
    (:shows (and (/= dot 0) (/= dot 15) (< place (sizes 1))))
    (:colour (logior 1024 (* 16 bank) dot))
    (:rank 1)))
