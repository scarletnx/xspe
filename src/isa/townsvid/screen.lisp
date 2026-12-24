;;;; screen.lisp - the picture of the board with two bitmaps and 1024 sprites.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Two layers lie in the video memory, the second 256 KiB after the first, each of 4 or 8 bits a dot out of 256 colours, or
;;;; of 15 bits a dot, the colour itself (green, red, blue, five bits each). One of the video's registers says which layer is
;;;; in front; the front one lets through what lies behind where the other is on. Over both, 1024 sprites of 16 x 16 dots
;;;; from a start number on, the later one in front, their places counted round 512, of 4 bits a dot through a table of 16
;;;; colours or of 15 bits a dot. A colour number is one of the 256, or 256 and the 15 bits.

(in-package :isa.townsvid)

(deflayers screen
  "the picture of two bitmap layers of 4, 8 or 15 bits a dot and 1024 sprites of 16 x 16 dots"
  (:size 320 240)
  (:memory vram 524288 8)
  (:memory sram 131072 8)
  (:chip vout 4 8)
  (:chip mode 1 8)
  (:chip spr 8 8)
  (:colours 65536)                ; a colour register is 16 bits: no number leaves the memory
  (:backdrop 256)
  (:layer low
    (:when (and (logbitp 0 (vout 0)) (/= (logand (mode 0) 3) 0)))
    (:let (m (logand (mode 0) 3))
          (at (cond ((= m 3) (+ (* y 640) (* 2 x))) ((= m 2) (+ (* y 320) x)) (t (+ (* y 160) (ash x -1)))))
          (byte (vram at))
          (word (logior byte (ash (vram (+ at 1)) 8)))
          (index (if (= m 2) byte (if (logbitp 0 x) (ash byte -4) (logand byte 15)))))
    (:shows (or (not (and (logbitp 4 (vout 0)) (logbitp 1 (vout 0))))
                (if (= m 3) (and (/= word 0) (< word 32768)) (/= index 0))))
    (:colour (if (= m 3) (+ 256 (logand word 32767)) index))
    (:rank (if (logbitp 4 (vout 0)) 1 2)))
  (:layer high
    (:when (and (logbitp 1 (vout 0)) (/= (logand (ash (mode 0) -2) 3) 0)))
    (:let (m (logand (ash (mode 0) -2) 3))
          (at (+ 262144 (cond ((= m 3) (+ (* y 640) (* 2 x))) ((= m 2) (+ (* y 320) x)) (t (+ (* y 160) (ash x -1))))))
          (byte (vram at))
          (word (logior byte (ash (vram (+ at 1)) 8)))
          (index (if (= m 2) byte (if (logbitp 0 x) (ash byte -4) (logand byte 15)))))
    (:shows (or (not (and (not (logbitp 4 (vout 0))) (logbitp 0 (vout 0))))
                (if (= m 3) (and (/= word 0) (< word 32768)) (/= index 0))))
    (:colour (if (= m 3) (+ 256 (logand word 32767)) index))
    (:rank (if (logbitp 4 (vout 0)) 2 1)))
  (:sprites object (n 1024 :last)
    (:when (logbitp 7 (spr 6)))
    (:let (at (* 8 n))
          (pattern (logand (logior (sram (+ at 4)) (ash (sram (+ at 5)) 8)) 1023))
          (turns (sram (+ at 5)))
          (tint (logior (sram (+ at 6)) (ash (sram (+ at 7)) 8))))
    (:skip (or (< n (logand (logior (spr 0) (ash (spr 1) 8)) 1023))
               (and (= pattern 0) (= tint 0))))
    (:size 16 16)
    (:row (logand (+ (- y (logior (sram (+ at 2)) (ash (sram (+ at 3)) 8))) (logior (spr 4) (ash (spr 5) 8))) 511))
    (:most 1024)
    (:left (logand (- (logior (sram at) (ash (sram (+ at 1)) 8)) (logior (spr 2) (ash (spr 3) 8))) 511))
    (:around 512)
    (:let (across-of (if (logbitp 7 turns) (- 15 across) across))
          (row-of (if (logbitp 6 turns) (- 15 row) row))
          (indexed (logbitp 15 tint))
          (byte (sram (+ (* pattern 128) (* row-of 8) (ash across-of -1))))
          (entry (if (logbitp 0 across-of) (ash byte -4) (logand byte 15)))
          (from (if indexed
                    (+ (* (logand tint 4095) 32) (* 2 entry))
                    (+ (* pattern 512) (* row-of 32) (* 2 across-of))))
          (word (logior (sram from) (ash (sram (+ from 1)) 8))))
    (:shows (if indexed (/= entry 0) (and (/= word 0) (< word 32768))))
    (:colour (+ 256 (logand word 32767)))
    (:rank 0)))
