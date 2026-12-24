;;;; vdc.lisp - the picture of Hudson's HuC6270.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One map of 8 x 8 cells of 32, 64 or 128 by 32 or 64 that scrolls both ways, and 64 sprites of 16 or 32 dots by 16, 32 or
;;;; 64, made of 16 x 16 cells; 4 bits a dot, 16 colours a cell or sprite. A machine gives the chip's registers, its VRAM and
;;;; its table of sprites, where its colour numbers begin and the ranks of the two: HUC6270-SPRITES and HUC6270-MAP are the
;;;; two parts of one chip's picture.

(in-package :isa.huc6270)

;; the parts of a picture are macros that give one clause: DEFINE-VDC-PICTURE puts it among DEFLAYERS' own, and
;; tools/ci/picture-sweep.py --plant changes their numbers
(defmacro huc6270-map-cells (cells vram)
  "the map's cells: two planes in a word, sixteen words a cell"
  `(:cells ,cells ,vram (8 8) 4 (+ (* 256 cell) (* 128 (floor plane 2)) (* 16 row) (* 8 (mod plane 2)) (- 7 column))))

(defmacro huc6270-sprite-cells (cells vram)
  "the sprites' cells: a plane in sixteen words, 64 words a cell"
  `(:cells ,cells ,vram (16 16) 4 (+ (* 1024 cell) (* 256 plane) (* 16 row) (- 15 column))))

(defmacro huc6270-map (name cells vram r when base rank)
  "the map of one chip: R its registers' first place, BASE where its colour numbers begin"
  `(:layer ,name
     (:when ,when)
     (:let (size (r ,(+ r 9)))
           (map-wide (case (bit-field size 4 2) (0 32) (1 64) (t 128)))
           (map-tall (if (logbitp 6 size) 64 32)))
     (:at (logand (+ x (r ,(+ r 7))) (- (* map-wide 8) 1)) (logand (+ y (r ,(+ r 8))) (- (* map-tall 8) 1)))
     (:let (entry (,vram (+ (ash px -3) (* map-wide (ash py -3))))))
     (:cell ,cells (bit-field entry 0 12))
     (:colour (logand (+ ,base (* (bit-field entry 12 4) 16) dot) 511))
     (:rank ,rank)))

(defmacro huc6270-sprites (name cells satb when base rank)
  "the sprites of one chip, SATB its table of 64 x 4 words; the first is in front"
  `(:sprites ,name (n 64)
     (:when ,when)
     (:let (attr (,satb (+ (* 4 n) 3))))
     (:size (if (logbitp 8 attr) 32 16) (case (bit-field attr 12 2) (0 16) (1 32) (t 64)))
     (:row (- y (- (logand (,satb (* 4 n)) 1023) 64)))
     (:most 64)
     (:left (- (logand (,satb (+ (* 4 n) 1)) 1023) 32))
     (:let (first-cell (logand (ash (,satb (+ (* 4 n) 2)) -1) 1023)))
     (:cell ,cells (+ first-cell (ash column -4) (* 2 (ash row -4))) :flip-x (logbitp 11 attr) :flip-y (logbitp 15 attr))
     (:colour (logand (+ ,base (* (logand attr 15) 16) dot) 511))
     (:rank ,rank)))

(defmacro define-vdc-picture (name doc &body clauses)
  "DEFLAYERS of a picture of HuC6270s; a (HUC6270-... args) among CLAUSES is the clause that the macro gives"
  `(deflayers ,name ,doc
     ,@(loop for c in clauses
             collect (if (macro-function (car c)) (macroexpand-1 c) c))))

(define-vdc-picture vdc
  "the picture of one HuC6270 before 512 colours: a map of cells and 64 sprites in front of it"
  (:size 256 240)
  (:memory vram 32768 16)
  (:chip r 32 16)
  (:chip satb 256 16)
  (:colours 512)
  (huc6270-map-cells tile vram)
  (huc6270-sprite-cells block vram)
  (:backdrop (if (logbitp 7 (r 5)) 0 256))
  (huc6270-sprites sprite block satb (logbitp 6 (r 5)) 256 0)
  (huc6270-map map tile vram 0 (logbitp 7 (r 5)) 0 1))

(define-vdc-picture vdc-pair
  "the picture of two HuC6270s, VDC-A and VDC-B, before 512 colours: the HuC6261 puts each map and table by a priority of 0 to 7"
  (:size 256 240)
  (:memory vram0 32768 16)
  (:memory vram1 32768 16)
  (:chip r 64 16)
  (:chip satb0 256 16)
  (:chip satb1 256 16)
  (:chip vce 16 16)
  (:colours 512)
  (huc6270-map-cells tile0 vram0)
  (huc6270-map-cells tile1 vram1)
  (huc6270-sprite-cells block0 vram0)
  (huc6270-sprite-cells block1 vram1)
  (:backdrop 0)
  ;; of equal priorities the one said first is in front: A's sprites, B's, A's map, B's. The colours of each chip begin
  ;; where register 4 says, twice its byte; a priority of 0 hides
  (huc6270-sprites a-sprite block0 satb0 (and (logbitp 12 (vce 0)) (/= (bit-field (vce 8) 3 3) 0) (logbitp 6 (r 5)))
                   (+ (* (logand (vce 4) 255) 2) 256) (- 7 (bit-field (vce 8) 3 3)))
  (huc6270-sprites b-sprite block1 satb1 (and (logbitp 13 (vce 0)) (/= (bit-field (vce 8) 9 3) 0) (logbitp 6 (r 37)))
                   (+ (* (bit-field (vce 4) 8 8) 2) 256) (- 7 (bit-field (vce 8) 9 3)))
  (huc6270-map a-map tile0 vram0 0 (and (logbitp 12 (vce 0)) (/= (bit-field (vce 8) 0 3) 0) (logbitp 7 (r 5)))
               (* (logand (vce 4) 255) 2) (- 7 (bit-field (vce 8) 0 3)))
  (huc6270-map b-map tile1 vram1 32 (and (logbitp 13 (vce 0)) (/= (bit-field (vce 8) 6 3) 0) (logbitp 7 (r 37)))
               (* (bit-field (vce 4) 8 8) 2) (- 7 (bit-field (vce 8) 6 3))))
