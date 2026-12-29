;;;; tile.lisp - the RSX's tile regions: where the bytes of a picture in one lie in memory.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The RSX has 15 tile regions, each a run of 64 KiB pages of its own memory or of main memory with a
;;;; pitch. A surface, a texture or a transfer in a region is addressed as if its rows lay one after
;;;; another, and the memory controller puts them in tiles: 256 bytes by 64 rows, four tiles to 64 KiB,
;;;; each made of units of 32 bytes by 4 rows (128 bytes, 8 x 4 pixels of 4 bytes). In the RSX's own
;;;; memory the processors go through the same controller, so nobody sees it. In MAIN memory they do not:
;;;; a PPU or an SPU that reads what the RSX drew there finds the tiles, and one that writes for the RSX
;;;; has to write tiles. So only the regions of main memory count here.
;;;;
;;;; RSX-TILE-OFFSET is the one description of the order: a lane (core DEFLANE), the CPU's function here,
;;;; and the presenter's shader by DEFINE-DETILE. Which bits of an address choose the bank and the column:
;;;; [RPCS3] (Emu/RSX/Common/tiled_dma_copy.hpp), facts only.
;;;;
;;;;   (rsx-tile-set rsx i location offset size pitch bank)   region I as the driver sets it
;;;;   (rsx-tile-bind rsx i on)                                in effect, or not
;;;;   (rsx-tile-at rsx offset)        the region + 1 that the RSX's OFFSET of main memory lies in, 0 for none
;;;;   (rsx-window location offset ea) what to add to an address for its offset, for all of a surface
;;;;   (rsx-tile-ea rsx tile ea)       where the byte that the RSX calls EA lies (TILE 0: at EA)
;;;;   (rsx-tile-run tile ea n)        how many of the N bytes from EA on lie one after another there
;;;;   (rsx-tile-corner rsx tile ea row pitch rows)   a picture's first byte in the region: its row | its byte << 32
;;;;   (rsx-tile-first rsx tile y x)   where the first byte of the tile lies that has byte X of the region's row Y
;;;;   (rsx-tile-in first y x)         where that byte X lies then, without the lane

(in-package :isa.rsx)

(defconstant +rsx-tiles+ 15)
(defconstant +rsx-tile-unit+ 32)        ; the bytes of a row that stay together

(deflane rsx-tile-offset (x y z base stride tiles order)
  "the offset in its region of byte X of row Y of a picture that starts BASE bytes into the region, its rows STRIDE
   bytes apart; the region's pitch is TILES tiles, ORDER its factor (RSX-TILE-FACTOR) and its bank << 8. Z: no slices"
  (declare (type u32 x y z base stride tiles order) (ignorable z))
  (let* ((at (+ base (* y stride) x))
         (cell (ash at -8))
         (line (truncate cell tiles))
         (down (ash line -6))              ; the row of tiles
         (row (logand line 63))            ; the row in its tile
         (tile (+ (* down tiles) (rem cell tiles)))
         (turn (logand 3 (if (= (logand order 255) 2) (+ tile (* 2 (logand down 1))) tile)))
         ;; from one tile to the next the banks go 0 2 1 3, and on by one a row of tiles; a pitch of factor 1: 0 1 2 3
         (bank (logand 3 (+ (ash order -8)
                            (if (= (logand order 255) 1) turn (+ (* 2 (logand turn 1)) (ash turn -1) down)))))
         (unit (logior (ash (ash tile -2) 16) (ash bank 14) (ash (ash row -3) 11) (ash (logand 7 (ash at -5)) 8)
                       (ash (logand 1 (logxor (ash row -2) (ash at -6))) 7)
                       (ash (logand row 3) 5) (logand at 31)))
         (half (logxor unit (ash (logand 1 (logxor (ash unit -12) (ash unit -14) bank tile)) 9))))
    (declare (type u32 at cell line down row tile turn bank unit half))
    (logxor half (ash (logand 1 (ash unit -11)) 10))))

;; Of a unit's place, its tile and the tile's bank choose the bits from 14 up, and an odd tile has bit 9 the other way
;; round than an even one. The rest is the unit's own, whatever the tile. So byte X of row Y of a tile lies at the place
;; of the tile's first byte XOR the place of the same byte of tile 0, and a picture needs the lane once a tile.
(defmacro define-rsx-tile-units ()
  `(progn
     (declaim (type (simple-array u16 (512)) *rsx-tile-units*))
     (defvar *rsx-tile-units*
       (make-array 512 :element-type 'u16
                       :initial-contents ',(loop for y below 64
                                                 nconc (loop for x from 0 below 256 by +rsx-tile-unit+
                                                             collect (rsx-tile-offset x y 0 0 256 1 1))))
       "where unit K of 32 bytes of row Y of tile 0 lies: word 8 Y + K, by RSX-TILE-OFFSET")))
(define-rsx-tile-units)

(defun rsx-tile-factor (tiles)
  "a pitch of TILES tiles without its odd prime, of which a pitch has one at most (a power of two is its own) -> 0 for a
   pitch that the RSX has not: 256 tiles, 64 KiB, is the widest"
  (declare (type u32 tiles))
  (cond ((or (= tiles 0) (> tiles 256)) 0)
        ((= (logand tiles (- tiles 1)) 0) tiles)
        (t (let ((odd tiles))
             (declare (type u32 odd))
             (loop while (= (logand odd 1) 0) do (setq odd (ash odd -1)))
             (if (or (= odd 3) (= odd 5) (= odd 7) (= odd 11) (= odd 13)) (truncate tiles odd) 0)))))

;; a region's four words in RSX-TILES: its first byte (an offset in its location), its bytes, its pitch in tiles,
;; and factor | bank << 8 | location << 16 | in effect << 17. A factor above 4 is as good as 4 to RSX-TILE-OFFSET, and
;; the widest pitch's own, 256, would be the bank's bit
(defmacro rsx-tile-word (rsx i k) `(aref (rsx-tiles ,rsx) (+ (* 4 ,i) ,k)))

(defun rsx-tile-set (rsx i location offset size pitch bank)
  "region I is SIZE bytes at OFFSET of LOCATION (0 the RSX's memory, 1 main memory), its rows PITCH bytes; whether it is
   in effect stays"
  (declare (type rsx rsx) (type u32 i location offset size pitch bank))
  (when (< i +rsx-tiles+)
    (setf (rsx-tile-word rsx i 0) offset
          (rsx-tile-word rsx i 1) size
          (rsx-tile-word rsx i 2) (ash pitch -8)
          (rsx-tile-word rsx i 3) (logior (min 4 (rsx-tile-factor (ash pitch -8))) (ash (logand bank 3) 8)
                                          (ash (logand location 1) 16) (logand (rsx-tile-word rsx i 3) #x20000))))
  nil)

(defun rsx-tile-bind (rsx i on)
  "region I is in effect (ON 1), or not any more"
  (declare (type rsx rsx) (type u32 i) (type u1 on))
  (when (< i +rsx-tiles+)
    (setf (rsx-tile-word rsx i 3) (logior (logand (rsx-tile-word rsx i 3) #x1FFFF) (ash on 17))))
  nil)

;; A region is a run of the RSX's offsets and not of memory. A title may map the same memory for the RSX at two offsets,
;; one in a region and one in none (BLUS31162 does: A00000h and 8000000h): it draws in tiles through the first, and
;; copies plain rows for the SPUs through the second.
(defun rsx-tile-at (rsx offset)
  "the region in effect, + 1, that OFFSET of main memory lies in, 0 for none"
  (declare (type rsx rsx) (type u32 offset))
  (dotimes (i +rsx-tiles+ 0)
    (when (and (= (ash (rsx-tile-word rsx i 3) -16) 3) (/= (logand (rsx-tile-word rsx i 3) 255) 0)
               (< (wrap 32 (- offset (rsx-tile-word rsx i 0))) (rsx-tile-word rsx i 1)))
      (return (+ i 1)))))

(defun rsx-window (location offset ea)
  "what to add to an effective address for the RSX's offset, in a surface that starts at OFFSET of LOCATION, which is at
   EA. In the RSX's own memory, whose tiles nobody sees, that is an offset past all of main memory's"
  (declare (type u32 location offset ea))
  (wrap 32 (- (if (or (= location 1) (= location #xFEED0001)) offset (logior offset #x80000000)) ea)))

(defun rsx-tile-ea (rsx tile ea)
  "where the byte that the RSX addresses as EA lies, in region TILE - 1; EA itself outside it, or with TILE 0"
  (declare (type rsx rsx) (type u32 tile ea))
  (when (= tile 0) (return-from rsx-tile-ea ea))
  (let* ((i (- tile 1)) (offset (rsx-tile-word rsx i 0)) (at (wrap 32 (- ea (rsx-io rsx offset)))))
    (declare (type u32 i offset at))
    (if (>= at (rsx-tile-word rsx i 1))
        ea
        (rsx-io rsx (wrap 32 (+ offset (rsx-tile-offset at 0 0 0 0 (rsx-tile-word rsx i 2)
                                                        (logand (rsx-tile-word rsx i 3) #xFFFF))))))))

(defun rsx-tile-span (rsx tile ea bytes)
  "the memory that holds the BYTES that the RSX counts from EA on in region TILE - 1: its first address | its bytes <<
   32. A row of tiles has 64 rows, and the memory goes by four tiles of 16 KiB. A region whose size is no whole number of
   rows of tiles has bytes of its last row after its end. An EA outside the region is where it is (RSX-TILE-EA)"
  (declare (type rsx rsx) (type u32 tile ea bytes))
  (let* ((i (- tile 1)) (base (rsx-io rsx (rsx-tile-word rsx i 0))) (tiles (* 64 256 (rsx-tile-word rsx i 2)))
         (at (wrap 32 (- ea base))))
    (declare (type u32 i base tiles at))
    (if (or (= bytes 0) (= tiles 0) (>= at (rsx-tile-word rsx i 1)))
        (logior ea (ash bytes 32))
        (let ((from (logand (* tiles (floor at tiles)) #xFFFF0000))
              (end (logand (+ (* tiles (ceiling (+ at bytes) tiles)) #xFFFF) #xFFFF0000)))
          (declare (type u32 from end))
          (logior (wrap 32 (+ base from)) (ash (- end from) 32))))))

(defun rsx-tile-shape (rsx tile)
  "what tells region TILE - 1 from another: a texture's memory stays the same while its region changes"
  (declare (type rsx rsx) (type u32 tile))
  (let ((i (- tile 1)))
    (declare (type u32 i))
    (logior (rsx-tile-word rsx i 0) (ash (logxor (rsx-tile-word rsx i 2) (ash (rsx-tile-word rsx i 3) 12)) 32))))

(defun rsx-tile-run (tile ea n)
  "how many of the N bytes from EA on lie one after another where RSX-TILE-EA puts the first"
  (declare (type u32 tile ea n))
  (if (= tile 0) n (min n (- +rsx-tile-unit+ (logand ea (- +rsx-tile-unit+ 1))))))

(defun rsx-tile-corner (rsx tile ea row pitch rows)
  "for a picture of ROWS rows of ROW bytes, PITCH apart from EA on, that are rows of region TILE - 1 and all in it: the
   region's row that EA is in | which byte of it << 32. RSX-TILE-FIRST and RSX-TILE-IN say where its bytes lie. All
   ones for any other, whose units have to be asked for one after another (RSX-TILE-EA)"
  (declare (type rsx rsx) (type u32 tile ea row pitch rows))
  (if (or (= tile 0) (= row 0) (= rows 0))
      #xFFFFFFFFFFFFFFFF
      (let* ((i (- tile 1)) (at (wrap 32 (- ea (rsx-io rsx (rsx-tile-word rsx i 0)))))
             (whole (ash (rsx-tile-word rsx i 2) 8)))
        (declare (type u32 i at whole))
        (if (and (= pitch whole) (<= (+ (rem at whole) row) whole)
                 (<= (+ at (* (- rows 1) pitch) row) (rsx-tile-word rsx i 1)))
            (logior (truncate at whole) (ash (rem at whole) 32))
            #xFFFFFFFFFFFFFFFF))))

(defun rsx-tile-first (rsx tile y x)
  "where the first byte of the tile lies that has byte X of row Y of region TILE - 1"
  (declare (type rsx rsx) (type u32 tile y x))
  (let ((i (- tile 1)))
    (declare (type u32 i))
    (rsx-tile-ea rsx tile (wrap 32 (+ (rsx-io rsx (rsx-tile-word rsx i 0)) (logand x #xFFFFFF00)
                                      (* (ash (rsx-tile-word rsx i 2) 8) (logand y #xFFFFFFC0)))))))

(defmacro rsx-tile-in (first y x)
  "where byte X of row Y lies, whose tile's first byte lies at FIRST"
  `(+ (logxor ,first (aref *rsx-tile-units* (+ (* 8 (logand ,y 63)) (ldb (byte 3 5) ,x)))) (logand ,x 31)))
