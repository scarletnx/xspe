;;;; tile.lisp - the tile regions: the order's values, that it loses no byte, and the transfers through one.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A processor sees tiles in main memory, so each check here reads and writes the memory itself, and has
;;;; the RSX read and write it by its transfer classes (after util.lisp).

(in-package :isa.rsx)

(defun check (what ok)
  (unless ok (error "FAILED: ~A" what)))

;;; ---- the order ---------------------------------------------------------------------------------------

;; (pitch bank (x y offset) ...): the reference's own values (Emu/RSX/Common/tiled_dma_copy.hpp [RPCS3])
(defparameter *known*
  '((5120 0 (0 0 #x0) (32 0 #x100) (64 4 #x200) (256 0 #x8200) (5088 63 #x4FB60) (0 64 #x54000) (300 200 #xF4F0C)
     (5116 767 #x3BBB7C))
    (10240 0 (256 0 #x8200) (10208 63 #x9FB60) (0 64 #xA4000) (300 200 #x1E4F0C) (10236 767 #x77BB7C))
    (2560 3 (0 0 #xC000) (32 0 #xC100) (256 0 #x4200) (2528 63 #x27B60) (0 64 #x20000) (300 200 #x70F0C)
     (2556 767 #x1D3B7C))
    (1280 0 (256 0 #x4200) (1248 63 #x13960) (0 64 #x14200) (300 200 #x40D0C) (1276 767 #xEFB7C))
    (512 1 (0 0 #x4000) (256 0 #xC200) (480 63 #xFB60) (0 64 #x8000) (300 200 #x18F0C) (508 767 #x5BB7C))
    (1024 2 (0 0 #x8000) (256 0 #x200) (992 63 #x7B60) (0 64 #x1C000) (300 200 #x3CF0C) (1020 767 #xB3B7C))))

(defun order (tiles bank) (logior (rsx-tile-factor tiles) (ash bank 8)))

(dolist (k *known*)
  (destructuring-bind (pitch bank &rest points) k
    (let ((tiles (ash pitch -8)))
      (dolist (p points)
        (let ((got (rsx-tile-offset (first p) (second p) 0 0 pitch tiles (order tiles bank))))
          (check (format nil "pitch ~D bank ~D at ~D ~D: ~X, not ~X" pitch bank (first p) (second p) got (third p))
                 (= got (third p)))))
      (format t "pitch ~D bank ~D factor ~D: ~D places~%" pitch bank (rsx-tile-factor tiles) (length points)))))

;; each unit of 32 bytes has a place of its own in the region, and its bytes stay together
(dolist (k '((5120 0) (1280 1) (512 3)))
  (let* ((pitch (first k)) (tiles (ash pitch -8)) (o (order tiles (second k))) (size (* pitch 256))
         (seen (make-array (ash size -5) :initial-element nil)))
    (loop for at from 0 below size by 32 do
      (let ((place (rsx-tile-offset at 0 0 0 0 tiles o)))
        (check "a unit starts at a unit" (= (logand place 31) 0))
        (check "a place in the region" (< place size))
        (check "a place of its own" (null (aref seen (ash place -5))))
        (check "its last byte with it" (= (rsx-tile-offset (+ at 31) 0 0 0 0 tiles o) (+ place 31)))
        (setf (aref seen (ash place -5)) t)))
    (format t "pitch ~D: ~D units, each at a place of its own~%" pitch (ash size -5))))

;; a tile has its units where tile 0 has them, from the place of its own first byte on
(dolist (k '((5120 0) (1280 1) (512 3) (256 2) (3328 1)))
  (let* ((pitch (first k)) (tiles (ash pitch -8)) (o (order tiles (second k))))
    (dotimes (y 512)
      (loop for x from 0 below pitch by 4 do
        (check "a byte by its tile's first"
               (= (rsx-tile-offset x y 0 0 pitch tiles o)
                  (rsx-tile-in (rsx-tile-offset (logand x -256) (logand y -64) 0 0 pitch tiles o) y x)))))
    (format t "pitch ~D: 8 rows of tiles by the table of units~%" pitch)))

(format t "factors:~{ ~D~}~%" (mapcar #'rsx-tile-factor '(0 1 2 3 5 6 8 9 10 13 17 20 26 28 40 256)))

;;; ---- the regions -------------------------------------------------------------------------------------

(defconstant +region+ #x100000)         ; IO offset of the region: 1280 bytes a row, 256 rows
(defconstant +size+ #x50000)
(defconstant +pitch+ 1280)

(defparameter *r* (new-rsx))
(defun main (offset) (+ +io-base+ offset))

(let ((ea (main (+ +region+ 256))) (offset (+ +region+ 256)))
  (check "no region" (= (rsx-tile-at *r* offset) 0))
  (rsx-tile-set *r* 3 1 +region+ +size+ +pitch+ 0)
  (check "set, not in effect" (= (rsx-tile-at *r* offset) 0))
  (rsx-tile-bind *r* 3 1)
  (check "in effect" (= (rsx-tile-at *r* offset) 4))
  (check "its last byte" (= (rsx-tile-at *r* (+ +region+ +size+ -1)) 4))
  (check "the byte behind it" (= (rsx-tile-at *r* (+ +region+ +size+)) 0))
  (check "the byte before it" (= (rsx-tile-at *r* (- +region+ 1)) 0))
  (check "where it lies" (= (rsx-tile-ea *r* 4 ea) (main (+ +region+ #x4200))))
  (check "no tile, no change" (= (rsx-tile-ea *r* 0 ea) ea))
  (check "a unit's rest" (= (rsx-tile-run 4 (+ ea 20) 100) 12))
  (let ((none #xFFFFFFFFFFFFFFFF))
    (check "its own rows, to the region's end" (= (rsx-tile-corner *r* 4 ea 1024 +pitch+ 256) (ash 256 32)))
    (check "from a row on" (= (rsx-tile-corner *r* 4 (+ ea (* 70 +pitch+)) 1024 +pitch+ 1) (+ 70 (ash 256 32))))
    (check "a row past the end" (= (rsx-tile-corner *r* 4 ea 1024 +pitch+ 257) none))
    (check "a row over the pitch's end" (= (rsx-tile-corner *r* 4 ea 1025 +pitch+ 256) none))
    (check "rows of another pitch" (= (rsx-tile-corner *r* 4 ea 256 1024 4) none))
    (check "in no region" (= (rsx-tile-corner *r* 0 ea 1024 +pitch+ 1) none)))
  (dotimes (y 256)
    (loop for x from 0 below +pitch+ by 52 do
      (check "a byte by its tile's first"
             (= (rsx-tile-in (rsx-tile-first *r* 4 y x) y x) (rsx-tile-ea *r* 4 (main (+ +region+ (* y +pitch+) x)))))))
  (check "all of a row" (= (rsx-tile-run 0 (+ ea 20) 100) 100))
  ;; a region of the RSX's own memory: the processors see its rows
  (rsx-tile-set *r* 4 0 0 #x100000 +pitch+ 0)
  (rsx-tile-bind *r* 4 1)
  (check "the RSX's memory" (= (rsx-tile-at *r* (wrap 32 (+ #xC0000100 (rsx-window 0 0 #xC0000000)))) 0))
  (check "main memory" (= (rsx-tile-at *r* (wrap 32 (+ ea (rsx-window 1 +region+ (main +region+))))) 4))
  (rsx-tile-bind *r* 3 0)
  (check "out of effect" (= (rsx-tile-at *r* offset) 0))
  (rsx-tile-bind *r* 3 1)
  (format t "regions: ok~%"))

;; the widest pitch, 256 tiles, whose own factor would be the bank's bit; a wider one the RSX has not
(let ((*r* (new-rsx)) (wide #x10000))
  (dotimes (bank 4)
    (rsx-tile-set *r* 0 1 +region+ (* 64 wide) wide bank)
    (rsx-tile-bind *r* 0 1)
    (check "in effect" (= (rsx-tile-at *r* +region+) 1))
    (loop for at from 0 below (* 64 wide) by 4100
          do (check "its order" (= (rsx-tile-ea *r* 1 (main (+ +region+ at)))
                                   (main (+ +region+ (rsx-tile-offset at 0 0 0 0 256 (order 4 bank)))))))) ; as 8 to 128
  (dolist (pitch '(#x20000 #x40000 #x1000000))
    (rsx-tile-set *r* 0 1 +region+ (* 64 wide) pitch 0)
    (check "no such pitch" (= (rsx-tile-at *r* +region+) 0))
    (check "and nothing else of the region" (= (logand (rsx-tile-word *r* 0 3) #x3FF00) #x30000)))
  (format t "the widest pitch, and wider ones: ok~%"))

;; the memory that a surface's tiles lie in: 64 KiB of it at least, and what lies outside of the region as it is
(flet ((span (ea bytes) (let ((s (rsx-tile-span *r* 4 ea bytes))) (list (ldb (byte 32 0) s) (ldb (byte 32 32) s)))))
  (format t "spans:~{ ~{~X+~X~}~}~%" (list (span (main +region+) 1280) (span (main (+ +region+ #x28000)) #x28000)))
  (dolist (out (list (list (main (- +region+ 256)) 512) (list (main (+ +region+ +size+)) 512) (list (main +region+) 0)))
    (check "outside" (equal (span (first out) (second out)) out)))
  (format t "outside of the region: ok~%"))

;;; ---- transfers ---------------------------------------------------------------------------------------

(defun pixel (x y) (logior #xA0000000 (ash y 12) x))
(defconstant +w+ 160)                   ; the picture: 160 x 72, 640 bytes a row, into column 40 of the region
(defconstant +h+ 72)
(defconstant +left+ 160)

(defun picture (address)
  (dotimes (y +h+) (dotimes (x +w+) (mem-write 32 (+ address (* 640 y) (* 4 x)) (pixel x y)))))

(defun in-tiles-p ()
  "the processor finds each pixel where the region's order puts it"
  (dotimes (y +h+ t)
    (dotimes (x +w+)
      (unless (= (mem-read 32 (main (+ +region+ (rsx-tile-offset (+ +left+ (* 4 x)) y 0 0 +pitch+ 5 1)))) (pixel x y))
        (return-from in-tiles-p nil)))))

(defun in-rows-p (address)
  (dotimes (y +h+ t)
    (dotimes (x +w+)
      (unless (= (mem-read 32 (+ address (* 640 y) (* 4 x))) (pixel x y)) (return-from in-rows-p nil)))))

(defun wipe (address bytes) (loop for a from 0 below bytes by 4 do (mem-write 32 (+ address a) 0)))

(defun commands (words)
  (let ((list (rsx-assemble #x1000 words)))
    (load-commands #x1000 list)
    (set-put (+ #x1000 (* 4 (length list))))
    (run *r*)))

;; the PPU's picture in the RSX's memory, by NV0039 into the region
(picture #xC0000000)
(commands `((NV0039_SET_CONTEXT_DMA_BUFFER_IN #xFEED0000 #xFEED0001)
            (NV0039_OFFSET_IN 0 ,(+ +region+ +left+) 640 ,+pitch+ 640 ,+h+ #x101 0)))
(check "NV0039 into tiles" (in-tiles-p))
;; and out of it
(wipe #xC0100000 (* 640 +h+))
(commands `((NV0039_SET_CONTEXT_DMA_BUFFER_IN #xFEED0001 #xFEED0000)
            (NV0039_OFFSET_IN ,(+ +region+ +left+) #x100000 ,+pitch+ 640 640 ,+h+ #x101 0)))
(check "NV0039 out of tiles" (in-rows-p #xC0100000))
(format t "NV0039: ok~%")

(defun blit (from from-offset from-pitch to to-offset to-pitch operation)
  "a picture of +W+ x +H+ by NV3089, a pixel a pixel"
  `((NV3062_SET_CONTEXT_DMA_IMAGE_DESTIN ,to)
    (NV3062_SET_COLOR_FORMAT 10 ,(logior from-pitch (ash to-pitch 16)) 0 ,to-offset)
    (NV3089_SET_CONTEXT_DMA_IMAGE ,from)
    (NV3089_SET_CONTEXT_SURFACE #x313371C3)
    (NV3089_SET_COLOR_CONVERSION 1 3 ,operation 0 ,(logior +w+ (ash +h+ 16)) 0 ,(logior +w+ (ash +h+ 16))
                                 #x100000 #x100000)
    (NV3089_IMAGE_IN_SIZE ,(logior +w+ (ash +h+ 16)) ,from-pitch ,from-offset 0)))

;; row by row, and by the scaler's own loop (operation 1 leaves zeroes out: the same picture)
(wipe (main +region+) +size+)
(commands (blit #xFEED0000 0 640 #xFEED0001 (+ +region+ +left+) +pitch+ 3))
(check "NV3089 into tiles" (in-tiles-p))
(wipe #xC0100000 (* 640 +h+))
(commands (blit #xFEED0001 (+ +region+ +left+) +pitch+ #xFEED0000 #x100000 640 3))
(check "NV3089 out of tiles" (in-rows-p #xC0100000))
(wipe (main +region+) +size+)
(commands (blit #xFEED0000 0 640 #xFEED0001 (+ +region+ +left+) +pitch+ 1))
(check "NV3089 by pixels into tiles" (in-tiles-p))
(wipe #xC0100000 (* 640 +h+))
(commands (blit #xFEED0001 (+ +region+ +left+) +pitch+ #xFEED0000 #x100000 640 1))
(check "NV3089 by pixels out of tiles" (in-rows-p #xC0100000))
(format t "NV3089: ok~%")

;; the processor's own words into the region (NV308A), row 65: the second row of tiles
(wipe (main +region+) +size+)
(commands `((NV3062_SET_CONTEXT_DMA_IMAGE_DESTIN #xFEED0001)
            (NV3062_SET_COLOR_FORMAT 10 ,(logior +pitch+ (ash +pitch+ 16)) 0 ,+region+)
            (NV308A_SET_CONTEXT_SURFACE #x313371C3)
            (NV308A_POINT ,(logior 63 (ash 65 16)) ,(logior 2 (ash 1 16)) ,(logior 2 (ash 1 16)))
            (NV308A_COLOR #x11223344 #x55667788)))
(dolist (p '((63 #x11223344) (64 #x55667788)))
  (check "NV308A into tiles"
         (= (mem-read 32 (main (+ +region+ (rsx-tile-offset (* 4 (first p)) 65 0 0 +pitch+ 5 1)))) (second p))))
(format t "NV308A: ok~%")

;; the region's memory mapped for the RSX a second time, at offsets that no region has: rows there, whoever writes them
(defconstant +plain+ #x8000000)
(rsx-map-io *r* (main 0) 0 #x1000000)
(rsx-map-io *r* (main +region+) +plain+ #x100000)

(defun in-plain-rows-p ()
  (dotimes (y +h+ t)
    (dotimes (x +w+)
      (unless (= (mem-read 32 (main (+ +region+ +left+ (* y +pitch+) (* 4 x)))) (pixel x y))
        (return-from in-plain-rows-p nil)))))

(wipe (main +region+) +size+)
(commands (blit #xFEED0000 0 640 #xFEED0001 (+ +plain+ +left+) +pitch+ 3))
(check "NV3089 past the region" (in-plain-rows-p))
(wipe #xC0100000 (* 640 +h+))
(commands `((NV0039_SET_CONTEXT_DMA_BUFFER_IN #xFEED0001 #xFEED0000)
            (NV0039_OFFSET_IN ,(+ +plain+ +left+) #x100000 ,+pitch+ 640 640 ,+h+ #x101 0)))
(check "NV0039 past the region" (in-rows-p #xC0100000))
(wipe (main +region+) +size+)
(commands (blit #xFEED0000 0 640 #xFEED0001 (+ +region+ +left+) +pitch+ 3))
(check "and still into tiles at the region's own offset" (in-tiles-p))
(format t "the same memory at another offset: ok~%")
