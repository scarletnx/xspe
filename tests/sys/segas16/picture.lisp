;;;; picture.lisp - random states of the Sega System 16B picture (tests/grv/picstates.lisp), written through the bus.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;; given: (>= x +screen-w+): a pixel outside the picture is not asked for (S16-SIZE)
;; given: (>= y +screen-h+): nor is one below it, and S16-RENDER-FRAME makes no line there
;; equal: 0 as 1 in (:backdrop 0): the back plane shows at every dot, its (:SHOWS T)
;; equal: #xFF90 as 65408 in (fg-down: a plane is 256 dots high, so the high byte of a scroll down is never seen
;; equal: #xFF90 as 65425 in (fg-down: a plane is 256 dots high, so the high byte of a scroll down is never seen
;; equal: 8 as 9 in (fg-down: a plane is 256 dots high, so the high byte of a scroll down is never seen
;; equal: #xFF92 as 65424 in (bg-down: a plane is 256 dots high, so the high byte of a scroll down is never seen
;; equal: #xFF92 as 65427 in (bg-down: a plane is 256 dots high, so the high byte of a scroll down is never seen
;; equal: 8 as 9 in (bg-down: a plane is 256 dots high, so the high byte of a scroll down is never seen
;; equal: 128 as 129 in (:most 128): there are 128 sprites, so no line has a 129th

(in-package :sys.segas16)

(defvar *rom-number* 0)   ; the machine's; the old text of a sweep has none

(defun picture-word () (wrap 16 (random-bits)))

(defun picture-byte () "a byte of a cell: often a dot of 0 or 15" (case (random-below 4) (0 0) (1 (logand (random-bits) #x0F)) (2 (logior (logand (random-bits) #xF0) #x0F)) (t (logand (random-bits) #xFF))))

(defun picture-size (k)
  "the bytes of a ROM in state K: none, about the first cells, anything, all or past all"
  (declare (type u32 k))
  (case (logand k 3) (0 (random-below 600)) (1 0) (2 (random-below 262145)) (t (if (< k 4) 262144 #xFFFFFF))))

(defun picture-sprite (s about end)
  "sprite S, most of them near the line ABOUT and the left or right edge; END: the list ends here"
  (declare (type u32 s about end))
  (let* ((at (+ #x440000 (* 16 s)))
         (top (logand (random-of (random-near 224) (random-below 24) (+ about (random-below 8)) (random-below 256)) 255))
         (bottom (logand (random-of (+ top (random-below 40)) (+ top (random-below 40)) (random-near top) (random-below 256)) 255)))
    (declare (type u32 at top bottom))
    (s16-write16 at (if (= s end) #xFFFF (logior top (ash bottom 8))))
    (s16-write16 (+ at 2) (logior (logand (picture-word) #xFE00) (random-of (random-near 189) (+ 180 (random-below 60)) (+ 500 (random-below 12)) (random-near 509) (random-below 512))))
    (s16-write16 (+ at 4) (logior (logand (picture-word) #xFFC0) (random-of 0 1 (random-below 16) (random-below 64))))
    (s16-write16 (+ at 6) (random-of (random-below 256) (random-below 16384) (random-below 32768) (picture-word)))
    (s16-write16 (+ at 8) (picture-word)))
  nil)

(define-picture-states s16-picture
  :size (320 224) :states 8
  :state ((k)
          (s16-power-on)
          (when (= k 0)                    ; both ROMs whole, once: the states after it read the same
            (dotimes (i #x40000) (mem-write 8 (+ +tilerom+ i) (picture-byte)) (mem-write 8 (+ +sprrom+ i) (picture-byte)))
            (setq *rom-number* (wrap 32 (+ *rom-number* 1))))
          (setq *tile-size* (picture-size (+ k 1)) *spr-size* (picture-size k))
          (let ((few (random-below 2)) (about (random-below 216))
                (end (random-of 128 128 (random-below 128))))
            (declare (type u32 few about end))
            (dotimes (i #x2000)
              (s16-write16 (+ #x400000 (* 2 i)) (if (= few 0) (picture-word) (logior (logand (picture-word) #xE000) (random-below 16)))))
            (s16-write16 #x40FF80 (picture-word))
            (s16-write16 #x40FF82 (picture-word))
            (dolist (a '(#x40FF90 #x40FF92 #x40FF98 #x40FF9A))
              (let ((v (random-of (picture-word) (random-near 512) (random-near 256) (random-below 512) 0)))
                (declare (type u32 v))
                (when (= (logand k 3) 2)   ; an odd row, and a column past 256 whose two bytes differ in their low bit
                  (setq v (if (< a #x40FF98) (logior v 1) (logior (logand v #xFFFE) #x100))))
                (s16-write16 a v)))
            (dotimes (i #x800) (s16-write16 (+ #x840000 (* 2 i)) (picture-word)))
            (dotimes (s 128) (picture-sprite s about end))
            (picture-sprite 128 about 999)   ; past the list: no picture reads it
            (when (= (logand k 3) 0)         ; sprite 0 reads over the end of its ROM
              (mem-write 8 (+ +sprrom+ *spr-size*) #x55)
              (setq *rom-number* (wrap 32 (+ *rom-number* 1)))
              (s16-write16 #x440000 (logior about (ash (+ about 16) 8)))
              (s16-write16 #x440002 (+ 189 100))
              (s16-write16 #x440004 4)
              (s16-write16 #x440006 (truncate (max 0 (- *spr-size* 4)) 2))
              (s16-write16 #x440008 0))))
  :line ((y) (s16-line y))
  :pixel ((x y) (s16-pixel x y)))
