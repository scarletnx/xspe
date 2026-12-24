;;;; picture.lisp - random states of the Toaplan 1 board's picture (tests/grv/picstates.lisp), written through the bus.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;; given: (< x +screen-w+): a pixel outside the picture is not asked for (TP1-SIZE)
;; given: (< y +screen-h+): nor is one below it, and TP1-VIDEO-RENDER makes no line there
;; equal: 0 as 1 in (:backdrop 0): the first map shows at every dot, its (:SHOWS T)
;; equal: 0 as 1 in (defmacro deftileboard: the default of :SPRITE-BASE, which this board gives itself
;; equal: 320 as 321 in (:size 320: a dot past the width is not asked for
;; equal: 8 as 9 in (:memory tmap: a byte is all that the machine gives
;; equal: 16 as 17 in (:chip r: a register more, that no dot reads
;; equal: 1 as 2 in (:chip obj: more or wider sprite RAM than any sprite reads
;; equal: 8 as 9 in (:chip obj: more or wider sprite RAM than any sprite reads
;; equal: 16 as 17 in (:cells sprite: a sprite is 16 dots wide and high, no dot reads the 17th
;; equal: >= as > in (:skip: a sprite that starts at the edge past the picture has no dot on it
;; equal: 320 as 321 in (:skip: a sprite that starts at the edge past the picture has no dot on it
;; equal: 240 as 241 in :lines 240 :colours 16384: another board's number, no pixel of this one is made of it
;; equal: 16384 as 16385 in :lines 240 :colours 16384: another board's number, no pixel of this one is made of it
;; equal: 16 as 17 in :lines 240 :colours 16384: another board's number, no pixel of this one is made of it
;; equal: 0 as 1 in :lines 240 :colours 16384: another board's number, no pixel of this one is made of it
;; equal: 1 as 2 in :lines 240 :colours 16384: another board's number, no pixel of this one is made of it
;; equal: 2 as 3 in :lines 240 :colours 16384: another board's number, no pixel of this one is made of it
;; equal: 3 as 2 in :lines 240 :colours 16384: another board's number, no pixel of this one is made of it
;; equal: 3 as 4 in :lines 240 :colours 16384: another board's number, no pixel of this one is made of it
;; equal: 4 as 5 in :lines 240 :colours 16384: another board's number, no pixel of this one is made of it
;; equal: 5 as 6 in :lines 240 :colours 16384: another board's number, no pixel of this one is made of it
;; equal: #x3FF as 1022 in :lines 240 :colours 16384: another board's number, no pixel of this one is made of it
;; equal: 256 as 257 in :entries 256 :stride 16: another board's number, no pixel of this one is made of it
;; equal: 16 as 17 in :entries 256 :stride 16: another board's number, no pixel of this one is made of it
;; equal: 2 as 3 in :entries 256 :stride 16: another board's number, no pixel of this one is made of it
;; equal: 0 as 1 in :entries 256 :stride 16: another board's number, no pixel of this one is made of it
;; equal: 224 as 225 in :lines 224: another board's number, no pixel of this one is made of it
;; equal: 4096 as 4097 in :lines 224: another board's number, no pixel of this one is made of it
;; equal: 8 as 9 in :lines 224: another board's number, no pixel of this one is made of it
;; equal: 0 as 1 in :lines 224: another board's number, no pixel of this one is made of it
;; equal: 2 as 3 in :lines 224: another board's number, no pixel of this one is made of it
;; equal: 1 as 2 in :lines 224: another board's number, no pixel of this one is made of it
;; equal: 3 as 2 in :lines 224: another board's number, no pixel of this one is made of it
;; equal: 3 as 4 in :lines 224: another board's number, no pixel of this one is made of it
;; equal: #xFF as 254 in :lines 224: another board's number, no pixel of this one is made of it
;; equal: 256 as 257 in :entries 256 :stride 8: another board's number, no pixel of this one is made of it
;; equal: 8 as 9 in :entries 256 :stride 8: another board's number, no pixel of this one is made of it
;; equal: 0 as 1 in :entries 256 :stride 8: another board's number, no pixel of this one is made of it
;; equal: 2 as 3 in :entries 256 :stride 8: another board's number, no pixel of this one is made of it
;; equal: 240 as 241 in :lines 240 :colours 1024: the picture has no such line, so none is asked for
;; equal: 1024 as 1025 in :lines 240 :colours 1024: no colour number reaches it
;; equal: 16 as 17 in :lines 240 :colours 1024: a register more, that no dot reads

(in-package :sys.toaplan1)

(defvar *rom-number* 0)   ; the machine's; the old text of a sweep has none

(defun picture-word () (wrap 16 (random-bits)))

(defun picture-byte () "a byte of a cell: often a dot of 0" (case (random-below 4) (0 0) (1 (logand (random-bits) #x0F)) (2 (logand (random-bits) #xF0)) (t (logand (random-bits) #xFF))))

(defun picture-entry (s about)
  "sprite S, most of them near the line ABOUT and the left or right edge"
  (declare (type u32 s about))
  (let ((at (+ #x140000 (* 8 s))))
    (declare (type u32 at))
    (tp1-write16 (+ at 2) (picture-word))
    (tp1-write16 (+ at 0) (random-of 0 (random-below 16) (+ 512 (random-below 16)) (picture-word) (picture-word)))
    (tp1-write16 (+ at 4) (logior (logand (picture-word) #xFE00) (random-of (random-near 320) (random-below 40) (+ 300 (random-below 24)) (random-below 512) (+ 200 (random-below 32)))))
    (tp1-write16 (+ at 6) (logior (logand (picture-word) #xFE00) (random-of (random-near 240) (random-below 24) (+ about (random-below 8)) (random-below 512) (random-below 240)))))
  nil)

(define-picture-states tp1-picture
  :size (320 240) :states 6
  :state ((k)
          (tp1-video-reset)
          ;; the codes are of the first 16 cells in some states, so that the dots of the sprites lie over one another
          (let ((few (random-below 2)) (about (random-below 232)))
            (declare (type u32 few about))
            (dotimes (i #x10000) (mem-write 8 (+ +tchr+ i) (picture-byte)) (mem-write 8 (+ +schr+ i) (picture-byte)))
            (setq *rom-number* (wrap 32 (+ *rom-number* 1)))
            (dotimes (i #x4000)
              (tp1-write16 (+ #x100000 (* 4 i)) (picture-word))
              (tp1-write16 (+ #x100002 (* 4 i)) (if (= few 0) (picture-word) (random-below 16))))
            (dotimes (i #x400) (tp1-write16 (+ #xC0000 (* 2 i)) (picture-word)))
            (dotimes (i 8) (tp1-write16 (+ #x180000 (* 2 i)) (random-of (picture-word) (random-near 512) (random-below 512) 0)))
            (dotimes (s 128) (picture-entry s about))
            (picture-entry 128 about)))   ; past the list: no picture reads it
  :line ((y) (tp1-line y))
  :pixel ((x y) (tp1-pixel x y)))
