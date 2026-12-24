;;;; picture.lisp - random states of the first CAVE board's picture (tests/grv/picstates.lisp), written through the bus.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;; given: (< x +screen-w+): a pixel outside the picture is not asked for (CAVE-SIZE)
;; given: (< y +screen-h+): nor is one below it, and CAVE-VIDEO-RENDER makes no line there
;; equal: 0 as 1 in (:backdrop 0): the first map shows at every dot, its (:SHOWS T)

(in-package :sys.cave)

(defun picture-word () (wrap 16 (random-bits)))

(defun picture-byte () "a byte of a cell: often a dot of 0" (case (random-below 4) (0 0) (1 (logand (random-bits) #x0F)) (2 (logand (random-bits) #xF0)) (t (logand (random-bits) #xFF))))

(defun picture-entry (s about)
  "sprite S, most of them near the line ABOUT and the left or right edge"
  (declare (type u32 s about))
  (let ((at (+ #x400000 (* 16 s))))
    (declare (type u32 at))
    (cave-write16 at (picture-word))
    (cave-write16 (+ at 2) (random-of 0 (random-below 16) (+ 512 (random-below 16)) (picture-word) (picture-word)))
    (cave-write16 (+ at 4) (logior (logand (picture-word) #xFE00) (random-of (random-near 320) (random-below 40) (+ 300 (random-below 24)) (random-below 512) (+ 200 (random-below 32)))))
    (cave-write16 (+ at 6) (logior (logand (picture-word) #xFE00) (random-of (random-near 240) (random-below 24) (+ about (random-below 8)) (random-below 512) (random-below 240)))))
  nil)

(define-picture-states cave-picture
  :size (320 240) :states 6
  :state ((k)
          (cave-video-reset)
          ;; the codes are of the first 16 cells in some states, so that the dots of the sprites lie over one another
          (let ((few (random-below 2)) (about (random-below 232)))
            (declare (type u32 few about))
            (dotimes (i #x10000) (mem-write 8 (+ +tchr+ i) (picture-byte)) (mem-write 8 (+ +schr+ i) (picture-byte)))
            (dotimes (i #x3000)
              (cave-write16 (+ #x300000 (* 4 i)) (picture-word))
              (cave-write16 (+ #x300002 (* 4 i)) (if (= few 0) (picture-word) (random-below 16))))
            (dotimes (i #x4000) (cave-write16 (+ #x200000 (* 2 i)) (picture-word)))
            (dotimes (i 6) (cave-write16 (+ #x380000 (* 2 i)) (random-of (picture-word) (random-near 512) (random-below 512) 0)))
            (dotimes (s 256) (picture-entry s about))))
  :line ((y) (cave-line y))
  :pixel ((x y) (cave-pixel x y)))
