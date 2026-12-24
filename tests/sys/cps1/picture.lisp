;;;; picture.lisp - random states of the CPS-1 picture (tests/grv/picstates.lisp), written through the bus.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;; given: (< x +screen-w+): a pixel outside the picture is not asked for (CPS-SIZE)
;; given: (< y +screen-h+): nor is one below it, and CPS-RENDER-FRAME makes no line there

(in-package :sys.cps1)

(defvar *rom-number* 0)   ; the machine's; the old text of a sweep has none

(defun picture-word () (wrap 16 (random-bits)))

(defun picture-byte () "a byte of a cell: often a dot of 0 or 15" (case (random-below 4) (0 0) (1 (logior (logand (random-bits) #xF0) #x0F)) (2 (logior (logand (random-bits) #x0F) #xF0)) (t (logand (random-bits) #xFF))))

(defun picture-code () "a cell's number: often one of the first, whose dots are in the ROM" (random-of (random-below 64) (random-below 4096) (picture-word)))

(defun picture-base () "a base register, sometimes past the end of the graphics RAM" (random-of (random-below #x300) (random-below #x400) (random-near #x300)))

(defun picture-size (k)
  "the bytes of the ROM in state K: some, none, anything, all"
  (declare (type u32 k))
  (case (logand k 3) (0 (random-below 6000)) (1 0) (2 (random-below (+ +gfxrom-max+ 1))) (t +gfxrom-max+)))

(defun picture-entry (s base about end)
  "sprite S of the table at byte BASE, most of them near the line ABOUT and an edge; END: the list ends here"
  (declare (type u32 s base about end))
  (let ((at (+ base (* 8 s))))
    (declare (type u32 at))
    (dotimes (i 4)
      (let ((v (case i
                 (0 (logior (logand (picture-word) #xFC00) (random-of (random-near 384) (random-below 400) (+ 1000 (random-below 24)) (random-below 1024))))
                 (1 (logior (logand (picture-word) #xFC00) (random-of (random-near 224) (+ about (random-below 8)) (+ 960 (random-below 64)) (random-below 1024))))
                 (2 (picture-code))
                 (t (if (= s end)
                        (logior #xFF00 (logand (picture-word) #xFF))
                        (logand (picture-word) (random-of #x11FF #x33FF #xFFFF)))))))
        (declare (type u32 v))
        (cps-write16 (+ #x900000 (mod (+ at (* 2 i)) #x30000)) v))))
  nil)

(define-picture-states cps1-picture
  :size (384 224) :states 6
  :state ((k)
          (cps1-power-on)
          (when (= k 0)   ; the whole ROM, once: the states after it read the same
            (dotimes (i +gfxrom-max+) (mem-write 8 (+ +gfxrom+ i) (picture-byte)))
            (setq *rom-number* (wrap 32 (+ *rom-number* 1))))
          (setq *gfx-size* (picture-size k))
          (let ((about (random-below 200)) (end (random-of 256 256 (random-below 256))))
            (declare (type u32 about end))
            (dotimes (i #xC000)   ; the graphics RAM: a cell's or a sprite's number at every other word
              (let ((o (* 4 i)))
                (declare (type u32 o))
                (cps-write16 (+ #x900000 o) (picture-code))
                (cps-write16 (+ #x900000 o 2) (if (= (random-below 2) 0) (picture-word) (logand (picture-word) #x7F)))))
            (dolist (r '(0 1 2 3 5)) (cps-write16 (+ #x800100 (* 2 r)) (logior (logand (picture-word) #xFC00) (picture-base))))
            (dolist (r '(6 7 8 9 10 11)) (cps-write16 (+ #x800100 (* 2 r)) (random-of (picture-word) (random-near 512) (random-below 2048) 0)))
            (cps-write16 (+ #x800140 (* 2 #x13)) (random-of #x1E #x1E #x1E (logand (picture-word) #x1E)))
            (let ((base (ash (logand (aref *cps-a* 0) 1023) 8)))
              (declare (type u32 base))
              (dotimes (s 256) (picture-entry s (mod base #x30000) about end)))))
  :line ((y) (cps-line y))
  :pixel ((x y) (cps-pixel x y)))
