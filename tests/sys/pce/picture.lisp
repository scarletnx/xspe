;;;; picture.lisp - random states of the PC Engine's picture (tests/grv/picstates.lisp), written through the ports.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

;; given: *vce-pal* FE00: a write keeps nine bits (VCE-WRITE8)
;; equal: 0 as 1 in 256 0): the sprites are said first, so of equal ranks they are in front of the map
;; equal: 1 as 2 in (huc6270-map map: a rank is an order, and behind the sprites is all that the map has to be
;; equal: 12 as 13 in (bit-field entry 0 12): a cell's bit 11 and above are past the memory's end
;; equal: 4 as 5 in (bit-field entry 12 4): the word has no bit 16
;; equal: 64 as 65 in (n 64): the 65th sprite reads the first one's words, and is behind it
;; equal: 64 as 65 in (:most 64): there are 64 sprites

(in-package :sys.pce)

(defun picture-reg (n v) (declare (type u32 n v)) (vdc-write8 0 n) (vdc-write8 2 (logand v 255)) (vdc-write8 3 (logand (ash v -8) 255)) nil)
(defun picture-word (v) (declare (type u32 v)) (vdc-write8 2 (logand v 255)) (vdc-write8 3 (logand (ash v -8) 255)) nil)
(defun picture-at (at) (declare (type u32 at)) (picture-reg 0 at) (vdc-write8 0 2) nil)
(defun picture-colour (c) (declare (type u32 c)) (vce-write8 4 (logand c 255)) (vce-write8 5 (logand (ash c -8) 1)) nil)
(defun picture-cta (i) (declare (type u32 i)) (vce-write8 2 (logand i 255)) (vce-write8 3 (logand (ash i -8) 1)) nil)

(defun picture-sprites (near)
  "the sprites' words at some place in VRAM and copied to the table: most of them on a few lines about NEAR"
  (declare (type u32 near))
  (let ((at (logand (random-of (random-bits) (+ 32768 (- 0 (random-below 300)))) #x7FFF)))
    (declare (type u32 at))
    (picture-at at)
    (dotimes (n 64)
      (picture-word (logior (logand (random-of (random-bits) (+ near 64 (- 0 (random-below 66))) (+ near 40 (random-below 24)) (random-below 64)) #x3FF)
                            (logand (random-bits) #xFC00)))
      (picture-word (logior (logand (random-of (random-bits) (random-below 40) (+ 270 (random-below 24)) (+ 32 (random-below 256))) #x3FF)
                            (logand (random-bits) #xFC00)))
      (picture-word (logand (random-bits) #xFFFF))
      (picture-word (logand (random-bits) #xFFFF)))
    (picture-reg #x13 at))
  nil)

(define-picture-states pce-picture
  :size (256 240) :states 12
  :state ((k)
          (vdc-reset)
          (picture-reg 5 0)
          (picture-at 0)
          ;; a word holds two planes: in some all dots are alike, so that there are many dots of 0 and of 15
          (dotimes (i 4096)
            (let ((all (random-below 4)))
              (declare (type u32 all))
              (dotimes (j 8) (picture-word (case all (0 0) (1 #xFFFF) (t (logand (random-bits) #xFFFF)))))))
          (picture-cta 0)
          (dotimes (i 512) (picture-colour (logand (random-bits) #x1FF)))
          (picture-sprites (random-below 240))
          (picture-reg 7 (logand (random-of (random-bits) (random-below 1024)) #xFFFF))
          (picture-reg 8 (logand (random-of (random-bits) (random-below 512)) #xFFFF))
          (picture-reg 9 (logand (random-bits) #xFFFF))
          (picture-reg 5 (logior (if (= (logand k 7) 7) 0 #x80) (if (= (logand k 7) 6) 0 #x40) (logand (random-bits) #xFF3F))))
  :line ((y)
         ;; every third state changes on its way
         (when (= (mod (aref *vdc-regs* 5) 3) 0)
           (case (random-below 32)
             (0 (picture-reg 5 (logand (random-bits) #xFFFF)))
             (1 (picture-reg (random-of 7 8) (logand (random-bits) #xFFFF)))
             (2 (picture-reg 9 (logand (random-bits) #xFFFF)))
             (3 (picture-cta (random-below 512)) (dotimes (i 4) (picture-colour (logand (random-bits) #x1FF))))
             (4 (let ((cr (aref *vdc-regs* 5)))
                  (declare (type u16 cr))
                  (picture-reg 5 0)
                  (picture-at (logand (random-bits) #x7FFF))
                  (dotimes (i 40) (picture-word (logand (random-bits) #xFFFF)))
                  (picture-reg 5 cr)))
             (5 (let ((cr (aref *vdc-regs* 5)))
                  (declare (type u16 cr))
                  (picture-reg 5 0)
                  (picture-sprites y)
                  (picture-reg 5 cr)))
             (t nil)))
         (vdc-scanline y)
         ;; one line below the picture is no line
         (when (= y 239) (vdc-scanline 240)))
  :pixel ((x y) (screen-pixel x y)))
