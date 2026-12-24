;;;; picture.lisp - random states of the PC-FX's picture (tests/grv/picstates.lisp), written through the ports.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;; equal: 12 as 13 in (bit-field entry 0 12): a cell's bit 11 and above are past the memory's end
;; equal: 4 as 5 in (bit-field entry 12 4): the word has no bit 16
;; equal: 64 as 65 in (n 64): the 65th sprite reads the first one's words, and is behind it
;; equal: 64 as 65 in (:most 64): there are 64 sprites
;; equal: 8 as 9 in (bit-field (vce 4) 8 8): register 4 has 16 bits, so a ninth bit of its upper byte is 0

(in-package :sys.pcfx)

(defun picture-reg (i n v) (declare (type u32 i n v)) (vdc-write16 i 0 n) (vdc-write16 i 4 (logand v #xFFFF)) nil)
(defun picture-word (i v) (declare (type u32 i v)) (vdc-write16 i 4 (logand v #xFFFF)) nil)
(defun picture-at (i at)
  "the address of the next word written; bit 15, which the memory has not, is as often set as not"
  (declare (type u32 i at))
  (picture-reg i 0 (logior at (ash (random-below 2) 15)))
  (vdc-write16 i 0 2)
  nil)
(defun picture-vce (n v) (declare (type u32 n v)) (vce-write16 0 n) (vce-write16 4 (logand v #xFFFF)) nil)
(defun picture-colours (at n) (declare (type u32 at n)) (picture-vce 1 at) (vce-write16 0 2) (dotimes (i n) (vce-write16 4 (logand (random-bits) #xFFFF))) nil)

(defun picture-sprites (i near)
  "the sprites' words at some place in VRAM and copied to chip I's table: most of them on a few lines about NEAR"
  (declare (type u32 i near))
  (let ((at (logand (random-of (random-bits) (+ 32768 (- 0 (random-below 300)))) #x7FFF)))
    (declare (type u32 at))
    (picture-at i at)
    (dotimes (n 64)
      (picture-word i (logior (logand (random-of (random-bits) (+ near 64 (- 0 (random-below 66))) (+ near 40 (random-below 24)) (random-below 64)) #x3FF)
                              (logand (random-bits) #xFC00)))
      (picture-word i (logior (logand (random-of (random-bits) (random-below 40) (+ 270 (random-below 24)) (+ 32 (random-below 256))) #x3FF)
                              (logand (random-bits) #xFC00)))
      (picture-word i (logand (random-bits) #xFFFF))
      (picture-word i (logand (random-bits) #xFFFF)))
    (picture-reg i #x13 (logior at (ash (random-below 2) 15))))
  nil)

(defun picture-field (same)
  "a priority of 3 bits: any, one alike or one apart from SAME, none, or the highest bit alone"
  (declare (type u32 same))
  (random-of (random-below 8) same (logand (- same 1) 7) (logand (- same 1) 7) (logand (+ same 1) 7) 0 4))

(defun picture-priorities ()
  "four priorities, often alike or one apart, so that the order of equal ones and of neighbours is seen; often a field is 0
beside one that is not, so that each field's place and width are seen"
  (let ((same (random-of (random-below 8) (+ 1 (random-below 6)))))
    (declare (type u32 same))
    (picture-vce 8 (logior (picture-field same)
                           (ash (picture-field same) 3)
                           (ash (picture-field same) 6)
                           (ash (picture-field same) 9)
                           (ash (random-below 16) 12))))
  nil)

(define-picture-states pcfx-picture
  :size (256 240) :states 12
  :state ((k)
          (vdc-reset)
          (dotimes (c 2)
            (picture-reg c 5 0)
            (picture-at c 0)
            ;; a word holds two planes: in some all dots are alike, so that there are many dots of 0 and of 15
            (dotimes (i 4096)
              (let ((all (random-below 4)))
                (declare (type u32 all))
                (dotimes (j 8) (picture-word c (case all (0 0) (1 #xFFFF) (t (logand (random-bits) #xFFFF)))))))
            (picture-reg c #x0F (logand (random-bits) #xFF))
            (picture-sprites c (random-below 240))
            (picture-reg c 7 (logxor (logand (random-of (random-bits) (random-below 1024)) #xFFFF) (* (logand k 1) #xFFFF)))
            (picture-reg c 8 (logxor (logand (random-of (random-bits) (random-below 512)) #xFFFF) (* (logand k 1) #xFFFF)))
            (picture-reg c 9 (logxor (logand (random-bits) #xFFFF) (* (logand k 1) #xFFFF)))
            (picture-reg c 5 (logior (if (= (logand (+ k c) 7) 7) 0 #x80) (if (= (logand (+ k c) 7) 6) 0 #x40) (logand (random-bits) #xFF3F))))
          (picture-colours 0 512)
          (picture-vce 0 (logior (if (= (logand k 7) 5) 0 #x1000) (if (= (logand k 7) 4) 0 #x2000) (logand (random-bits) #xCFFF)))
          (picture-vce 4 (logand (random-of (random-bits) (random-bits) 0) #xFFFF))
          (picture-priorities))
  :line ((y)
         ;; every third state changes on its way
         (when (= (mod (aref *vdc-regs* 5) 3) 0)
           (let ((c (random-below 2)))
             (declare (type u32 c))
             (case (random-below 40)
               (0 (picture-reg c 5 (logand (random-bits) #xFFFF)))
               (1 (picture-reg c (random-of 7 8) (logand (random-bits) #xFFFF)))
               (2 (picture-reg c 9 (logand (random-bits) #xFFFF)))
               (3 (picture-colours (random-below 512) 4))
               (4 (picture-priorities))
               (5 (picture-vce (random-of 0 4) (logand (random-bits) #xFFFF)))
               (6 (let ((cr (vdc-reg c 5)))
                    (declare (type u16 cr))
                    (picture-reg c 5 0)
                    (picture-at c (logand (random-bits) #x7FFF))
                    (dotimes (i 40) (picture-word c (logand (random-bits) #xFFFF)))
                    (picture-reg c 5 cr)))
               (7 (let ((cr (vdc-reg c 5)))
                    (declare (type u16 cr))
                    (picture-reg c 5 0)
                    (picture-sprites c y)
                    (picture-reg c 5 cr)))
               (t nil))))
         (vce-scanline y)
         ;; one line below the picture is no line
         (when (= y 239) (vce-scanline 240)))
  :pixel ((x y) (screen-pixel x y)))
