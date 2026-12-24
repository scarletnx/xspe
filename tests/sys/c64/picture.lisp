;;;; picture.lisp - random states of the C64's picture (tests/grv/picstates.lisp), written through the bus.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;; given: *vic-pal*: the chip's sixteen colours, no program writes them
;; given: (= mcm 1): where it is asked, bmm is 1 and the arm before it has taken every mcm of 0
;; equal: 8 as 9 in (n 8): the sprites' enable register has 8 bits, so the ninth is skipped
;; equal: 48 as 49 in (if wide 48 24): the dot past a sprite's 24 has no bit of its row
;; equal: 24 as 25 in (if wide 48 24): the dot past a sprite's 24 has no bit of its row
;; equal: 8 as 9 in (:most 8): there are 8 sprites

(in-package :sys.c64)

(defun picture-byte (a v) (declare (type u32 a v)) (c64-write8 a (logand v 255)) nil)
(defun picture-reg (n v) (declare (type u32 n v)) (picture-byte (+ #xD000 n) v) nil)

(defun picture-bank (n)
  "the chip's 16 KiB at N * 16 KiB"
  (declare (type u32 n))
  (picture-byte #xDD02 3)
  (picture-byte #xDD00 (logxor n 3))
  nil)

(defun picture-sprites (near)
  "the sprites: most of them on a few lines about NEAR, some over an edge of the window"
  (declare (type u32 near))
  (let ((msb 0))
    (declare (type u32 msb))
    (dotimes (i 8)
      (let ((x (random-of (random-below 512) (+ 100 (random-below 48)) (random-below 40) (+ 330 (random-below 40)) (+ 128 (random-below 128)))))
        (declare (type u32 x))
        (picture-reg (* i 2) x)
        (when (> x 255) (setq msb (logior msb (ash 1 i))))
        (picture-reg (+ (* i 2) 1) (random-of (random-below 256) (+ near (random-below 16)) (+ 30 (random-below 40))))))
    (picture-reg #x10 msb))
  nil)

(defun picture-memory (bank)
  "the 16 KiB of BANK: cells, a bitmap and shapes in one, with bytes of no dot and of all dots"
  (declare (type u32 bank))
  (dotimes (i 16384)
    (picture-byte (+ (* bank 16384) i) (random-of (random-bits) (random-bits) (random-bits) 0 #xFF)))
  nil)

(defun picture-colour-memory ()
  (dotimes (i 1024) (picture-byte (+ #xD800 i) (random-bits)))
  nil)

(defun picture-control (k)
  "the control registers of state K: the window is on in most, each mode in some"
  (declare (type u32 k))
  (picture-reg #x11 (logior (if (= (logand k 7) 7) 0 #x10) (ash (logand k 1) 5) (logand (random-bits) #xCF)))
  (picture-reg #x16 (logior (ash (logand (ash k -1) 1) 4) (logand (random-bits) #xEF)))
  (picture-reg #x18 (random-bits))
  nil)

(define-picture-states c64-picture
  :size (384 272) :states 12
  :state ((k)
          (c64-power-on 0)
          (let ((bank (random-below 3)))
            (declare (type u32 bank))
            (picture-bank bank)
            (picture-memory bank))
          (picture-colour-memory)
          (picture-sprites (random-below 240))
          (dotimes (i 8) (picture-reg (+ #x27 i) (random-bits)))
          (picture-reg #x15 (if (= (logand k 7) 5) 0 (logior (random-bits) (if (= (logand k 3) 3) #xFF 0))))
          (picture-reg #x17 (random-bits))
          (picture-reg #x1B (random-bits))
          (picture-reg #x1C (random-bits))
          (picture-reg #x1D (random-bits))
          (dotimes (i 7) (picture-reg (+ #x20 i) (random-bits)))
          (picture-control k))
  :line ((y)
         ;; every third state changes on its way
         (when (= (mod (aref *vic-regs* #x20) 3) 0)
           (case (random-below 40)
             (0 (picture-control (random-below 8)))
             (1 (picture-reg (random-of #x21 #x22 #x25 #x15) (random-bits)))
             (2 (picture-sprites y))
             (3 (dotimes (i 40) (picture-byte (+ (cia-vic-bank) (random-below 16384)) (random-bits))))
             (4 (dotimes (i 8) (picture-byte (+ #xD800 (random-below 1024)) (random-bits))))
             (5 (let ((bank (random-below 3))) (declare (type u32 bank)) (picture-bank bank)))
             (t nil)))
         (vic-render-line (+ y 15))
         ;; a line below the picture is no line
         (when (= y 271) (vic-render-line 287) (vic-render-line 14)))
  :pixel ((x y) (screen-pixel x y)))
