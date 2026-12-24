;;;; picture.lisp - random states of the Game Boy's picture (tests/grv/picstates.lisp), written through the bus.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;; given: *lcdc* 80: a line is drawn with the LCD on (PPU-DOT, PPU-TICK)
;; given: *win-y-hit* FE: PPU-DOT sets it to 1 and clears it
;; given: *nobj* F0: OAM-SCAN stops at 10
;; given: *objs* C0: OAM-SCAN puts numbers below 40
;; given: *cgb* FF: the Game Boy's model has no colour mode (BOOT: 0 with +GB-COLOR+ 0)
;; given: *opri*: only the Color's mode reads it
;; given: *bg-pal*: nor its palettes
;; given: *obj-pal*: nor its palettes
;; given: (= +gb-color+ 0): the model's constant, 0 here
;; given: (= cgb 1): +GB-COLOR+ 0, never the Color's mode
;; given: (logbitp 7 battr): the map's attributes are the Color's
;; given: (logbitp 6 battr): the same
;; given: (logbitp 5 battr): the same
;; given: (logbitp 3 battr): the same
;; given: (logbitp 3 a): the object's bank is the Color's
;; given: (= *opri* 0): read only when +GB-COLOR+ is 1
;; given: (= oc 0): the same branch
;; given: (/= oc 0): in the Color's branches only (the Game Boy's is met)
;; given: (= bgc 0): the same
;; given: (logbitp 7 oa): the same
;; given: (logbitp 4 oa): the same

(in-package :sys.gb)

(defun picture-reg (a v) (declare (type u32 a v)) (io-write a (logand v 255)) nil)

(defun picture-vram (bank)
  "VRAM's bank BANK: cells with whole rows of one colour among random ones, and two maps"
  (declare (type u32 bank))
  (when (= +gb-color+ 1) (picture-reg #xFF4F bank))
  (dotimes (i 3072)
    (let ((kind (random-below 4)) (v (random-bits)))
      (declare (type u32 kind v))
      (gb-write8 (+ #x8000 (* 2 i)) (logand (case kind (0 0) (1 #xFF) (t v)) 255))
      (gb-write8 (+ #x8001 (* 2 i)) (logand (case kind (0 0) (1 (ash v -8)) (t (ash v -16))) 255))))
  (dotimes (i 2048) (gb-write8 (+ #x9800 i) (logand (random-bits) 255)))
  nil)

(defun picture-sprites (near)
  "a table of objects, most of them on a few lines about NEAR, several at the same X"
  (declare (type u32 near))
  (dotimes (n 40)
    (let ((a (+ #xFE00 (* 4 n))))
      (declare (type u32 a))
      (gb-write8 a (logand (random-of (random-bits) (+ near (random-below 16)) (+ near (random-below 4)) (+ near (random-below 40))) 255))
      (gb-write8 (+ a 1) (logand (random-of (random-bits) (random-below 24) (+ 150 (random-below 24)) (+ 40 (random-below 6))) 255))
      (gb-write8 (+ a 2) (logand (random-bits) 255))
      (gb-write8 (+ a 3) (logand (random-bits) 255))))
  nil)

(defun picture-palettes ()
  "the registers of the shades, and on the Color its two memories of colours"
  (picture-reg #xFF47 (random-bits))
  (picture-reg #xFF48 (random-bits))
  (picture-reg #xFF49 (random-bits))
  (when (= +gb-color+ 1)
    (picture-reg #xFF68 #x80)
    (dotimes (i 64) (picture-reg #xFF69 (random-bits)))
    (picture-reg #xFF6A #x80)
    (dotimes (i 64) (picture-reg #xFF6B (random-bits))))
  nil)

(defun picture-scroll ()
  (picture-reg #xFF42 (random-bits))
  (picture-reg #xFF43 (random-bits))
  (picture-reg #xFF4A (random-of (random-below 144) (random-below 8) (random-near 143) (random-bits)))
  (picture-reg #xFF4B (random-of (random-below 8) (random-near 7) (random-near 166) (random-bits)))
  nil)

(defvar *picture-changes* 0)

(define-picture-states gb-picture
  :size (160 144) :states 24
  :state ((k)
          (setq *cgb* (if (and (= +gb-color+ 1) (/= (logand k 3) 3)) 1 0) *dma-active* 0 *ppu-mode* 0 *lcdc* 0 *win-line* 0 *win-y-hit* 0
                *picture-changes* (logand k 1))
          (when (= +gb-color+ 1)
            (color-power-on)
            (picture-reg #xFF4F 0))
          (picture-vram 0)
          (when (= +gb-color+ 1) (picture-vram 1) (picture-reg #xFF4F 0))
          (picture-sprites (random-below 160))
          (picture-palettes)
          (picture-scroll)
          (when (= +gb-color+ 1) (picture-reg #xFF6C (random-bits)))
          (picture-reg #xFF40 (logior #x80 (random-bits))))
  :line ((y)
         (setq *ly* y)
         (when (= *wy* y) (setq *win-y-hit* 1))
         (when (and (= *picture-changes* 0) (lcd-on-p))
           (case (random-below 24)
             (0 (picture-reg #xFF40 (logior #x80 (random-bits))))
             (1 (picture-scroll))
             (2 (picture-palettes))
             (3 (picture-sprites (+ y 16)))
             (4 (when (= +gb-color+ 1) (picture-reg #xFF6C (random-bits))))
             (5 (dotimes (i 40) (gb-write8 (+ #x8000 (random-below #x2000)) (logand (random-bits) 255))))
             (6 (when (= (random-below 40) 0) (picture-reg #xFF40 (logand (random-bits) #x7F))))
             (t nil)))
         (when (lcd-on-p)
           (setq *dma-active* (if (= (random-below 30) 0) 1 0))
           (oam-scan)
           (when (= (random-below 12) 0) (picture-reg #xFF40 (logxor *lcdc* 4)))
           (line-picture)))
  :pixel ((x y) (screen-pixel x y))
  :also (*win-line*))
