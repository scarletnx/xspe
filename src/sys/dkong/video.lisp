;;;; video.lisp - TKG4 224x256 portrait video: 32x32 2-bpp tilemap, 128 sprites & RGB palette PROM.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.dkong)

(defun dk-pal-init ()
  "initialize default 256-entry RGB palette PROM (standard 2-bit R/G/B/I colour ramp)"
  (dotimes (i 256)
    (let* ((r (if (= i 0) 0 (min 255 (* (+ (logand i 3) 1) 63))))
           (g (if (= i 0) 0 (min 255 (* (+ (logand (ash i -2) 3) 1) 63))))
           (b (if (= i 0) 0 (min 255 (* (+ (logand (ash i -4) 3) 1) 63))))
           (rgb (logior (ash r 16) (ash g 8) b)))
      (declare (type u32 r g b rgb))
      (mem-write 32 (+ +pal-prom+ (* i 4)) rgb)))
  nil)

(defun dk-pal-read (idx)
  (declare (type u8 idx))
  (mem-read 32 (+ +pal-prom+ (* (the u32 idx) 4))))

;; the picture is ISA.DKONGVID:SCREEN (src/isa/dkongvid); it is made at once, on what the memories have when it is asked for
(define-layer-rows dk-vid isa.dkongvid:screen
  (vram i (mem-read 8 (+ +vram+ i)) :page 256)
  (tiles i (mem-read 8 (+ +tile-chr+ i)))
  (shapes i (mem-read 8 (+ +spr-chr+ i)))
  (oam i (mem-read 8 (+ +oam+ i)))
  (bank i *pal-bank*)
  ;; a number that no cell can have, 0, is the black behind all; the screen has 24 bits of the PROM's word
  (colours i (if (= i 0) 0 (logand (dk-pal-read i) #xFFFFFF))))

(defun dk-video-reset ()
  (setq *nmi-en* 0 *flip-screen* 0 *pal-bank* 0)
  nil)

(defun dk-pixel (x y)
  (declare (type u32 x y))
  (if (and (< x +screen-w+) (< y +screen-h+))
      (dk-vid-pixel x y)
      0))
