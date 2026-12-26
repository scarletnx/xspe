;;;; video.lisp - NeXT MegaPixel (1120x832 2-bpp) & NeXTstation Color (12-bit RGB444x) display.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Described from [NEXTHW] and [MAME] (src/mame/next/next.cpp) *(unverified)*:
;;;;   - MegaPixel Display (0B000000h, 256 KiB): 1120x832 2-bpp greyscale
;;;;     (288-byte stride = 1152 pixels; 00=white FFh, 01=light grey AAh,
;;;;      10=dark grey 55h, 11=black 00h; MSB-first within each byte)
;;;;   - NeXTstation Color (0C000000h, 2 MiB): 1120x832 16-bit big-endian
;;;;     RGB444x pixels (bits 15..12 R, 11..8 G, 7..4 B, 3..0 A; 2304-byte
;;;;     stride = 1152 pixels) + Bt463 RAMDAC control at 0201C000h.

(in-package :sys.next)

(declaim (type u32 *bt463-ctrl* *bt463-addr*)
         (type (simple-array u32 (4)) *mono-lut*))

(defparameter *bt463-ctrl* 0)
(defparameter *bt463-addr* 0)
(defparameter *mono-lut*
  (make-array 4 :element-type 'u32 :initial-contents '(#xFFFFFF #xAAAAAA #x555555 #x000000)))

(defun video-reset ()
  (setq *bt463-ctrl* 0 *bt463-addr* 0)
  nil)

(defun video-ctrl-read (off)
  (declare (type u32 off))
  (case (logand off #x0C)
    (#x00 *bt463-ctrl*)
    (#x04 *bt463-addr*)
    (t 0)))

(defun video-ctrl-write (off val)
  (declare (type u32 off val))
  (case (logand off #x0C)
    (#x00 (setq *bt463-ctrl* val)
          (when (logbitp 0 val) (next-irq-clear +irq-video+)))
    (#x04 (setq *bt463-addr* val))
    (t nil))
  nil)

(defun rgb444-to-rgb888 (w)
  "Expand NeXTstation Color 16-bit RGB444x word (RRRRGGGGBBBBxxxx) to #x00RRGGBB."
  (declare (type u16 w))
  (let* ((r4 (ldb (byte 4 12) w))
         (g4 (ldb (byte 4 8) w))
         (b4 (ldb (byte 4 4) w))
         (r8 (logior (ash r4 4) r4))
         (g8 (logior (ash g4 4) g4))
         (b8 (logior (ash b4 4) b4)))
    (declare (type u8 r4 g4 b4 r8 g8 b8))
    (logior (ash r8 16) (ash g8 8) b8)))

(defun video-render-frame ()
  "Scan out MegaPixel 2-bpp mono or NeXTstation Color 12-bit VRAM to +screen-base+."
  (with-machine-model (next)
    (feature-case
      (:color
       (dotimes (y +screen-h+)
         (let ((vrow (+ +color-vram-backing+ (* y 2304)))
               (srow (+ +screen-base+ (* y +screen-w+ 4))))
           (declare (type u32 vrow srow))
           (dotimes (x +screen-w+)
             (let ((w (mem-read 16 (+ vrow (* x 2)) :be)))
               (declare (type u16 w))
               (mem-write 32 (+ srow (* x 4)) (rgb444-to-rgb888 w) :be))))))
      (t
       (dotimes (y +screen-h+)
         (let ((vrow (+ +mono-vram-backing+ (* y 288)))
               (srow (+ +screen-base+ (* y +screen-w+ 4))))
           (declare (type u32 vrow srow))
           (dotimes (bx 280) ; 280 bytes x 4 pixels = 1120 pixels
             (let ((b (mem-read 8 (+ vrow bx)))
                   (dst (+ srow (* bx 16))))
               (declare (type u8 b) (type u32 dst))
               (mem-write 32 dst        (aref *mono-lut* (ldb (byte 2 6) b)) :be)
               (mem-write 32 (+ dst 4)  (aref *mono-lut* (ldb (byte 2 4) b)) :be)
               (mem-write 32 (+ dst 8)  (aref *mono-lut* (ldb (byte 2 2) b)) :be)
               (mem-write 32 (+ dst 12) (aref *mono-lut* (ldb (byte 2 0) b)) :be))))))))
  nil)
