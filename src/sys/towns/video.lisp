;;;; video.lisp - FM Towns CRTC, two-layer VRAM, 256-colour palette and 16x16 sprites: the memories, and the picture's side.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; FM Towns graphics hardware:
;;;; - 512 KiB Graphics VRAM (*vram*): Layer 0 at 00000h..3FFFFh, Layer 1 at 40000h..7FFFFh.
;;;; - 128 KiB Sprite RAM (*sram*): up to 1024 8-byte sprite attribute records (0000h..1FFFh)
;;;;   followed by 16x16 sprite patterns and 16-entry GRB555 colour tables.
;;;; - 15-bit high-colour pixel format is GRB555 (bit 15 transparent/priority, 14..10 G, 9..5 R, 4..0 B).
;;;; - 8-bit 256-colour and 4-bit 16-colour modes index the 256-entry RGB palette (ports FD90h..FD96h).

(in-package :sys.towns)

(defconstant +screen-w+      320)
(defconstant +screen-h+      240)
(defconstant +screen-pixels+ (* 320 240))

(declaim (type (simple-array u8 (#x80000)) *vram*)
         (type (simple-array u8 (#x20000)) *sram*)
         (type (simple-array u16 (32)) *crtc*)
         (type (simple-array u8 (4)) *vout*)
         (type (simple-array u8 (8)) *spr-reg*)
         (type (simple-array u8 (256)) *pal-r* *pal-g* *pal-b*)
         (type u32 *fb-w* *fb-h*)
         (type u8 *crtc-idx* *vout-idx* *spr-idx* *pal-idx* *video-mode* *vram-bank*))

(defparameter *vram* (make-array #x80000 :element-type 'u8 :initial-element 0))
(defparameter *sram* (make-array #x20000 :element-type 'u8 :initial-element 0))
(defparameter *crtc* (make-array 32 :element-type 'u16 :initial-element 0))
(defparameter *vout* (make-array 4 :element-type 'u8 :initial-element 0))
(defparameter *spr-reg* (make-array 8 :element-type 'u8 :initial-element 0))
(defparameter *pal-r* (make-array 256 :element-type 'u8 :initial-element 0))
(defparameter *pal-g* (make-array 256 :element-type 'u8 :initial-element 0))
(defparameter *pal-b* (make-array 256 :element-type 'u8 :initial-element 0))

(defparameter *fb-w* +screen-w+)
(defparameter *fb-h* +screen-h+)
(defparameter *crtc-idx* 0)
(defparameter *vout-idx* 0)
(defparameter *spr-idx* 0)
(defparameter *pal-idx* 0)
(defparameter *video-mode* #x03)             ; default: Layer 0 = 15-bit GRB555, Layer 1 = off
(defparameter *vram-bank* 0)

(defun grb555-to-rgb (p)
  "the colour of 15 bits, green, red, blue (bits 14..10, 9..5, 4..0), as #xRRGGBB"
  (declare (type u32 p))
  (let* ((g5 (ldb (byte 5 10) p))
         (r5 (ldb (byte 5 5) p))
         (b5 (ldb (byte 5 0) p))
         (r (logior (ash r5 3) (ash r5 -2)))
         (g (logior (ash g5 3) (ash g5 -2)))
         (b (logior (ash b5 3) (ash b5 -2))))
    (declare (type u32 g5 r5 b5 r g b))
    (logior (ash r 16) (ash g 8) b)))

(defun pal-to-rgb (i)
  (declare (type u32 i))
  (logior (ash (aref *pal-r* i) 16)
          (ash (aref *pal-g* i) 8)
          (aref *pal-b* i)))

(defun video-reset ()
  (dotimes (i +vram-size+) (setf (aref *vram* i) 0))
  (dotimes (i +sram-size+) (setf (aref *sram* i) 0))
  (dotimes (i 32) (setf (aref *crtc* i) 0))
  (dotimes (i 4) (setf (aref *vout* i) 0))
  (dotimes (i 8) (setf (aref *spr-reg* i) 0))
  ;; Default VGA/Towns basic 16-colour ramp + greyscale palette
  (dotimes (i 256)
    (setf (aref *pal-r* i) i
          (aref *pal-g* i) i
          (aref *pal-b* i) i))
  (setf (aref *vout* 0) #x01)                ; Layer 0 enabled by default
  (setq *fb-w* +screen-w+ *fb-h* +screen-h+
        *crtc-idx* 0 *vout-idx* 0 *spr-idx* 0 *pal-idx* 0
        *video-mode* #x03 *vram-bank* 0)
  nil)

;; the picture is ISA.TOWNSVID:SCREEN (src/isa/townsvid); it is made at once, on what the memories have when it is asked for
(define-layer-rows towns-vid isa.townsvid:screen
  (vram i (aref *vram* i) :page 256)
  (sram i (aref *sram* i) :page 256)
  (vout i (aref *vout* i))
  (mode i *video-mode*)
  (spr i (aref *spr-reg* i))
  ;; to 255 the palette's, from 256 on the 15 bits of a dot
  (colours i (if (< i 256) (pal-to-rgb i) (grb555-to-rgb (logand (- i 256) 32767)))))

(defun towns-draw ()
  "the picture of what the memories have now"
  (dotimes (y +screen-h+) (towns-vid-line y))
  nil)

(defun towns-pixel (x y)
  (declare (type u32 x y))
  (if (and (< x +screen-w+) (< y +screen-h+))
      (towns-vid-pixel x y)
      0))
