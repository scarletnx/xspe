;;;; video.lisp - Williams 6809 304x256 4-bpp bitmap, BBGGGRRR palette, and SC2 DMA blitter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Video RAM layout: 152 columns (X = 0..303, 2 pixels/byte: high nibble = even X,
;;;; low nibble = odd X) x 256 rows (Y = 0..255), addressed column-major at
;;;; (x_byte << 8) | y in 0000h..97FFh.
;;;;
;;;; Palette RAM (C000h..C00Fh): 16 entries in Williams BBGGGRRR 8-bit DAC format.

(in-package :sys.williams)

(declaim (type (simple-array u8 (16)) *pal-raw*)
         (type (simple-array u8 (8)) *blit-reg*))

(defparameter *pal-raw* (make-array 16 :element-type 'u8 :initial-element 0))
(defparameter *blit-reg* (make-array 8 :element-type 'u8 :initial-element 0))

(defun wms-pal-write (idx val)
  "write Williams BBGGGRRR palette entry IDX (0..15)"
  (declare (type u8 idx val))
  (setf (aref *pal-raw* (logand idx #x0F)) val)
  nil)

(defun wms-pal-rgb (idx)
  "the colour of palette entry IDX"
  (declare (type u8 idx))
  (isa.wmsvideo:rgb332 (aref *pal-raw* (logand idx #x0F))))

(defun wms-video-reset ()
  (dotimes (i 16)
    (setf (aref *pal-raw* i) 0))
  (dotimes (i 8)
    (setf (aref *blit-reg* i) 0))
  nil)

(defun wms-blit-read (addr)
  (declare (type u16 addr))
  (cond
    ((< addr #x9000)
     (if (and (= *rom-bank* 1) (< addr *bank-rom-size*))
         (mem-read 8 (+ +bank-rom+ addr))
         (mem-read 8 (+ +ram+ addr))))
    ((< addr #xC000) (mem-read 8 (+ +ram+ addr)))
    ((>= addr #xD000) (mem-read 8 (+ +rom+ (- addr #xD000))))
    (t 0)))

(defun wms-blit-write-byte (dst val ctrl solid)
  (declare (type u16 dst) (type u8 val ctrl solid))
  (when (< dst #xC000)
    (let* ((fg-only (logbitp 3 ctrl))
           (use-solid (logbitp 4 ctrl))
           (no-odd (logbitp 6 ctrl))
           (no-even (logbitp 7 ctrl))
           (src-hi (logand val #xF0))
           (src-lo (logand val #x0F))
           (out-hi (if use-solid (logand solid #xF0) src-hi))
           (out-lo (if use-solid (logand solid #x0F) src-lo))
           (cur (mem-read 8 (+ +ram+ dst)))
           (nhi (if (or no-even (and fg-only (= src-hi 0))) (logand cur #xF0) out-hi))
           (nlo (if (or no-odd  (and fg-only (= src-lo 0))) (logand cur #x0F) out-lo)))
      (declare (type u8 src-hi src-lo out-hi out-lo cur nhi nlo))
      (mem-write 8 (+ +ram+ dst) (logior nhi nlo))))
  nil)

(defun wms-blitter-run (ctrl)
  "execute Williams SC2 DMA blitter transfer triggered by write to CA00h"
  (declare (type u8 ctrl))
  (setf (aref *blit-reg* 0) ctrl)
  (setq *blit-count* (wrap 64 (+ *blit-count* 1)))
  (let* ((solid (aref *blit-reg* 1))
         (src0 (logior (ash (aref *blit-reg* 2) 8) (aref *blit-reg* 3)))
         (dst0 (logior (ash (aref *blit-reg* 4) 8) (aref *blit-reg* 5)))
         (w0 (aref *blit-reg* 6))
         (h0 (aref *blit-reg* 7))
         (w (if (= w0 0) 256 w0))
         (h (if (= h0 0) 256 h0))
         (src-s256 (logbitp 0 ctrl))
         (dst-s256 (logbitp 1 ctrl))
         (shift-p  (logbitp 5 ctrl)))
    (declare (type u8 solid w0 h0) (type u16 src0 dst0) (type u32 w h))
    (dotimes (y h)
      (let ((prev 0))
        (declare (type u8 prev))
        (dotimes (x w)
          (let* ((sa (wrap 16 (if src-s256
                                  (+ src0 (ash x 8) y)
                                  (+ src0 (* y w) x))))
                 (da (wrap 16 (if dst-s256
                                  (+ dst0 (ash x 8) y)
                                  (+ dst0 (* y w) x))))
                 (raw (wms-blit-read sa))
                 (v (if shift-p
                        (logior (ash (logand prev #x0F) 4) (ash raw -4))
                        raw)))
            (declare (type u16 sa da) (type u8 raw v))
            (setq prev raw)
            (wms-blit-write-byte da v ctrl solid))))))
  nil)

;; The picture is made when a frame ends, from video RAM and the palette as they are then (LIB:DEFINE-PICTURE-ROWS).

(define-picture-rows wms-rows
  :isa isa.wmsvideo:screen :step isa.wmsvideo:screen-step :state (isa.wmsvideo:make-screen)
  :size (304 256) :x isa.wmsvideo::x :y isa.wmsvideo::y :colour isa.wmsvideo::rgb
  :program (3 k (isa.wmsvideo:screen-insn k))
  :memories ((isa.wmsvideo::memory 65536 i (mem-read 8 (+ +ram+ i)) :words (* 152 256))
             (isa.wmsvideo::palette 16 i (aref *pal-raw* i))))

(defun wms-latch ()
  "a new picture, by video RAM and the palette as they are now"
  (dotimes (y +screen-h+) (wms-rows-line y))
  nil)
