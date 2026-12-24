;;;; vdc.lisp - Intel 8244/8245 VDC: its registers, its font and colours; the picture is src/isa/i8244's.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.odyssey2)

(declaim (type (simple-array u8 (256)) *vdc-regs*)
         (type (simple-array u32 (16)) *o2-pal*)
         (type (simple-array u8 (128)) *o2-font*))

(defparameter *vdc-regs* (make-array 256 :element-type 'u8 :initial-element 0))

;; Standard 16-colour Odyssey 2 / Intel 8244 RGB palette (8 dim + 8 bright)
(defparameter *o2-pal*
  (make-array 16 :element-type 'u32
              :initial-contents
              '(#x000000 #x0000AA #x00AA00 #x00AAAA #xAA0000 #xAA00AA #xAA5500 #xAAAAAA
                #x555555 #x5555FF #x55FF55 #x55FFFF #xFF5555 #xFF55FF #xFFFF55 #xFFFFFF)))

;; Compact 16-glyph 8x8 internal character ROM subset (0..9, A..F) for VDC foreground chars
(defparameter *o2-font*
  (make-array 128 :element-type 'u8
              :initial-contents
              '(#x3C #x66 #x6E #x76 #x66 #x66 #x3C #x00  ; 0
                #x18 #x38 #x18 #x18 #x18 #x18 #x7E #x00  ; 1
                #x3C #x66 #x06 #x1C #x30 #x60 #x7E #x00  ; 2
                #x3C #x66 #x06 #x1C #x06 #x66 #x3C #x00  ; 3
                #x0C #x1C #x3C #x6C #x7E #x0C #x0C #x00  ; 4
                #x7E #x60 #x7C #x06 #x06 #x66 #x3C #x00  ; 5
                #x3C #x60 #x7C #x66 #x66 #x66 #x3C #x00  ; 6
                #x7E #x06 #x0C #x18 #x30 #x30 #x30 #x00  ; 7
                #x3C #x66 #x66 #x3C #x66 #x66 #x3C #x00  ; 8
                #x3C #x66 #x66 #x3E #x06 #x0C #x38 #x00  ; 9
                #x18 #x3C #x66 #x7E #x66 #x66 #x66 #x00  ; A
                #x7C #x66 #x66 #x7C #x66 #x66 #x7C #x00  ; B
                #x3C #x66 #x60 #x60 #x60 #x66 #x3C #x00  ; C
                #x78 #x6C #x66 #x66 #x66 #x6C #x78 #x00  ; D
                #x7E #x60 #x60 #x78 #x60 #x60 #x7E #x00  ; E
                #x7E #x60 #x60 #x78 #x60 #x60 #x60 #x00))) ; F

(defun o2-vdc-reset ()
  (dotimes (i 256) (setf (aref *vdc-regs* i) 0))
  (setq *vdc-status* 0)
  nil)

(defun o2-vdc-read (reg)
  (declare (type u8 reg))
  (cond
    ((= reg #xA1) *vdc-status*)
    ((= reg #xA4) (logand *scanline* #xFF))
    ((= reg #xA5) (logand (* *line-cycles* 7) #xFF))
    (t (aref *vdc-regs* reg))))

(defun o2-vdc-write (reg val)
  (declare (type u8 reg val))
  (setf (aref *vdc-regs* reg) val)
  (when (and (>= reg #xA7) (<= reg #xAA))
    (o2-sound-load (aref *vdc-regs* #xA7)
                   (aref *vdc-regs* #xA8)
                   (aref *vdc-regs* #xA9)
                   (aref *vdc-regs* #xAA)))
  nil)

;; the picture of src/isa/i8244/vdc.lisp on this machine's registers and font
(define-layer-rows o2 isa.i8244:i8244
  (font i (aref *o2-font* i))
  (r i (aref *vdc-regs* i))
  (colours i (aref *o2-pal* i)))

(defun o2-vdc-render ()
  "the 160x200 frame, a line after another"
  (dotimes (y +screen-h+)
    (o2-line y))
  nil)
