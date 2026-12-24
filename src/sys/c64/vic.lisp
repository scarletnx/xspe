;;;; vic.lisp - MOS 6569 VIC-II video controller: 16-colour palette, its registers and raster IRQ; the picture is src/isa/vic2's.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; PAL 6569 (312 raster lines x 63 cycles/line):
;;;; - Supports Standard Text, Multicolour Text, Standard Bitmap, Multicolour
;;;;   Bitmap, and 8 hardware sprites (24x21, hires/multicolour, X/Y expand).
;;;; - A 384x272 picture (320x200 active area at raster lines
;;;;   51..250 with 32px left/right and 36px top/bottom border showing $D020).
;;;; - Fires Raster IRQ (IRR bit 0) at cycle 0 when *RASTER-LINE* matches the
;;;;   9-bit raster compare register ($D011 bit 7 : $D012).

(in-package :sys.c64)

;; Standard 16-colour C64 palette (Colodore / Pepto RGB888)
(declaim (type (simple-array u32 (16)) *vic-pal*)
         (type (simple-array u8 (64)) *vic-regs*)
         (type (simple-array u8 (32)) *vic-marks*)
         (type (simple-array u8 (2)) *vic-colour-marks*)
         (type u32 *vic-seen-bank*)
         (type u16 *vic-raster-cmp*)
         (type u8 *vic-irr* *vic-imr*))

(defparameter *vic-pal*
  (make-array 16 :element-type 'u32 :initial-contents
    '(#x000000 #xFFFFFF #x813338 #x75CEC8
      #x8E3C97 #x56AC4D #x2E2C9B #xEDF171
      #x8E5029 #x553800 #xC46C71 #x4A4A4A
      #x7B7B7B #xA9FF9F #x706DEB #xB2B2B2)))

(defparameter *vic-regs* (make-array 64 :element-type 'u8 :initial-element 0))
(defparameter *vic-raster-cmp* 0)
(defparameter *vic-irr* 0)              ; bits 0..3: raster, spr-bg, spr-spr, lightpen
(defparameter *vic-imr* 0)

(defparameter *vic-marks* (make-array 32 :element-type 'u8 :initial-element 1) "1: these 512 bytes were written since a line saw them")
(defparameter *vic-colour-marks* (make-array 2 :element-type 'u8 :initial-element 1) "and these 512 cells of colour memory")
(defparameter *vic-seen-bank* 0 "the chip's 16 KiB as the last line saw it")

(defun vic-mark-all ()
  "all that the chip sees is to be read again"
  (dotimes (i 32) (setf (aref *vic-marks* i) 1))
  (dotimes (i 2) (setf (aref *vic-colour-marks* i) 1))
  nil)

(defun vic-irq-active-p ()
  (if (/= (logand *vic-irr* *vic-imr* #x0F) 0) 1 0))

(defun vic-power-on ()
  (dotimes (i 64) (setf (aref *vic-regs* i) 0))
  (setf (aref *vic-regs* #x11) #x1B     ; DEN=1, RSEL=1 (25 rows), YSCROLL=3
        (aref *vic-regs* #x16) #xC8     ; CSEL=1 (40 cols)
        (aref *vic-regs* #x18) #x14     ; screen $0400, char $1000
        (aref *vic-regs* #x20) 14       ; light blue border
        (aref *vic-regs* #x21) 6)       ; blue background
  (setq *vic-raster-cmp* 0 *vic-irr* 0 *vic-imr* 0
        *raster-line* 0 *line-cycle* 0)
  (vic-mark-all)
  nil)

(defun vic-mem-read8 (addr)
  "read byte as seen by VIC-II within the current 16 KiB bank (Character ROM at $1000/$9000)"
  (declare (type u16 addr))
  (let ((full (logand (+ (cia-vic-bank) (logand addr #x3FFF)) #xFFFF)))
    (declare (type u16 full))
    (if (or (= (logand full #xF000) #x1000) (= (logand full #xF000) #x9000))
        (mem-read 8 (+ +chargen+ (logand full #x0FFF)))
        (mem-read 8 (+ +ram+ full)))))

;; the picture of src/isa/vic2/vic.lisp on this machine's memory, registers and colours
(define-layer-rows vic isa.vic2:vic2
  (vm i (vic-mem-read8 i) :page 512 :marks *vic-marks*)
  (cm i (logand (mem-read 8 (+ +cram+ i)) 15) :page 512 :marks *vic-colour-marks*)
  (r i (aref *vic-regs* i))
  (colours i (aref *vic-pal* i)))

(defun vic-render-line (line)
  "raster LINE into the picture, if it is one of the visible ones (15..286)"
  (declare (type u16 line))
  (when (and (>= line +first-vis-line+) (< line (+ +first-vis-line+ +screen-h+)))
    ;; CIA2 moves the chip's 16 KiB: then all of it is other memory
    (let ((bank (cia-vic-bank)))
      (declare (type u32 bank))
      (when (/= bank *vic-seen-bank*)
        (setq *vic-seen-bank* bank)
        (vic-mark-all)))
    (vic-line (- line +first-vis-line+)))
  nil)

(defun vic-check-raster-irq ()
  (when (= *raster-line* *vic-raster-cmp*)
    (setq *vic-irr* (logior *vic-irr* 1))
    (c64-update-irq))
  nil)

(defun vic-tick ()
  "advance VIC-II by 1 CPU cycle"
  (when (= *line-cycle* 0)
    (vic-check-raster-irq)
    (vic-render-line *raster-line*))
  (setq *line-cycle* (+ *line-cycle* 1))
  (when (>= *line-cycle* +cycles-per-line+)
    (setq *line-cycle* 0 *raster-line* (+ *raster-line* 1))
    (when (>= *raster-line* +lines-per-frame+)
      (setq *raster-line* 0
            *frames* (+ *frames* 1)
            *frame-done* 1)
      (c64-frame)))
  nil)

(defun vic-read (reg)
  (declare (type u8 reg))
  (let ((r (logand reg #x3F)))
    (declare (type u8 r))
    (cond ((= r #x11)
           (logior (logand (aref *vic-regs* #x11) #x7F)
                   (ash (logand (ash *raster-line* -8) 1) 7)))
          ((= r #x12) (logand *raster-line* #xFF))
          ((= r #x16) (logior (aref *vic-regs* #x16) #xC0))
          ((= r #x18) (logior (aref *vic-regs* #x18) #x01))
          ((= r #x19) (logior #x70 (logand *vic-irr* #x0F) (if (= (vic-irq-active-p) 1) #x80 0)))
          ((= r #x1A) (logior #xF0 (logand *vic-imr* #x0F)))
          ((and (>= r #x20) (<= r #x2E)) (logior #xF0 (logand (aref *vic-regs* r) #x0F)))
          ((< r #x2F) (aref *vic-regs* r))
          (t #xFF))))

(defun vic-write (reg v)
  (declare (type u8 reg v))
  (let ((r (logand reg #x3F)))
    (declare (type u8 r))
    (cond ((= r #x11)
           (setf (aref *vic-regs* #x11) v)
           (setq *vic-raster-cmp* (logior (logand *vic-raster-cmp* #xFF) (ash (ldb (byte 1 7) v) 8))))
          ((= r #x12)
           (setf (aref *vic-regs* #x12) v)
           (setq *vic-raster-cmp* (logior (logand *vic-raster-cmp* #x100) v)))
          ((= r #x19)
           (setq *vic-irr* (logandc2 *vic-irr* (logand v #x0F)))
           (c64-update-irq))
          ((= r #x1A)
           (setq *vic-imr* (logand v #x0F))
           (c64-update-irq))
          ((< r #x2F) (setf (aref *vic-regs* r) v))))
  nil)
