;;;; vdc.lisp - HuC6270 VDC (64 KiB VRAM, 64 sprites' table, DMA, RCR/VBlank IRQs) and HuC6260 VCE (512x9-bit GRB333 palette).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; BY HAND (#4131): a device's registers decoded by a case. Wanted: DEFDEVREG (src/core/devreg.lisp).

(in-package :sys.pce)

;; Forward-declared IRQ helper (defined in bus.lisp)
(declaim (notinline pce-update-irq))

(declaim (type u8 *vdc-ar* *vdc-sr* *vdc-irq-line* *vce-ctrl*)
         (type u16 *vdc-read-buf* *vdc-write-lo* *vce-cta*)
         (type u32 *vdc-dmas*)
         (type (simple-array (unsigned-byte 16) (32)) *vdc-regs*)
         (type (simple-array (unsigned-byte 16) (512)) *vce-pal* *vce-seen*)
         (type (simple-array u8 (64)) *vdc-vram-marks*)
         (type (simple-array u8 (16)) *vce-marks*))

(defparameter *vdc-ar* 0)               ; selected VDC register (0..1Fh)
(defparameter *vdc-sr* 0)               ; VDC status: bit2=RCR, bit3=DS, bit4=DV, bit5=VBlank
(defparameter *vdc-irq-line* 0)         ; 1 when VDC asserts IRQ1
(defparameter *vdc-read-buf* 0)
(defparameter *vdc-write-lo* 0)
(defparameter *vdc-dmas* 0)
(defparameter *vdc-regs* (make-array 32 :element-type '(unsigned-byte 16) :initial-element 0))

(defparameter *vce-ctrl* 0)
(defparameter *vce-cta* 0)
(defparameter *vce-pal* (make-array 512 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *vce-seen* (make-array 512 :element-type '(unsigned-byte 16) :initial-element 0) "the colours as the last line saw them")
(defparameter *vdc-vram-marks* (make-array 64 :element-type 'u8 :initial-element 1) "1: these 512 words were written since a line saw them")
(defparameter *vce-marks* (make-array 16 :element-type 'u8 :initial-element 1) "1: these 32 colours changed since a line saw them")

(defun vdc-reset ()
  (setq *vdc-ar* 0 *vdc-sr* 0 *vdc-irq-line* 0 *vdc-read-buf* 0 *vdc-write-lo* 0 *vdc-dmas* 0
        *vce-ctrl* 0 *vce-cta* 0)
  (dotimes (i 32) (setf (aref *vdc-regs* i) 0))
  (dotimes (i 512) (setf (aref *vce-pal* i) 0 (aref *vce-seen* i) 0))
  (dotimes (i 64) (setf (aref *vdc-vram-marks* i) 1))
  (dotimes (i 16) (setf (aref *vce-marks* i) 1))
  nil)

(defun vram-r16 (waddr)
  (declare (type u32 waddr))
  (mem-read 16 (+ +vram-base+ (* (logand waddr #x7FFF) 2)) :le))

(defun vram-w16 (waddr val)
  (declare (type u32 waddr) (type u16 val))
  (mem-write 16 (+ +vram-base+ (* (logand waddr #x7FFF) 2)) val :le)
  (mark-picture-page *vdc-vram-marks* 512 (logand waddr #x7FFF))
  nil)

(defun satb-r16 (idx)
  (declare (type u32 idx))
  (mem-read 16 (+ +satb-base+ (* (logand idx #xFF) 2)) :le))

(defun satb-w16 (idx val)
  (declare (type u32 idx) (type u16 val))
  (mem-write 16 (+ +satb-base+ (* (logand idx #xFF) 2)) val :le)
  nil)

(defun vdc-inc-step ()
  "VRAM address auto-increment from CR (R05) bits 12..11: 1, 32, 64 or 128."
  (case (ldb (byte 2 11) (aref *vdc-regs* #x05))
    (0 1) (1 32) (2 64) (t 128)))

(defun vdc-raise (sr-bit cr-bit)
  (declare (type u8 sr-bit cr-bit))
  (setq *vdc-sr* (logior *vdc-sr* sr-bit))
  (when (/= (logand (aref *vdc-regs* #x05) cr-bit) 0)
    (setq *vdc-irq-line* 1)
    (pce-update-irq))
  nil)

(defun vdc-run-vram-dma ()
  "Execute synchronous VRAM-to-VRAM DMA (R10 SOUR -> R11 DESR, R12 LENR+1 words)."
  (let* ((dcr (aref *vdc-regs* #x0F))
         (sstep (if (/= (logand dcr 4) 0) -1 1))
         (dstep (if (/= (logand dcr 8) 0) -1 1))
         (src (aref *vdc-regs* #x10))
         (dst (aref *vdc-regs* #x11))
         (cnt (+ (aref *vdc-regs* #x12) 1)))
    (declare (type u16 dcr src dst) (type (signed-byte 32) sstep dstep) (type u32 cnt))
    (dotimes (i cnt)
      (vram-w16 dst (vram-r16 src))
      (setq src (logand (+ src sstep) #x7FFF)
            dst (logand (+ dst dstep) #x7FFF)))
    (setf (aref *vdc-regs* #x10) src
          (aref *vdc-regs* #x11) dst
          (aref *vdc-regs* #x12) 0)
    (setq *vdc-dmas* (+ *vdc-dmas* 1)
          *vdc-sr* (logior *vdc-sr* #x10))
    (when (/= (logand dcr 2) 0)
      (setq *vdc-irq-line* 1)
      (pce-update-irq)))
  nil)

(defun vdc-run-satb-dma ()
  "Copy 256 words (64 sprites) from VRAM[DVSSR] into SATB."
  (let ((src (aref *vdc-regs* #x13))
        (dcr (aref *vdc-regs* #x0F)))
    (declare (type u16 src dcr))
    (dotimes (i 256)
      (satb-w16 i (vram-r16 (+ src i))))
    (setq *vdc-dmas* (+ *vdc-dmas* 1)
          *vdc-sr* (logior *vdc-sr* #x08))
    (when (/= (logand dcr 1) 0)
      (setq *vdc-irq-line* 1)
      (pce-update-irq)))
  nil)

(defun vdc-read8 (port)
  (declare (type u32 port))
  (case (logand port 3)
    (0 (let ((sr *vdc-sr*))
         (declare (type u8 sr))
         ;; Reading VDC status clears pending flags & releases IRQ1
         (setq *vdc-sr* 0 *vdc-irq-line* 0)
         (pce-update-irq)
         sr))
    (2 (if (= *vdc-ar* 2)
           (ldb (byte 8 0) *vdc-read-buf*)
           (ldb (byte 8 0) (aref *vdc-regs* *vdc-ar*))))
    (3 (if (= *vdc-ar* 2)
           (let ((hi (ldb (byte 8 8) *vdc-read-buf*))
                 (marr (logand (+ (aref *vdc-regs* 1) (vdc-inc-step)) #x7FFF)))
             (declare (type u8 hi) (type u16 marr))
             (setf (aref *vdc-regs* 1) marr)
             (setq *vdc-read-buf* (vram-r16 marr))
             hi)
           (ldb (byte 8 8) (aref *vdc-regs* *vdc-ar*))))
    (t 0)))

(defun vdc-write8 (port v)
  (declare (type u32 port) (type u8 v))
  (case (logand port 3)
    (0 (setq *vdc-ar* (logand v #x1F)))
    (2 (if (= *vdc-ar* 2)
           (setq *vdc-write-lo* v)
           (setf (aref *vdc-regs* *vdc-ar*)
                 (logior (logand (aref *vdc-regs* *vdc-ar*) #xFF00) v))))
    (3 (if (= *vdc-ar* 2)
           (let ((mawr (aref *vdc-regs* 0))
                 (word (logior *vdc-write-lo* (ash v 8))))
             (declare (type u16 mawr word))
             (vram-w16 mawr word)
             (setf (aref *vdc-regs* 0) (logand (+ mawr (vdc-inc-step)) #x7FFF)))
           (progn
             (setf (aref *vdc-regs* *vdc-ar*)
                   (logior (logand (aref *vdc-regs* *vdc-ar*) #x00FF) (ash v 8)))
             (cond ((= *vdc-ar* #x01) (setq *vdc-read-buf* (vram-r16 (aref *vdc-regs* 1))))
                   ((= *vdc-ar* #x12) (vdc-run-vram-dma))
                   ((= *vdc-ar* #x13) (vdc-run-satb-dma)))))))
  nil)

;;; ---- HuC6260 VCE (512 x 9-bit GRB333 palette) ----------------------------------------------

(defun grb333-to-rgb888 (c)
  "Convert HuC6260 9-bit GRB333 colour (GGG RRR BBB) to 24-bit #x00RRGGBB."
  (declare (type u16 c))
  (let* ((g3 (ldb (byte 3 6) c))
         (r3 (ldb (byte 3 3) c))
         (b3 (ldb (byte 3 0) c))
         (r (logior (ash r3 5) (ash r3 2) (ash r3 -1)))
         (g (logior (ash g3 5) (ash g3 2) (ash g3 -1)))
         (b (logior (ash b3 5) (ash b3 2) (ash b3 -1))))
    (declare (type u8 g3 r3 b3 r g b))
    (logior (ash r 16) (ash g 8) b)))

(defun vce-read8 (port)
  (declare (type u32 port))
  (case (logand port 7)
    (4 (ldb (byte 8 0) (aref *vce-pal* *vce-cta*)))
    (5 (let ((hi (logior #xFE (ldb (byte 1 8) (aref *vce-pal* *vce-cta*)))))
         (declare (type u8 hi))
         (setq *vce-cta* (logand (+ *vce-cta* 1) #x1FF))
         hi))
    (t #xFF)))

(defun vce-write8 (port v)
  (declare (type u32 port) (type u8 v))
  (case (logand port 7)
    (0 (setq *vce-ctrl* v))
    (2 (setq *vce-cta* (logior (logand *vce-cta* #x100) v)))
    (3 (setq *vce-cta* (logior (logand *vce-cta* #x0FF) (ash (logand v 1) 8))))
    (4 (setf (aref *vce-pal* *vce-cta*) (logior (logand (aref *vce-pal* *vce-cta*) #x100) v)))
    (5 (setf (aref *vce-pal* *vce-cta*) (logior (logand (aref *vce-pal* *vce-cta*) #x0FF) (ash (logand v 1) 8)))
       (setq *vce-cta* (logand (+ *vce-cta* 1) #x1FF))))
  nil)

;;; ---- the picture ----------------------------------------------------------------------------

;; the picture is ISA.HUC6270:VDC (src/isa/huc6270); a line is what the registers and the memories have as it begins
(define-layer-rows vdc isa.huc6270:vdc
  (vram i (vram-r16 i) :page 512 :marks *vdc-vram-marks*)
  (r i (aref *vdc-regs* i))
  (satb i (satb-r16 i))
  (colours i (grb333-to-rgb888 (aref *vce-pal* i)) :page 32 :marks *vce-marks*))

(defun vdc-scanline (y)
  "Line Y (0..239) of the picture begins."
  (declare (type u32 y))
  ;; the colour table's ports keep no marks: what changed since the last line is found here
  (dotimes (i 512)
    (let ((c (aref *vce-pal* i)))
      (declare (type u16 c))
      (unless (= c (aref *vce-seen* i))
        (setf (aref *vce-seen* i) c)
        (mark-picture-page *vce-marks* 32 i))))
  (vdc-line y))
