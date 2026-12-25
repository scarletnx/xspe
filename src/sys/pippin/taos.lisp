;;;; taos.lisp - Apple Bandai Pippin TAOS ASIC: video, flicker filter, IRQ, DMA & memory controller.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Described from [MAME] (src/mame/apple/pippin.cpp) *(unverified)*:
;;;;   - Video controller: 640x480 and 512x384, 8-bit CLUT (256 RGB888) and
;;;;     16-bit RGB555 (xRRRRRGGGGGBBBBB), NTSC (60 Hz) / PAL (50 Hz) timing,
;;;;     3-tap vertical flicker filter (prev + 2*cur + next) / 4 for TV out
;;;;   - 32-bit IRQ controller (VBlank, SCSI/CD-ROM, Audio DMA, SCC, P-ADB, Timer)
;;;;   - 6-channel DBDMA-style DMA engine (CD-ROM, Audio Out/In, SCC-A/B, Exp)
;;;;   - TAOS memory controller configuration & board ID registers

(in-package :sys.pippin)

;; TAOS IRQ bit positions *(unverified)* [MAME]
(defconstant +irq-vblank+ 0)
(defconstant +irq-scsi+   1)
(defconstant +irq-audio+  2)
(defconstant +irq-scc+    3)
(defconstant +irq-adb+    4)
(defconstant +irq-timer+  5)

;; TAOS Video control bits *(unverified)*
;;   bit 0: enable video output
;;   bit 1: 16-bit RGB555 (0 = 8-bit CLUT)
;;   bit 2: 512x384 mode (0 = 640x480)
;;   bit 3: PAL timing (0 = NTSC)
;;   bit 4: vertical flicker filter enable
(declaim (type u32 *taos-irq-stat* *taos-irq-mask* *taos-mem-cfg* *taos-vid-ctrl*
               *taos-vid-base* *taos-vid-stride* *taos-vid-w* *taos-vid-h*
               *taos-clut-idx* *taos-clut-comp* *taos-clut-r* *taos-clut-g*)
         (type u64 *taos-dma-xfers*)
         (type u8 *taos-flicker-on*)
         (type (simple-array u32 (256)) *taos-clut*)
         ;; 6 DMA channels: base, count, ctrl, status
         (type (simple-array u32 (6)) *taos-dma-base* *taos-dma-cnt*
               *taos-dma-ctrl* *taos-dma-stat*)
         ;; Flicker-filter 3-line ring buffer (640 pixels x 3 rows)
         (type (simple-array u32 (640)) *ff-prev* *ff-cur* *ff-next*))

(defparameter *taos-irq-stat* 0)
(defparameter *taos-irq-mask* 0)
(defparameter *taos-mem-cfg* #x00060004) ; 6 MiB RAM, 4 MiB ROM
(defparameter *taos-vid-ctrl* #x00000011) ; enabled, 8-bit CLUT, 640x480, NTSC, flicker filter on
(defparameter *taos-vid-base* +sys-ram-size+) ; 00500000h (1 MiB video RAM)
(defparameter *taos-vid-stride* 640)
(defparameter *taos-vid-w* 640)
(defparameter *taos-vid-h* 480)
(defparameter *taos-clut-idx* 0)
(defparameter *taos-clut-comp* 0)
(defparameter *taos-clut-r* 0)
(defparameter *taos-clut-g* 0)
(defparameter *taos-dma-xfers* 0)
(defparameter *taos-flicker-on* 1)
(defparameter *taos-clut* (make-array 256 :element-type 'u32 :initial-element 0))
(defparameter *taos-dma-base* (make-array 6 :element-type 'u32 :initial-element 0))
(defparameter *taos-dma-cnt* (make-array 6 :element-type 'u32 :initial-element 0))
(defparameter *taos-dma-ctrl* (make-array 6 :element-type 'u32 :initial-element 0))
(defparameter *taos-dma-stat* (make-array 6 :element-type 'u32 :initial-element 0))
(defparameter *ff-prev* (make-array 640 :element-type 'u32 :initial-element 0))
(defparameter *ff-cur* (make-array 640 :element-type 'u32 :initial-element 0))
(defparameter *ff-next* (make-array 640 :element-type 'u32 :initial-element 0))

(defun taos-reset ()
  (setq *taos-irq-stat* 0 *taos-irq-mask* 0 *taos-mem-cfg* #x00060004
        *taos-vid-ctrl* #x00000011 *taos-vid-base* +sys-ram-size+
        *taos-vid-stride* 640 *taos-vid-w* 640 *taos-vid-h* 480
        *taos-clut-idx* 0 *taos-clut-comp* 0 *taos-clut-r* 0 *taos-clut-g* 0
        *taos-dma-xfers* 0)
  ;; Initialize default grayscale ramp CLUT
  (dotimes (i 256)
    (setf (aref *taos-clut* i) (logior (ash i 16) (ash i 8) i)))
  (dotimes (i 6)
    (setf (aref *taos-dma-base* i) 0 (aref *taos-dma-cnt* i) 0
          (aref *taos-dma-ctrl* i) 0 (aref *taos-dma-stat* i) 0))
  nil)

;;; ---- TAOS Interrupt Controller ---------------------------------------------

(defun taos-irq-raise (bit)
  (declare (type u8 bit))
  (setq *taos-irq-stat* (logior *taos-irq-stat* (ash 1 bit)))
  nil)

(defun taos-irq-clear (bit)
  (declare (type u8 bit))
  (setq *taos-irq-stat* (logandc2 *taos-irq-stat* (ash 1 bit)))
  nil)

(defun taos-irq-pending-p ()
  (if (/= (logand *taos-irq-stat* *taos-irq-mask*) 0) 1 0))

;;; ---- TAOS 6-Channel DMA Engine ---------------------------------------------

(defun taos-dma-step (ch)
  "Advance TAOS DMA channel CH (0..5) completion state and raise channel IRQ."
  (declare (type u8 ch))
  (let ((ctrl (aref *taos-dma-ctrl* ch))
        (cnt (aref *taos-dma-cnt* ch)))
    (declare (type u32 ctrl cnt))
    (when (and (logbitp 0 ctrl) (> cnt 0))
      (setf (aref *taos-dma-cnt* ch) 0
            (aref *taos-dma-ctrl* ch) (logandc2 ctrl 1)
            (aref *taos-dma-stat* ch) (logior (aref *taos-dma-stat* ch) #x8000))
      (setq *taos-dma-xfers* (wrap 64 (+ *taos-dma-xfers* 1)))
      (case ch
        (0 (taos-irq-raise +irq-scsi+))
        (1 (taos-irq-raise +irq-audio+))
        ((3 4) (taos-irq-raise +irq-scc+))
        (t nil))))
  nil)

;;; ---- TAOS Video Decoder (8-bit CLUT / 16-bit RGB555) & Flicker Filter ------

(defun taos-update-mode ()
  (let ((mode512 (logbitp 2 *taos-vid-ctrl*))
        (rgb16 (logbitp 1 *taos-vid-ctrl*)))
    (setq *taos-vid-w* (if mode512 512 640)
          *taos-vid-h* (if mode512 384 480)
          *taos-vid-stride* (* *taos-vid-w* (if rgb16 2 1))))
  nil)

(defun rgb555-to-rgb888 (w)
  (declare (type u16 w))
  (let* ((r5 (ldb (byte 5 10) w))
         (g5 (ldb (byte 5 5) w))
         (b5 (ldb (byte 5 0) w))
         (r8 (logior (ash r5 3) (ash r5 -2)))
         (g8 (logior (ash g5 3) (ash g5 -2)))
         (b8 (logior (ash b5 3) (ash b5 -2))))
    (declare (type u8 r5 g5 b5 r8 g8 b8))
    (logior (ash r8 16) (ash g8 8) b8)))

(defun taos-decode-row (y dst)
  "Decode raw framebuffer row Y into 32-bit RGB888 array DST."
  (declare (type u32 y) (type (simple-array u32 (640)) dst))
  (let* ((w *taos-vid-w*)
         (rgb16 (logbitp 1 *taos-vid-ctrl*))
         (base (wrap 32 (+ *taos-vid-base* (* y *taos-vid-stride*)))))
    (declare (type u32 w base))
    (if rgb16
        (dotimes (x w)
          (let ((pa (wrap 32 (+ base (* x 2)))))
            (setf (aref dst x)
                  (if (< (+ pa 1) +ram-size+)
                      (rgb555-to-rgb888 (mem-read 16 pa :be))
                      0))))
        (dotimes (x w)
          (let ((pa (wrap 32 (+ base x))))
            (setf (aref dst x)
                  (if (< pa +ram-size+)
                      (aref *taos-clut* (mem-read 8 pa))
                      0))))))
  nil)

(defun taos-filter-pixel (p0 p1 p2)
  "3-tap vertical TV flicker filter: (P0 + 2*P1 + P2) / 4 per RGB channel."
  (declare (type u32 p0 p1 p2))
  (let* ((r (ash (+ (ldb (byte 8 16) p0) (ash (ldb (byte 8 16) p1) 1) (ldb (byte 8 16) p2) 2) -2))
         (g (ash (+ (ldb (byte 8 8) p0)  (ash (ldb (byte 8 8) p1) 1)  (ldb (byte 8 8) p2) 2) -2))
         (b (ash (+ (ldb (byte 8 0) p0)  (ash (ldb (byte 8 0) p1) 1)  (ldb (byte 8 0) p2) 2) -2)))
    (declare (type u32 r g b))
    (logior (ash r 16) (ash g 8) b)))

(defun taos-render-frame ()
  "Scan out the TAOS framebuffer (8-bit CLUT or 16-bit RGB555) with optional flicker filter."
  (let ((w *taos-vid-w*)
        (h *taos-vid-h*)
        (en (logbitp 0 *taos-vid-ctrl*))
        (ff (and (= *taos-flicker-on* 1) (logbitp 4 *taos-vid-ctrl*))))
    (declare (type u32 w h))
    (if (not en)
        (guest-zero +screen-base+ (* +screen-maxw+ +screen-maxh+ 4))
        (progn
          (taos-decode-row 0 *ff-cur*)
          (dotimes (x w) (setf (aref *ff-prev* x) (aref *ff-cur* x)))
          (dotimes (y h)
            (if (< (+ y 1) h)
                (taos-decode-row (+ y 1) *ff-next*)
                (dotimes (x w) (setf (aref *ff-next* x) (aref *ff-cur* x))))
            (let ((row-ea (+ +screen-base+ (* y +screen-maxw+ 4))))
              (declare (type u32 row-ea))
              (if ff
                  (dotimes (x w)
                    (mem-write 32 (+ row-ea (* x 4))
                               (taos-filter-pixel (aref *ff-prev* x) (aref *ff-cur* x) (aref *ff-next* x))
                               :be))
                  (dotimes (x w)
                    (mem-write 32 (+ row-ea (* x 4)) (aref *ff-cur* x) :be))))
            (dotimes (x w)
              (setf (aref *ff-prev* x) (aref *ff-cur* x)
                    (aref *ff-cur* x)  (aref *ff-next* x)))))))
  nil)

;;; ---- TAOS ASIC MMIO (F0000000h..F000FFFFh) *(unverified)* ------------------

(defun taos-read (off size)
  (declare (type u32 off size) (ignorable size))
  (cond
    ;; Memory controller & Board ID (0000h..00FFh)
    ((= off #x0000) (with-machine-model (pippin) (model-value :board-id)))
    ((= off #x0004) *taos-mem-cfg*)
    ;; IRQ controller (0100h..01FFh)
    ((= off #x0100) *taos-irq-stat*)
    ((= off #x0104) *taos-irq-mask*)
    ((= off #x0108) (logand *taos-irq-stat* *taos-irq-mask*))
    ;; Video controller & CLUT (0200h..02FFh)
    ((= off #x0200) *taos-vid-ctrl*)
    ((= off #x0204) *taos-vid-base*)
    ((= off #x0208) *taos-vid-stride*)
    ((= off #x020C) *taos-clut-idx*)
    ((= off #x0210) (aref *taos-clut* (logand *taos-clut-idx* #xFF)))
    ;; 6-channel DMA (0400h..04BFh: 32 bytes per channel)
    ((and (>= off #x0400) (< off #x04C0))
     (let ((ch (ash (- off #x0400) -5))
           (r (logand off #x1C)))
       (declare (type u8 ch) (type u32 r))
       (case r
         (#x00 (aref *taos-dma-base* ch))
         (#x04 (aref *taos-dma-cnt* ch))
         (#x08 (aref *taos-dma-ctrl* ch))
         (#x0C (aref *taos-dma-stat* ch))
         (t 0))))
    (t 0)))

(defun taos-write (off size val)
  (declare (type u32 off size val) (ignorable size))
  (cond
    ((= off #x0004) (setq *taos-mem-cfg* val))
    ((= off #x0100) (setq *taos-irq-stat* (logandc2 *taos-irq-stat* val)))
    ((= off #x0104) (setq *taos-irq-mask* val))
    ((= off #x0200) (setq *taos-vid-ctrl* val) (taos-update-mode))
    ((= off #x0204) (setq *taos-vid-base* (logand val #x00FFFFFF)))
    ((= off #x0208) (setq *taos-vid-stride* (max 64 (min 2048 val))))
    ((= off #x020C) (setq *taos-clut-idx* (logand val #xFF) *taos-clut-comp* 0))
    ((= off #x0210)
     ;; Sequential RGB byte writes or direct 24-bit word write to CLUT
     (if (= size 1)
         (let ((b (logand val #xFF)))
           (case *taos-clut-comp*
             (0 (setq *taos-clut-r* b *taos-clut-comp* 1))
             (1 (setq *taos-clut-g* b *taos-clut-comp* 2))
             (t (setf (aref *taos-clut* (logand *taos-clut-idx* #xFF))
                      (logior (ash *taos-clut-r* 16) (ash *taos-clut-g* 8) b))
                (setq *taos-clut-idx* (logand (+ *taos-clut-idx* 1) #xFF)
                      *taos-clut-comp* 0))))
         (progn
           (setf (aref *taos-clut* (logand *taos-clut-idx* #xFF)) (logand val #xFFFFFF))
           (setq *taos-clut-idx* (logand (+ *taos-clut-idx* 1) #xFF)))))
    ((and (>= off #x0400) (< off #x04C0))
     (let ((ch (ash (- off #x0400) -5))
           (r (logand off #x1C)))
       (declare (type u8 ch) (type u32 r))
       (case r
         (#x00 (setf (aref *taos-dma-base* ch) val))
         (#x04 (setf (aref *taos-dma-cnt* ch) val))
         (#x08 (setf (aref *taos-dma-ctrl* ch) val)
               (when (logbitp 0 val) (taos-dma-step ch)))
         (#x0C (setf (aref *taos-dma-stat* ch) (logandc2 (aref *taos-dma-stat* ch) val)))
         (t nil))))
    (t nil))
  nil)
