;;;; dafb.lisp - Quadra 800 DAFB video controller, 256-entry RAMDAC CLUT and 640x480 renderer.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; BY HAND (#4131): a device's registers decoded by a case. Wanted: DEFDEVREG (src/core/devreg.lisp).
;;;;
;;;; Mapped at $F9800000-$F98003FF (32-bit big-endian registers):
;;;;   +$0000  DAFB_BASE      (VRAM byte offset of display start)
;;;;   +$0004  DAFB_STRIDE    (bytes per scanline; 0 = auto from depth)
;;;;   +$0008  DAFB_DEPTH     (0 = 1bpp mono, 1 = 8bpp CLUT, 2 = 16bpp RGB555, 3 = 32bpp 00RRGGBB)
;;;;   +$000C  DAFB_CTRL      (bit 0 = display enable, bit 1 = VBlank IRQ enable)
;;;;   +$0010  DAFB_IRQ_STAT  (bit 0 = VBlank IRQ pending; write 1 to clear)
;;;;   +$0200  CLUT_ADDR      (write sets CLUT index 0..255 and resets RGB channel to 0)
;;;;   +$0204  CLUT_DATA      (3 sequential writes set R, G, B then auto-increment CLUT index)

(in-package :sys.mac)

(declaim (type u32 *dafb-base* *dafb-stride* *dafb-depth* *dafb-ctrl* *dafb-irq*)
         (type u8 *clut-idx* *clut-chan*)
         (type (simple-array u32 (256)) *dafb-clut*))

(defparameter *dafb-base* 0)
(defparameter *dafb-stride* 0)
(defparameter *dafb-depth* 1)           ; 8bpp default
(defparameter *dafb-ctrl* 1)            ; display enabled
(defparameter *dafb-irq* 0)
(defparameter *clut-idx* 0)
(defparameter *clut-chan* 0)
(defparameter *dafb-clut* (make-array 256 :element-type 'u32 :initial-element 0))

(declaim (type (simple-array u32 (307200)) *dafb-rows-picture*))
(defun dafb-power-on ()
  (setq *dafb-base* 0
        *dafb-stride* 0
        *dafb-depth* 1
        *dafb-ctrl* 1
        *dafb-irq* 0
        *clut-idx* 0
        *clut-chan* 0)
  ;; Default 256-entry greyscale ramp (index 0 = white, 255 = black, Mac convention)
  (dotimes (i 256)
    (let ((g (- 255 i)))
      (declare (type u8 g))
      (setf (aref *dafb-clut* i) (logior (ash g 16) (ash g 8) g))))
  (dotimes (i (* +screen-w+ +screen-h+))
    (setf (aref *dafb-rows-picture* i) 0))
  nil)

(defun dafb-read32 (off)
  (declare (type u32 off))
  (case (logand off #x3FC)
    (#x000 *dafb-base*)
    (#x004 *dafb-stride*)
    (#x008 *dafb-depth*)
    (#x00C *dafb-ctrl*)
    (#x010 *dafb-irq*)
    (#x200 *clut-idx*)
    (t 0)))

(defun dafb-write32 (off v)
  (declare (type u32 off v))
  (case (logand off #x3FC)
    (#x000 (setq *dafb-base* (logand v #x000FFFFC)))
    (#x004 (setq *dafb-stride* (logand v #x0000FFFF)))
    (#x008 (setq *dafb-depth* (logand v 3)))
    (#x00C (setq *dafb-ctrl* (logand v 3)))
    (#x010
     (when (/= (logand v 1) 0)
       (setq *dafb-irq* 0)))
    (#x200
     (setq *clut-idx* (logand v #xFF)
           *clut-chan* 0))
    (#x204
     (let* ((idx *clut-idx*)
            (cur (aref *dafb-clut* idx))
            (c (logand v #xFF)))
       (declare (type u8 idx c) (type u32 cur))
       (cond
         ((= *clut-chan* 0)
          (setf (aref *dafb-clut* idx) (logior (logand cur #x00FFFF) (ash c 16)))
          (setq *clut-chan* 1))
         ((= *clut-chan* 1)
          (setf (aref *dafb-clut* idx) (logior (logand cur #xFF00FF) (ash c 8)))
          (setq *clut-chan* 2))
         (t
          (setf (aref *dafb-clut* idx) (logior (logand cur #xFFFF00) c))
          (setq *clut-chan* 0
                *clut-idx* (wrap 8 (+ idx 1))))))))
  nil)

;; The picture is 640 x 480, made when a frame ends: VRAM from the display's start on as it is then (LIB:DEFINE-PICTURE-ROWS).

(defun dafb-depth-shown ()
  "the depth that the picture has, ISA.DAFB:+OFF+ while the display is disabled"
  (if (= (logand *dafb-ctrl* 1) 0) isa.dafb:+off+ *dafb-depth*))

(defun dafb-pitch ()
  "bytes from a line to the next"
  (if (/= *dafb-stride* 0) *dafb-stride* (isa.dafb:screen-bytes *dafb-depth* +screen-w+)))

(define-picture-rows dafb-rows
  :isa isa.dafb:screen :step isa.dafb:screen-step :state (isa.dafb:make-screen)
  :size (640 480) :x isa.dafb::x :y isa.dafb::y :colour isa.dafb::rgb
  :program (3 k (isa.dafb:screen-insn k (dafb-depth-shown)))
  :values ((isa.dafb::stride (dafb-pitch)) (isa.dafb::limit (- +vram-size+ *dafb-base*)))
  :memories ((isa.dafb::memory 262144 i (if (< (+ *dafb-base* (* 4 i)) +vram-size+)
                                            (mem-read 32 (+ +vram+ *dafb-base* (* 4 i)) :be)
                                            0)
                               :words (min isa.dafb:+memory-words+
                                           (ash (+ (* (dafb-pitch) (- +screen-h+ 1)) (isa.dafb:screen-bytes *dafb-depth* +screen-w+) 7) -2)))
             (isa.dafb::palette 256 i (aref *dafb-clut* i))))

(defun dafb-render-frame ()
  "a new 640x480 picture, by the DAFB's registers as they are now"
  (dotimes (y +screen-h+) (dafb-rows-line y))
  nil)
