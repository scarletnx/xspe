;;;; pvr.lisp - PowerVR2 (CLX2) registers (005F8000h-005F9FFFh), SPG scanline timing and VRAM framebuffer scan-out.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Supports all four Dreamcast framebuffer read formats in PVR_FB_R_CTRL
;;;; (005F8044h bits 3..2: 0=RGB555, 1=RGB565, 2=RGB888, 3=XRGB8888),
;;;; configurable dimensions/modulus via PVR_FB_R_SIZE (005F805Ch) and base
;;;; offset via PVR_FB_R_SOF1 (005F8050h), SPG scanline status and VBlank-in /
;;;; VBlank-out / HBlank-in interrupts routed to Holly SB_ISTNRM.

(in-package :sys.dc)

(declaim (type (simple-array u32 (128)) *pvr-regs*))
(defparameter *pvr-regs* (make-array 128 :element-type 'u32 :initial-element 0))

(defmacro pvr-reg (off) `(aref *pvr-regs* (ash ,off -2)))

(defun pvr-reset ()
  (dotimes (i 128) (setf (aref *pvr-regs* i) 0))
  ;; Default 640x480 RGB565 display enabled from VRAM offset 0
  (setf (pvr-reg #x00) #x17FD11DB       ; PVR_ID (CLX2)
        (pvr-reg #x04) #x00000011       ; PVR_REVISION
        (pvr-reg #x44) #x00000005       ; PVR_FB_R_CTRL: enable + RGB565
        (pvr-reg #x50) #x00000000       ; PVR_FB_R_SOF1
        (pvr-reg #x54) #x00000000       ; PVR_FB_R_SOF2
        (pvr-reg #x5C) (logior (ash 479 10) 319) ; PVR_FB_R_SIZE: 640x480 RGB565, modulus 1
        (pvr-reg #xD4) (logior (ash 21 16) 480)  ; PVR_SPG_VBLANK_INT
        (pvr-reg #xE0) (logior (ash 524 16) 857)) ; PVR_SPG_LOAD
  (setq *pvr-line* 0 *pvr-renders* 0 *screen-w* 640 *screen-h* 480)
  (dotimes (i (* +max-w+ +max-h+)) (mem-write 32 (+ +screen+ (* 4 i)) 0 :le))
  (sched-in +ev-spg+ +line-cycles+)
  nil)

(defun rgb555-to-rgb888 (c)
  (declare (type u16 c))
  (let* ((r5 (ldb (byte 5 10) c)) (g5 (ldb (byte 5 5) c)) (b5 (ldb (byte 5 0) c))
         (r8 (logior (ash r5 3) (ash r5 -2)))
         (g8 (logior (ash g5 3) (ash g5 -2)))
         (b8 (logior (ash b5 3) (ash b5 -2))))
    (declare (type u8 r5 g5 b5 r8 g8 b8))
    (logior (ash r8 16) (ash g8 8) b8)))

(defun rgb565-to-rgb888 (c)
  (declare (type u16 c))
  (let* ((r5 (ldb (byte 5 11) c)) (g6 (ldb (byte 6 5) c)) (b5 (ldb (byte 5 0) c))
         (r8 (logior (ash r5 3) (ash r5 -2)))
         (g8 (logior (ash g6 2) (ash g6 -4)))
         (b8 (logior (ash b5 3) (ash b5 -2))))
    (declare (type u8 r5 g6 b5 r8 g8 b8))
    (logior (ash r8 16) (ash g8 8) b8)))

(defun pvr-scanout ()
  "scan VRAM framebuffer (PVR_FB_R_CTRL / SOF1 / SIZE) into +SCREEN+"
  (let* ((ctrl (pvr-reg #x44))
         (en (logand ctrl 1))
         (fmt (logand (ash ctrl -2) 3))
         (sz (pvr-reg #x5C))
         (xwords (+ (logand sz #x3FF) 1))
         (lines (+ (logand (ash sz -10) #x3FF) 1))
         (modw (+ (logand (ash sz -20) #x3FF) 1))
         (bpp (case fmt (0 2) (1 2) (2 3) (t 4)))
         (w (min +max-w+ (max 1 (floor (* xwords 4) bpp))))
         (h (min +max-h+ (max 1 lines)))
         (stride (* (+ xwords (- modw 1)) 4))
         (base (logand (pvr-reg #x50) #x007FFFFC))
         (border (logand (pvr-reg #x40) #x00FFFFFF)))
    (declare (type u32 ctrl sz xwords lines modw bpp w h stride base border) (type u8 en fmt))
    (setq *screen-w* w *screen-h* h)
    (if (= en 0)
        (dotimes (i (* w h))
          (mem-write 32 (+ +screen+ (* 4 i)) border :le))
        (dotimes (y h)
          (let ((row-off (logand (+ base (* y stride)) #x007FFFFF))
                (dst-row (+ +screen+ (* 4 (* y w)))))
            (declare (type u32 row-off dst-row))
            (dotimes (x w)
              (let* ((a (+ +vram+ (logand (+ row-off (* x bpp)) #x007FFFFF)))
                     (rgb (case fmt
                            (0 (rgb555-to-rgb888 (mem-read 16 a :le)))
                            (1 (rgb565-to-rgb888 (mem-read 16 a :le)))
                            (2 (logior (ash (mem-read 8 (+ a 2)) 16)
                                       (ash (mem-read 8 (+ a 1)) 8)
                                       (mem-read 8 a)))
                            (t (logand (mem-read 32 a :le) #x00FFFFFF)))))
                (declare (type u32 a rgb))
                (mem-write 32 (+ dst-row (* 4 x)) rgb :le)))))))
  nil)

(defun pvr-spg-event ()
  "advance one SPG scanline; trigger HBlank-in, VBlank-in (with frame scanout) and VBlank-out"
  (let ((line *pvr-line*))
    (declare (type u16 line))
    (holly-raise-nrm +ist-hblank-in+)
    (setq line (+ line 1))
    (when (= line +vblank-line+)
      (pvr-scanout)
      (holly-raise-nrm +ist-vblank-in+)
      (setq *frames* (+ *frames* 1)
            *frame-done* 1)
      (dc-frame))
    (when (>= line +lines-per-frame+)
      (setq line 0)
      (holly-raise-nrm +ist-vblank-out+))
    (setq *pvr-line* line)
    (sched-in +ev-spg+ +line-cycles+))
  nil)

(defun pvr-read32 (pa)
  (declare (type u32 pa))
  (let ((off (logand pa #x1FF)))
    (declare (type u32 off))
    (cond ((= off #x00) #x17FD11DB)
          ((= off #x04) #x00000011)
          ((= off #x10C)
           ;; PVR_SPG_STATUS: bits 9..0 current line, bit 13 VSync
           (logior (logand *pvr-line* #x3FF)
                   (if (>= *pvr-line* +vblank-line+) #x2000 0)))
          ((< off #x200) (pvr-reg off))
          (t 0))))

(defun pvr-write32 (pa v)
  (declare (type u32 pa v))
  (let ((off (logand pa #x1FF)))
    (declare (type u32 off))
    (cond ((or (= off #x00) (= off #x04)) nil) ; read-only ID / revision
          ((= off #x14)                        ; PVR_STARTRENDER
           (setq *pvr-renders* (+ *pvr-renders* 1))
           (holly-raise-nrm +ist-render-done+))
          ((< off #x200) (setf (pvr-reg off) v))))
  nil)
