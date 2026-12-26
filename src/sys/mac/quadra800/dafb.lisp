;;;; dafb.lisp - Quadra 800 DAFB video controller (1/2/4/8/16/24bpp, CLUT, VBL IRQ, sense lines) & classic Mac/LCD scan-out.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [MAME] (dafb.cpp, macquadra800.cpp, mac128.cpp) and [QEMU]
;;;; (hw/display/macfb.c, hw/m68k/q800.c facts, no code copied).
;;;;
;;;; Mapped at $F9800000-$F98003FF (32-bit big-endian registers):
;;;;   +$0000  DAFB_BASE       (VRAM byte offset of display start)
;;;;   +$0004  DAFB_STRIDE     (bytes per scanline; 0 = auto from depth)
;;;;   +$0008  DAFB_DEPTH      (0=1bpp, 1=8bpp, 2=16bpp RGB555, 3=24/32bpp 00RRGGBB, 4=2bpp, 5=4bpp)
;;;;   +$000C  DAFB_CTRL       (bit 0 = display enable, bit 1 = VBlank IRQ enable)
;;;;   +$0010  DAFB_IRQ_STAT   (bit 0 = VBlank IRQ pending; write 1 to clear)
;;;;   +$001C  DAFB_SENSE      (monitor sense lines: bits 5:3 drive, bits 2:0 read; default 6 = 13" RGB 640x480)
;;;;   +$0020-$005C            (DAFB Swatch timing parameters: reset, HSERR..VFPEQ)
;;;;   +$0100  DAFB_MODE1      (Swatch mode 1 / VRAM config)
;;;;   +$0104  DAFB_MODE2      (Swatch mode 2 / VBL IRQ enable)
;;;;   +$0108  DAFB_IRQ_MASK   (VBL IRQ mask)
;;;;   +$010C  DAFB_IRQ_CLR    (real DAFB VBL IRQ status / write to clear)
;;;;   +$0110  DAFB_IRQ_EN     (real DAFB VBL IRQ enable)
;;;;   +$0200  CLUT_ADDR       (write sets CLUT index 0..255 and resets RGB channel to 0)
;;;;   +$0204  CLUT_DATA       (3 sequential writes set R, G, B then auto-increment CLUT index)
;;;;   +$0208  TURBODAC_CFG    (TurboDAC / Bt453 depth & config: 0=1bpp, 1=2bpp, 2=4bpp, 3=8bpp, 4=16bpp, 5=24bpp)
;;;;   +$0210  TURBODAC_INC    (increment CLUT index; real DAFB TurboDAC register)
;;;;   +$0214  TURBODAC_DATA   (alias of CLUT_DATA sequential RGB)

(in-package :sys.mac)

(declaim (type u8 *clut-idx* *clut-chan* *dafb-unpacked*)
         (type u32 *dafb-line-mode* *dafb-line-row* *dafb-frame-words*
               *dafb-sense* *dafb-mode1* *dafb-mode2* *dafb-dac-cfg*)
         (type (simple-array u32 (256)) *dafb-clut*)
         (type (simple-array u32 (16)) *dafb-timing*))

(defparameter *clut-idx* 0)
(defparameter *clut-chan* 0)
(defparameter *dafb-unpacked* 0)
(defparameter *dafb-line-mode* 0)
(defparameter *dafb-line-row* 0)
(defparameter *dafb-frame-words* 0)
(defparameter *dafb-sense* 6)            ; Apple 13" Hi-Res RGB 640x480 sense code (0b110)
(defparameter *dafb-mode1* 0)
(defparameter *dafb-mode2* 0)
(defparameter *dafb-dac-cfg* 3)          ; 8bpp default
(defparameter *dafb-clut* (make-array 256 :element-type 'u32 :initial-element 0))
(defparameter *dafb-timing* (make-array 16 :element-type 'u32 :initial-element 0))
(define-run-variables *dafb-line-mode* *dafb-line-row* *dafb-frame-words*)

(defun dafb-clut-push (v)
  "Write one sequential R, G, or B byte into the 256-entry RAMDAC CLUT."
  (declare (type u32 v))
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
             *clut-idx* (wrap 8 (+ idx 1))))))
  nil)

(defun dafb-sense-read ()
  "Compute Apple monitor sense pins (bits 2:0) from driven outputs (bits 5:3) for 13\" RGB (6)."
  (let ((drv (ldb (byte 3 3) *dafb-sense*)))
    (declare (type u8 drv))
    ;; Standard Apple 13" RGB sense code 6 (sense2=1, sense1=1, sense0=0):
    ;; pin 0 is tied to GND; pins 1 & 2 follow driver or float high.
    (logior (ash drv 3) (logand drv #x06))))

;;; The registers (this file's head).
(defdevice dafb :size #x400 :width 32)
(defdevreg dafb base      #x000 :var *dafb-base* :keep #x000FFFFC)
(defdevreg dafb stride    #x004 :var *dafb-stride* :keep #x0000FFFF)
(defdevreg dafb depth     #x008 :var *dafb-depth* :keep #x7 :reset 1) ; 0=1,1=8,2=16,3=24/32,4=2,5=4bpp
(defdevreg dafb ctrl      #x00C :var *dafb-ctrl* :reset 1             ; display enabled
  :fields ((enable 0) (irq-enable 1)))
(defdevreg dafb irq-stat  #x010 :var *dafb-irq* :fields ((vblank 0 1 :w1c)))
(defdevreg dafb sense     #x01C :place *dafb-sense* :keep #x3F :reset 6
  :read (dafb-sense-read))
(defdevreg dafb timing    (#x020 :count 16 :stride 4) :place (aref *dafb-timing* i))
(defdevreg dafb mode1     #x100 :place *dafb-mode1* :reset 0)
(defdevreg dafb mode2     #x104 :place *dafb-mode2* :reset 0)
(defdevreg dafb irq-mask  #x108 :access :rw :read (if (/= (logand *dafb-ctrl* 2) 0) 1 0)
  :write ((setq *dafb-ctrl* (if (/= (logand v 1) 0) (logior *dafb-ctrl* 2) (logandc2 *dafb-ctrl* 2)))))
(defdevreg dafb irq-clr   #x10C :access :rw :read (if (/= *dafb-irq* 0) 1 0)
  :write ((setq *dafb-irq* 0)))
(defdevreg dafb irq-en    #x110 :access :rw :read (if (/= (logand *dafb-ctrl* 2) 0) 1 0)
  :write ((setq *dafb-ctrl* (if (/= (logand v 1) 0) (logior *dafb-ctrl* 2) (logandc2 *dafb-ctrl* 2)))))
(defdevreg dafb clut-addr #x200 :place *clut-idx* :reset 0 :keep #xFF :write ((setq *clut-chan* 0)))
;; R, G, B one write each, then the index moves on
(defdevreg dafb clut-data #x204 :access :wo :keep 0
  :write ((dafb-clut-push v)))
(defdevreg dafb dac-cfg   #x208 :place *dafb-dac-cfg* :reset 3 :keep #xFF
  :write ((let ((code (logand v 7)))
            (declare (type u8 code))
            ;; Map TurboDAC depth code (0=1bpp, 1=2bpp, 2=4bpp, 3=8bpp, 4=16bpp, 5=24bpp)
            (setq *dafb-depth* (case code (0 0) (1 4) (2 5) (3 1) (4 2) (5 3) (t *dafb-depth*))))))
(defdevreg dafb dac-inc   #x210 :access :wo :keep 0
  :write ((setq *clut-idx* (wrap 8 (+ *clut-idx* 1)) *clut-chan* 0)))
(defdevreg dafb dac-data  #x214 :access :wo :keep 0
  :write ((dafb-clut-push v)))
(define-device-access dafb :read dafb-read32 :write dafb-write32)

(define-picture-rows dafb-rows
  :isa isa.dafbvid:screen :step isa.dafbvid:screen-step :state (isa.dafbvid:make-screen)
  :size (+screen-w+ +screen-h+)
  :x isa.dafbvid::x :y isa.dafbvid::y :colour isa.dafbvid::rgb
  :program (1 k *dafb-line-mode*)
  :values ((isa.dafbvid::row *dafb-line-row*))
  :memories ((isa.dafbvid::clut 256 i (aref *dafb-clut* i))
             (isa.dafbvid::vram 262144 i (mem-read 32 (+ +vram+ (ash i 2)) :be)
                                :words *dafb-frame-words*)))

(defun dafb-power-on ()
  (dafb-registers-reset)
  (setq *clut-chan* 0 *dafb-unpacked* 0 *dafb-frame-words* 0
        *dafb-line-mode* isa.dafbvid:+mode-blank+ *dafb-line-row* 0
        *dafb-sense* 6 *dafb-mode1* 0 *dafb-mode2* 0 *dafb-dac-cfg* 3)
  (dotimes (i 16) (setf (aref *dafb-timing* i) 0))
  ;; Default 256-entry greyscale ramp (index 0 = white, 255 = black)
  (dotimes (i 256)
    (let ((g (- 255 i)))
      (declare (type u8 g))
      (setf (aref *dafb-clut* i) (logior (ash g 16) (ash g 8) g))))
  ;; Compact Macs & 1bpp PowerBooks default to 1bpp depth
  (with-machine-model (mac)
    (feature-case
      ((:vid-compact :vid-se30 :vid-gsc) (setq *dafb-depth* 0))
      (t nil)))
  (dotimes (y +screen-h+) (dafb-rows-line y))
  nil)

(defun dafb-rgb555 (p)
  "convert 16-bit big-endian RGB555 (0RRRRRGGGGGBBBBB) to #x00RRGGBB"
  (declare (type u16 p))
  (let* ((r5 (logand (ash p -10) 31))
         (g5 (logand (ash p -5) 31))
         (b5 (logand p 31))
         (r (logior (ash r5 3) (ash r5 -2)))
         (g (logior (ash g5 3) (ash g5 -2)))
         (b (logior (ash b5 3) (ash b5 -2))))
    (declare (type u8 r5 g5 b5 r g b))
    (logior (ash r 16) (ash g 8) b)))

(defun dafb-render-subbyte (depth)
  "Unpack 2bpp (depth=4) or 4bpp (depth=5) DAFB/RBV/V8/Sonora VRAM through CLUT into +SCREEN+."
  (declare (type u32 depth))
  (let* ((bpr (if (= depth 4) 160 320))
         (stride (if (/= *dafb-stride* 0) *dafb-stride* bpr)))
    (declare (type u32 bpr stride))
    (setq *dafb-unpacked* 1)
    (dotimes (y +screen-h+)
      (let ((row-off (+ *dafb-base* (* y stride)))
            (dst-row (* y +screen-w+)))
        (declare (type u32 row-off dst-row))
        (if (= depth 4)
            ;; 2bpp: 4 pixels per byte, MSB first
            (dotimes (xb 160)
              (let ((b (if (< (+ row-off xb) +vram-size+)
                           (mem-read 8 (+ +vram+ row-off xb))
                           0))
                    (x0 (ash xb 2)))
                (declare (type u8 b) (type u32 x0))
                (dotimes (k 4)
                  (let* ((idx (logand (ash b (- (- 6 (* k 2)))) 3))
                         (rgb (aref *dafb-clut* idx)))
                    (declare (type u8 idx) (type u32 rgb))
                    (mem-write 32 (+ +screen+ (ash (+ dst-row x0 k) 2)) rgb :le)))))
            ;; 4bpp: 2 pixels per byte, MSB first
            (dotimes (xb 320)
              (let ((b (if (< (+ row-off xb) +vram-size+)
                           (mem-read 8 (+ +vram+ row-off xb))
                           0))
                    (x0 (ash xb 1)))
                (declare (type u8 b) (type u32 x0))
                (let ((rgb0 (aref *dafb-clut* (logand (ash b -4) #x0F)))
                      (rgb1 (aref *dafb-clut* (logand b #x0F))))
                  (declare (type u32 rgb0 rgb1))
                  (mem-write 32 (+ +screen+ (ash (+ dst-row x0) 2)) rgb0 :le)
                  (mem-write 32 (+ +screen+ (ash (+ dst-row x0 1) 2)) rgb1 :le))))))))
  nil)

(defun dafb-render-compact (base-mem w h)
  "Render Compact Mac (512x342) or PowerBook (640x400) 1bpp monochrome framebuffer into +SCREEN+."
  (declare (type u32 base-mem w h))
  (let ((bpr (ash w -3)))
    (declare (type u32 bpr))
    (setq *dafb-unpacked* 1)
    (dotimes (y h)
      (let ((src-row (+ base-mem (* y bpr)))
            (dst-row (* y w)))
        (declare (type u32 src-row dst-row))
        (dotimes (xb bpr)
          (let ((b (mem-read 8 (+ src-row xb)))
                (x0 (ash xb 3)))
            (declare (type u8 b) (type u32 x0))
            (dotimes (k 8)
              (let ((rgb (if (/= (logand b (ash 1 (- 7 k))) 0) #x000000 #xFFFFFF)))
                (declare (type u32 rgb))
                (mem-write 32 (+ +screen+ (ash (+ dst-row x0 k) 2)) rgb :le))))))))
  nil)

(defun dafb-render-frame ()
  "latch active Macintosh display scanlines for CPU and GPU presentation"
  (with-machine-model (mac)
    (feature-case
      (:vid-compact
       ;; Compact 68000 / Classic II: 512x342 1bpp at RAM - $5900 (alt $D900 if VIA1 PA6=0)
       (let* ((alt (= (logand (via-reg 0 +via-ora+) #x40) 0))
              (off (if (and alt (>= *ram-size* #xE000)) (- *ram-size* #xD900) (- *ram-size* #x5900))))
         (declare (type u32 off))
         (dafb-render-compact (+ +ram+ off) 512 342)))
      (:vid-se30
       (dafb-render-compact +vram+ 512 342))
      (:vid-gsc
       (let ((w (model-value :screen-w))
             (h (model-value :screen-h)))
         (declare (type u32 w h))
         (if (or (= *dafb-depth* 4) (= *dafb-depth* 5))
             (dafb-render-subbyte *dafb-depth*)
             (dafb-render-compact +vram+ w h))))
      (t
       (if (= (logand *dafb-ctrl* 1) 0)
           (progn
             (setq *dafb-unpacked* 0
                   *dafb-frame-words* 0
                   *dafb-line-mode* isa.dafbvid:+mode-blank+
                   *dafb-line-row* 0)
             (dotimes (y +screen-h+) (dafb-rows-line y)))
           (let ((d *dafb-depth*))
             (declare (type u32 d))
             (if (or (= d 4) (= d 5))
                 (dafb-render-subbyte d)
                 (let* ((row-bytes (case d (0 80) (1 640) (2 1280) (t 2560)))
                        (stride (if (/= *dafb-stride* 0) *dafb-stride* row-bytes))
                        (end-byte (+ *dafb-base* (* (- +screen-h+ 1) stride) row-bytes)))
                   (declare (type u32 row-bytes stride end-byte))
                   (setq *dafb-unpacked* 0
                         *dafb-frame-words* (min 262144 (ash (+ end-byte 3) -2))
                         *dafb-line-mode* (+ d 1))
                   (dotimes (y +screen-h+)
                     (setq *dafb-line-row* (min (+ *dafb-base* (* y stride)) +vram-size+))
                     (dafb-rows-line y)))))))))
  nil)
