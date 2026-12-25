;;;; lcd.lisp - Tiger Game.com 200x160 4-shade LCD controller, dual VRAM banks & DMA bit-blitter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts [MAME src/mame/tiger/gamecom_v.cpp, gamecom.cpp]:
;;;;   - 200x160 monochrome 4-shade STN LCD (2bpp packed pixels in 2x 16 KiB VRAM banks)
;;;;   - Registers: LCC (LCD control), LCH/LCV (H/V origin), LCX/LCY (scroll/window), LCP (palette)
;;;;   - Hardware DMA bit-blitter: transfers W x H pixel rectangles between ROM/RAM/VRAM0/VRAM1
;;;;     with H/V flip, transparency mask, 2bpp palette remapping, and DMA completion IRQ.

(in-package :sys.gamecom)

;; 4-shade green-grey Game.com STN LCD palette (RGB888: light -> dark)
(declaim (type (simple-array u32 (4)) *lcd-shades*))
(defparameter *lcd-shades*
  (make-array 4 :element-type 'u32 :initial-contents '(#xD8E0C8 #x98A888 #x546448 #x182414)))

;; LCD control registers
(declaim (type u8 *lcc* *lch* *lcv* *lcx* *lcy* *lcp*))
(defparameter *lcc* #x80)               ; bit 7: LCD on, bit 6: bank select, bit 5: invert
(defparameter *lch* 0)
(defparameter *lcv* 0)
(defparameter *lcx* 0)
(defparameter *lcy* 0)
(defparameter *lcp* #xE4)               ; 2bpp palette map (11 10 01 00 = identity)

;; DMA bit-blitter registers [MAME gamecom.cpp]
(declaim (type u8 *dm0* *dm1* *dm2* *dmpl* *dmx1* *dmy1* *dmx2* *dmy2* *dmdx* *dmdy* *dmbk*))
(defparameter *dm0* 0)                  ; control: bit 7 start/enable, bit 6 transparent, bit 5 flip-x, bit 4 flip-y
(defparameter *dm1* 0)                  ; source/dest mode: bits 1:0 src (0=VRAM0,1=VRAM1,2=ROM), bits 3:2 dst (0=VRAM0,1=VRAM1)
(defparameter *dm2* 0)                  ; source bank / overwrite control
(defparameter *dmpl* #xE4)              ; 4-entry 2-bit palette translation table
(defparameter *dmx1* 0)                 ; source X
(defparameter *dmy1* 0)                 ; source Y
(defparameter *dmx2* 0)                 ; dest X
(defparameter *dmy2* 0)                 ; dest Y
(defparameter *dmdx* 0)                 ; width - 1
(defparameter *dmdy* 0)                 ; height - 1
(defparameter *dmbk* 0)                 ; source ROM bank

(defun lcd-reset ()
  (setq *lcc* #x80 *lch* 0 *lcv* 0 *lcx* 0 *lcy* 0 *lcp* #xE4
        *dm0* 0 *dm1* 0 *dm2* 0 *dmpl* #xE4
        *dmx1* 0 *dmy1* 0 *dmx2* 0 *dmy2* 0 *dmdx* 0 *dmdy* 0 *dmbk* 0)
  (dotimes (i #x4000)
    (mem-write 8 (+ +vram0+ i) 0)
    (mem-write 8 (+ +vram1+ i) 0))
  (dotimes (i (* +screen-w+ +screen-h+))
    (mem-write 32 (+ +screen+ (* i 4)) (aref *lcd-shades* 0) :le))
  nil)

(defun vram-base (bank)
  (declare (type u8 bank))
  (if (= (logand bank 1) 0) +vram0+ +vram1+))

(defun vram-get-px (bank x y)
  "Read 2bpp pixel at (X, Y) from VRAM BANK (200x160, 50 bytes/row, 4 pixels/byte)."
  (declare (type u8 bank) (type u32 x y))
  (let* ((xx (mod x +screen-w+))
         (yy (mod y +screen-h+))
         (addr (+ (vram-base bank) (* yy 50) (ash xx -2)))
         (shift (* 2 (- 3 (logand xx 3)))))
    (declare (type u32 xx yy addr shift))
    (logand (ash (mem-read 8 addr) (- shift)) 3)))

(defun vram-set-px (bank x y px)
  "Write 2bpp pixel PX at (X, Y) in VRAM BANK."
  (declare (type u8 bank px) (type u32 x y))
  (when (and (< x +screen-w+) (< y +screen-h+))
    (let* ((addr (+ (vram-base bank) (* y 50) (ash x -2)))
           (shift (* 2 (- 3 (logand x 3))))
           (mask (logandc2 #xFF (ash 3 shift)))
           (cur (mem-read 8 addr)))
      (declare (type u32 addr shift) (type u8 mask cur))
      (mem-write 8 addr (logior (logand cur mask) (ash (logand px 3) shift)))))
  nil)

(defun dma-read-src-px (src-mode sx sy)
  "Fetch 2bpp source pixel for DMA blitter from VRAM0 (0), VRAM1 (1), or active cart ROM (2/3)."
  (declare (type u8 src-mode) (type u32 sx sy))
  (cond
    ((= src-mode 0) (vram-get-px 0 sx sy))
    ((= src-mode 1) (vram-get-px 1 sx sy))
    (t
     (let* ((cbase (if (= *active-slot* 0) +slot0+ +slot1+))
            (csize (if (= *active-slot* 0) *slot0-size* *slot1-size*)))
       (declare (type u32 cbase csize))
       (if (= csize 0)
           0
           (let* ((byte-off (+ (ash *dmbk* 14) (* sy 64) (ash sx -2)))
                  (b (mem-read 8 (+ cbase (mod byte-off csize))))
                  (shift (* 2 (- 3 (logand sx 3)))))
             (declare (type u32 byte-off shift) (type u8 b))
             (logand (ash b (- shift)) 3)))))))

(defun dma-execute ()
  "Run the Game.com hardware 2D DMA bit-blitter and raise DMA completion IRQ (IRQ 1) [MAME]."
  (let* ((w (+ *dmdx* 1))
         (h (+ *dmdy* 1))
         (src-mode (logand *dm1* 3))
         (dst-bank (logand (ash *dm1* -2) 1))
         (trans-p (logbitp 6 *dm0*))
         (flip-x (logbitp 5 *dm0*))
         (flip-y (logbitp 4 *dm0*)))
    (declare (type u32 w h) (type u8 src-mode dst-bank))
    (dotimes (dy h)
      (let ((sy (if flip-y (+ *dmy1* (- h 1 dy)) (+ *dmy1* dy)))
            (ty (+ *dmy2* dy)))
        (declare (type u32 sy ty))
        (dotimes (dx w)
          (let* ((sx (if flip-x (+ *dmx1* (- w 1 dx)) (+ *dmx1* dx)))
                 (tx (+ *dmx2* dx))
                 (raw (dma-read-src-px src-mode sx sy)))
            (declare (type u32 sx tx) (type u8 raw))
            (unless (and trans-p (= raw 0))
              (let ((mapped (logand (ash *dmpl* (- (* raw 2))) 3)))
                (declare (type u8 mapped))
                (vram-set-px dst-bank tx ty mapped)))))))
    (setq *dm0* (logandc2 *dm0* #x80))
    (sm8500-raise-irq *cpu* 1))
  nil)

(defun lcd-render-frame ()
  "Render 200x160 4-shade LCD picture from active VRAM bank into +screen+ RGB888 buffer."
  (let ((on (logbitp 7 *lcc*))
        (bank (if (logbitp 6 *lcc*) 1 0))
        (inv (logbitp 5 *lcc*))
        (ox (+ *lcx* *lch*))
        (oy (+ *lcy* *lcv*)))
    (declare (type u8 bank) (type u32 ox oy))
    (dotimes (y +screen-h+)
      (let ((sy (mod (+ y oy) +screen-h+)))
        (declare (type u32 sy))
        (dotimes (x +screen-w+)
          (let ((rgb (aref *lcd-shades* 0)))
            (declare (type u32 rgb))
            (when on
              (let* ((sx (mod (+ x ox) +screen-w+))
                     (raw (vram-get-px bank sx sy))
                     (pal (logand (ash *lcp* (- (* raw 2))) 3))
                     (idx (if inv (logxor pal 3) pal)))
                (declare (type u32 sx) (type u8 raw pal idx))
                (setq rgb (aref *lcd-shades* idx))))
            (mem-write 32 (+ +screen+ (* 4 (+ x (* y +screen-w+)))) rgb :le))))))
  nil)
