;;;; ppu.lisp - Sunplus SPG290 PPU, TV Encoder (TVE), and Display Framebuffer Controller.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Three memory-mapped register windows sharing one `spg-ppu` state struct:
;;;;   - PPU (`0x08000000`, 64 KiB): 2 scrolling tilemap BG layers, 256 hardware
;;;;     sprites (even/odd control & attribute words matching MAME `spg29x.cpp`
;;;;     `(offset >> 1) & 0x1ff` [MAME]), and 256-entry RGB555/RGB565 palette RAM.
;;;;   - TVE (`0x08030000`, 64 KiB): TV Encoder (`tve_control_w` [MAME]), NTSC/PAL
;;;;     standard selection, progressive 320x240 / interlaced 640x480 mode.
;;;;   - LCD/Display (`0x08040000`, 64 KiB [MAME]): Direct framebuffer scanout base
;;;;     address, stride, width/height, format (RGB555/ARGB1555, RGB565, YUV422),
;;;;     page flip, scanline counter, and VBlank/HBlank interrupt control.
;;;; Exact sub-register offsets outside TVE `+0000h` and sprite even/odd layout
;;;; are marked *(unverified)*.

(in-package :dev.soc.spg290)

(defconstant +spg-max-w+       640)
(defconstant +spg-max-h+       480)
(defconstant +spg-max-sprites+ 256)

(defconstant +spg-fmt-rgb555+ 0)             ; 16-bit ARGB1555 / RGB555
(defconstant +spg-fmt-rgb565+ 1)             ; 16-bit RGB565
(defconstant +spg-fmt-yuv422+ 2)             ; 16-bit/pixel YUYV (Y0 U Y1 V)

(defstruct (spg-ppu (:include dev) (:conc-name sppu-))
  ;; TV Encoder (0x08030000)
  (tve-ctrl   1 :type u32)                   ; bit 0 en, bit 1 PAL(1)/NTSC(0), bit 2 640x480(1)/320x240(0)
  (tve-chroma 0 :type u32)
  (tve-sync   0 :type u32)
  ;; Display / Framebuffer Controller (0x08040000)
  (fb-ctrl    1 :type u32)                   ; bit 0 fb-en, bits 3:1 fmt (0=RGB555,1=RGB565,2=YUV422), bit 4 hi-res
  (fb-addr    #x80C00000 :type u32)          ; framebuffer start address in SDRAM
  (fb-stride  640 :type u32)                 ; bytes per scanline (default 320 * 2)
  (width      320 :type u32)
  (height     240 :type u32)
  (scanline   0 :type u32)
  (line-cmp   0 :type u32)
  (irq-en     0 :type u32)                   ; bit 0 VBlank IRQ en, bit 1 HBlank/line IRQ en
  (irq-sts    0 :type u32)                   ; bit 0 VBlank pending, bit 1 HBlank pending (W1C)
  (flip-cnt   0 :type u64)
  ;; PPU Tile / Sprite Engine (0x08000000)
  (ppu-ctrl   0 :type u32)                   ; bit 0 en, bit 1 BG0, bit 2 BG1, bit 3 sprites
  (backdrop   0 :type u32)                   ; RGB555 backdrop colour
  (bg-ctrl    (make-array 2 :element-type 'u32 :initial-element 0) :type (simple-array u32 (2)))
  (bg-base    (make-array 2 :element-type 'u32 :initial-element 0) :type (simple-array u32 (2)))
  (bg-tbase   (make-array 2 :element-type 'u32 :initial-element 0) :type (simple-array u32 (2)))
  (bg-sx      (make-array 2 :element-type 'u32 :initial-element 0) :type (simple-array u32 (2)))
  (bg-sy      (make-array 2 :element-type 'u32 :initial-element 0) :type (simple-array u32 (2)))
  (palette    (make-array 256 :element-type 'u32 :initial-element 0) :type (simple-array u32 (256)))
  ;; 256 hardware sprites: even word = control (X, Y, enable, size), odd word = attr (tile, pal, flip, prio) [MAME]
  (spr-ctrl   (make-array 256 :element-type 'u32 :initial-element 0) :type (simple-array u32 (256)))
  (spr-attr   (make-array 256 :element-type 'u32 :initial-element 0) :type (simple-array u32 (256)))
  ;; Composited RGB888 output framebuffer (up to 640x480)
  (frame-buf  (make-array 307200 :element-type 'u32 :initial-element 0) :type (simple-array u32 (307200))))

(defun sppu-sync-irq (p)
  (declare (type spg-ppu p))
  (setf (dev-irq p) (logand (sppu-irq-sts p) (sppu-irq-en p)))
  nil)

(defun sppu-reset (p pal-p)
  (declare (type spg-ppu p) (type u8 pal-p))
  (dev-reset p)
  (setf (sppu-tve-ctrl p)   (if (/= pal-p 0) 3 1)
        (sppu-tve-chroma p) 0
        (sppu-tve-sync p)   0
        (sppu-fb-ctrl p)    1
        (sppu-fb-addr p)    #x80C00000
        (sppu-fb-stride p)  640
        (sppu-width p)      320
        (sppu-height p)     240
        (sppu-scanline p)   0
        (sppu-line-cmp p)   0
        (sppu-irq-en p)     0
        (sppu-irq-sts p)    0
        (sppu-flip-cnt p)   0
        (sppu-ppu-ctrl p)   0
        (sppu-backdrop p)   0)
  (dotimes (i 2)
    (setf (aref (sppu-bg-ctrl p) i)  0
          (aref (sppu-bg-base p) i)  0
          (aref (sppu-bg-tbase p) i) 0
          (aref (sppu-bg-sx p) i)    0
          (aref (sppu-bg-sy p) i)    0))
  (dotimes (i 256)
    (setf (aref (sppu-palette p) i)  0
          (aref (sppu-spr-ctrl p) i) 0
          (aref (sppu-spr-attr p) i) 0))
  (dotimes (i 307200)
    (setf (aref (sppu-frame-buf p) i) 0))
  nil)

;;; ---- Colour conversion helpers ---------------------------------------------

(defun sppu-rgb555-to-rgb888 (c)
  "Convert 16-bit RGB555/ARGB1555 pixel C (bits 14:10 R, 9:5 G, 4:0 B) to #x00RRGGBB."
  (declare (type u16 c))
  (let* ((r5 (ldb (byte 5 10) c))
         (g5 (ldb (byte 5 5) c))
         (b5 (ldb (byte 5 0) c))
         (r8 (logior (ash r5 3) (ash r5 -2)))
         (g8 (logior (ash g5 3) (ash g5 -2)))
         (b8 (logior (ash b5 3) (ash b5 -2))))
    (declare (type u8 r5 g5 b5 r8 g8 b8))
    (logior (ash r8 16) (ash g8 8) b8)))

(defun sppu-rgb565-to-rgb888 (c)
  "Convert 16-bit RGB565 pixel C to #x00RRGGBB."
  (declare (type u16 c))
  (rgb565-to-rgb888 c))

(defun sppu-clamp8 (x)
  (declare (type s32 x))
  (cond ((< x 0) 0)
        ((> x 255) 255)
        (t x)))

(defun sppu-yuv-to-rgb888 (y u v)
  "Convert BT.601 Y, U, V bytes (0..255) to #x00RRGGBB."
  (declare (type u8 y u v))
  (let* ((yy (the s32 y))
         (uu (- (the s32 u) 128))
         (vv (- (the s32 v) 128))
         (r (sppu-clamp8 (+ yy (ash (* 359 vv) -8))))
         (g (sppu-clamp8 (- yy (ash (+ (* 88 uu) (* 183 vv)) -8))))
         (b (sppu-clamp8 (+ yy (ash (* 454 uu) -8)))))
    (declare (type s32 yy uu vv r g b))
    (logior (ash (logand r #xFF) 16)
            (ash (logand g #xFF) 8)
            (logand b #xFF))))

;;; ---- Accessors & Frame Helpers ---------------------------------------------

(defun sppu-fb-fmt (p)      (declare (type spg-ppu p)) (ldb (byte 3 1) (sppu-fb-ctrl p)))
(defun sppu-fb-enable (p)   (declare (type spg-ppu p)) (logand (sppu-fb-ctrl p) 1))
(defun sppu-pal-mode-p (p)  (declare (type spg-ppu p)) (if (logbitp 1 (sppu-tve-ctrl p)) 1 0))
(defun sppu-bg-en (p idx)   (declare (type spg-ppu p) (type u32 idx))
  (if (and (logbitp 0 (sppu-ppu-ctrl p)) (logbitp (+ 1 (logand idx 1)) (sppu-ppu-ctrl p))) 1 0))
(defun sppu-spr-en (p)      (declare (type spg-ppu p))
  (if (and (logbitp 0 (sppu-ppu-ctrl p)) (logbitp 3 (sppu-ppu-ctrl p))) 1 0))
(defun sppu-bg-scroll-x (p idx) (declare (type spg-ppu p) (type u32 idx)) (aref (sppu-bg-sx p) (logand idx 1)))
(defun sppu-bg-scroll-y (p idx) (declare (type spg-ppu p) (type u32 idx)) (aref (sppu-bg-sy p) (logand idx 1)))

(defun sppu-set-scanline (p line)
  (declare (type spg-ppu p) (type u32 line))
  (setf (sppu-scanline p) line)
  (when (= line (sppu-line-cmp p))
    (setf (sppu-irq-sts p) (logior (sppu-irq-sts p) 2))
    (sppu-sync-irq p))
  nil)

(defun sppu-vblank-pulse (p)
  (declare (type spg-ppu p))
  (setf (sppu-irq-sts p) (logior (sppu-irq-sts p) 1))
  (sppu-sync-irq p)
  nil)

(defun sppu-begin-frame (p)
  "Clear active frame buffer to PPU backdrop colour."
  (declare (type spg-ppu p))
  (let* ((w (sppu-width p))
         (h (sppu-height p))
         (n (* w h))
         (bg (sppu-rgb555-to-rgb888 (logand (sppu-backdrop p) #x7FFF))))
    (declare (type u32 w h n bg))
    (dotimes (i n)
      (setf (aref (sppu-frame-buf p) i) bg)))
  nil)

(defun sppu-put-pixel (p x y rgb)
  (declare (type spg-ppu p) (type u32 x y rgb))
  (let ((w (sppu-width p)) (h (sppu-height p)))
    (declare (type u32 w h))
    (when (and (< x w) (< y h))
      (setf (aref (sppu-frame-buf p) (+ (* y w) x)) rgb)))
  nil)

(defun sppu-pixel (p x y)
  (declare (type spg-ppu p) (type u32 x y))
  (let ((w (sppu-width p)) (h (sppu-height p)))
    (declare (type u32 w h))
    (if (and (< x w) (< y h))
        (aref (sppu-frame-buf p) (+ (* y w) x))
        0)))

;;; ---- Register Window 1: TV Encoder (0x08030000, 64 KiB) --------------------

(defdevice spg-tve-regs :size #x10000 :width 32 :lanes t :state (spg-ppu p :declared t)
  :rest (dev-read p off)
  :rest-write ((dev-store p off v mask)))

(defdevreg spg-tve-regs tve-ctrl #x0000 :place (sppu-tve-ctrl p) :reset 1
  :write ((if (logbitp 2 (sppu-tve-ctrl p))
              (setf (sppu-width p) 640 (sppu-height p) 480)
              (setf (sppu-width p) 320 (sppu-height p) 240))))
(defdevreg spg-tve-regs tve-chroma #x0004 :place (sppu-tve-chroma p) :reset 0)
(defdevreg spg-tve-regs tve-sync   #x0008 :place (sppu-tve-sync p) :reset 0)
(defdevreg spg-tve-regs tve-status #x000C :access :ro :moves t
  :read (logior (if (>= (sppu-scanline p) (sppu-height p)) 1 0)
                (ash (sppu-scanline p) 16)))

(define-device-access spg-tve-regs :read stve-read :write stve-write :reset stve-reg-reset)

;;; ---- Register Window 2: LCD / Framebuffer Controller (0x08040000, 64 KiB) --

(defdevice spg-lcd-regs :size #x10000 :width 32 :lanes t :state (spg-ppu p :declared t)
  :rest (dev-read p off)
  :rest-write ((dev-store p off v mask)))

(defdevreg spg-lcd-regs fb-ctrl   #x0000 :place (sppu-fb-ctrl p) :reset 1
  :write ((when (logbitp 4 (sppu-fb-ctrl p))
            (setf (sppu-width p) 640 (sppu-height p) 480))))
(defdevreg spg-lcd-regs fb-addr   #x0004 :place (sppu-fb-addr p) :reset #x80C00000)
(defdevreg spg-lcd-regs fb-stride #x0008 :place (sppu-fb-stride p) :reset 640)
(defdevreg spg-lcd-regs fb-width  #x000C :place (sppu-width p) :reset 320
  :write ((setf (sppu-width p) (max 1 (min +spg-max-w+ (sppu-width p))))))
(defdevreg spg-lcd-regs fb-height #x0010 :place (sppu-height p) :reset 240
  :write ((setf (sppu-height p) (max 1 (min +spg-max-h+ (sppu-height p))))))
(defdevreg spg-lcd-regs fb-flip   #x0014 :keep 0 :read (wrap 32 (sppu-flip-cnt p))
  :write ((setf (sppu-flip-cnt p) (wrap 64 (+ (sppu-flip-cnt p) 1)))))
(defdevreg spg-lcd-regs scanline  #x0018 :access :ro :moves t :read (sppu-scanline p))
(defdevreg spg-lcd-regs line-cmp  #x001C :place (sppu-line-cmp p) :reset 0)
(defdevreg spg-lcd-regs irq-en    #x0020 :place (sppu-irq-en p) :reset 0 :write ((sppu-sync-irq p)))
(defdevreg spg-lcd-regs irq-sts   #x0024 :place (sppu-irq-sts p) :reset 0
  :fields ((sts 0 32 :w1c))
  :write ((sppu-sync-irq p)))

(define-device-access spg-lcd-regs :read slcd-read :write slcd-write :reset slcd-reg-reset)

;;; ---- Register Window 3: PPU Tile & Sprite Engine (0x08000000, 64 KiB) ------

(defdevice spg-ppu-regs :size #x10000 :width 32 :lanes t :state (spg-ppu p :declared t)
  :rest (dev-read p off)
  :rest-write ((dev-store p off v mask)))

(defdevreg spg-ppu-regs ppu-ctrl #x0000 :place (sppu-ppu-ctrl p) :reset 0)
(defdevreg spg-ppu-regs backdrop #x0004 :place (sppu-backdrop p) :reset 0)

;; 2 scrolling BG layers at +0010h..+004Fh (0x20 stride per layer) *(unverified offsets)*
(defdevreg spg-ppu-regs bg-ctrl  (#x0010 :count 2 :stride #x0020) :place (aref (sppu-bg-ctrl p) i))
(defdevreg spg-ppu-regs bg-base  (#x0014 :count 2 :stride #x0020) :place (aref (sppu-bg-base p) i))
(defdevreg spg-ppu-regs bg-tbase (#x0018 :count 2 :stride #x0020) :place (aref (sppu-bg-tbase p) i))
(defdevreg spg-ppu-regs bg-sx    (#x001C :count 2 :stride #x0020) :place (aref (sppu-bg-sx p) i))
(defdevreg spg-ppu-regs bg-sy    (#x0020 :count 2 :stride #x0020) :place (aref (sppu-bg-sy p) i))

;; 256-entry palette RAM at +0400h..+07FFh *(unverified offsets)*
(defdevreg spg-ppu-regs pal-ram  (#x0400 :count 256 :stride 4) :place (aref (sppu-palette p) i))

;; 256 sprites (512 words) at +1000h..+17FFh: even word = control, odd word = attributes [MAME]
(defdevreg spg-ppu-regs spr-ram  (#x1000 :count 512 :stride 4) :keep 0
  :read (if (= (logand i 1) 0)
            (aref (sppu-spr-ctrl p) (ash i -1))
            (aref (sppu-spr-attr p) (ash i -1)))
  :write ((let ((idx (ash i -1)))
            (declare (type u32 idx))
            (if (= (logand i 1) 0)
                (setf (aref (sppu-spr-ctrl p) idx) (dev-merge (aref (sppu-spr-ctrl p) idx) v mask))
                (setf (aref (sppu-spr-attr p) idx) (dev-merge (aref (sppu-spr-attr p) idx) v mask))))))

(define-device-access spg-ppu-regs :read sppu-read :write sppu-write :reset sppu-reg-reset)
