;;;; ppu.lisp - Bandai WonderSwan ASWAN / SPHINX PPU (224x144 mono & 4096-colour 4bpp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts [MAME src/mame/bandai/wswan_v.cpp]:
;;;;   - 224x144 LCD (horizontal or 90-deg CCW vertical orientation)
;;;;   - Mono (WS): 8-shade greyscale LUT (1Ch-1Fh), 16 4-colour palettes (20h-3Fh), 2bpp planar tiles
;;;;   - Color (WSC/SwanCrystal, DISP_MODE 60h): 16x16 12-bit RGB444 palettes in IRAM FE00h-FFFFh,
;;;;     2bpp planar, 4bpp planar (bit 6=1, bit 5=0), and 4bpp packed chunky (bit 6=1, bit 5=1)
;;;;   - 2 scrolling 32x32 tilemaps (SCR1/SCR2) with SCR2 inside/outside window
;;;;   - 128 hardware sprites (SPR_BASE/FIRST/COUNT) with front/behind SCR2 priority & SPR window

(in-package :sys.wswan)

;;; ---- PPU Registers (I/O ports 00h-3Fh, 60h) ----------------------------------------------------

(declaim (type u8 *disp-ctrl* *bg-color* *line-cmp* *spr-base* *spr-first* *spr-count*
               *map-base* *scr2-wx0* *scr2-wy0* *scr2-wx1* *scr2-wy1*
               *spr-wx0* *spr-wy0* *spr-wx1* *spr-wy1*
               *scr1-x* *scr1-y* *scr2-x* *scr2-y*
               *lcd-ctrl* *lcd-icons* *lcd-vtotal* *lcd-vsync* *disp-mode*)
         (type (simple-array u8 (4)) *mono-pool*)
         (type (simple-array u8 (32)) *mono-pal*)
         (type (simple-array u32 (224)) *line-rgb*)
         (type (simple-array u8 (224)) *line-scr2-opaque*))

(defparameter *disp-ctrl* 0)
(defparameter *bg-color* 0)
(defparameter *line-cmp* 0)
(defparameter *spr-base* 0)
(defparameter *spr-first* 0)
(defparameter *spr-count* 0)
(defparameter *map-base* 0)
(defparameter *scr2-wx0* 0) (defparameter *scr2-wy0* 0) (defparameter *scr2-wx1* 0) (defparameter *scr2-wy1* 0)
(defparameter *spr-wx0* 0)  (defparameter *spr-wy0* 0)  (defparameter *spr-wx1* 0)  (defparameter *spr-wy1* 0)
(defparameter *scr1-x* 0)   (defparameter *scr1-y* 0)   (defparameter *scr2-x* 0)   (defparameter *scr2-y* 0)
(defparameter *lcd-ctrl* 1)
(defparameter *lcd-icons* 0)
(defparameter *lcd-vtotal* 158)
(defparameter *lcd-vsync* 155)
(defparameter *disp-mode* 0)            ; WSC 60h: bit 7=color, bit 6=4bpp, bit 5=packed
(defparameter *mono-pool* (make-array 4 :element-type 'u8 :initial-contents '(#x20 #x64 #xA8 #xFC)))
(defparameter *mono-pal* (make-array 32 :element-type 'u8 :initial-element 0))
(defparameter *line-rgb* (make-array 224 :element-type 'u32 :initial-element 0))
(defparameter *line-scr2-opaque* (make-array 224 :element-type 'u8 :initial-element 0))

(defun ppu-reset ()
  (setq *disp-ctrl* 0 *bg-color* 0 *line-cmp* 0 *spr-base* 0 *spr-first* 0 *spr-count* 0
        *map-base* 0 *scr2-wx0* 0 *scr2-wy0* 0 *scr2-wx1* 0 *scr2-wy1* 0
        *spr-wx0* 0 *spr-wy0* 0 *spr-wx1* 0 *spr-wy1* 0
        *scr1-x* 0 *scr1-y* 0 *scr2-x* 0 *scr2-y* 0
        *lcd-ctrl* 1 *lcd-icons* 0 *lcd-vtotal* 158 *lcd-vsync* 155 *disp-mode* 0)
  (setf (aref *mono-pool* 0) #x20 (aref *mono-pool* 1) #x64
        (aref *mono-pool* 2) #xA8 (aref *mono-pool* 3) #xFC)
  (dotimes (i 32) (setf (aref *mono-pal* i) 0))
  (dotimes (i (* +ws-w+ +ws-h+))
    (mem-write 32 (+ +screen+ (* i 4)) #xE8E8D8 :le))
  nil)

;;; ---- Colour & Tile Pixel Decoding --------------------------------------------------------------

(defun ppu-color-mode-p ()
  (and (= (machine-model-value wswan :color) 1) (logbitp 7 *disp-mode*)))

(defun ppu-4bpp-p ()
  (and (ppu-color-mode-p) (logbitp 6 *disp-mode*)))

(defun ppu-packed-p ()
  (and (ppu-4bpp-p) (logbitp 5 *disp-mode*)))

(defun ppu-rgb444-to-888 (rgb12)
  "Expand 12-bit WonderSwan Color 0RGB444 entry to 24-bit RGB888."
  (declare (type u16 rgb12))
  (let* ((r (logand (ash rgb12 -8) #x0F))
         (g (logand (ash rgb12 -4) #x0F))
         (b (logand rgb12 #x0F)))
    (declare (type u8 r g b))
    (logior (ash (logior (ash r 4) r) 16)
            (ash (logior (ash g 4) g) 8)
            (logior (ash b 4) b))))

(defun ppu-mono-shade-rgb (shade3)
  "Map 3-bit shade index (0..7) through 8-shade LUT (1Ch-1Fh) to RGB888 greyscale [MAME]."
  (declare (type u8 shade3))
  (let* ((b (aref *mono-pool* (ash shade3 -1)))
         (dark (if (= (logand shade3 1) 0) (logand b #x0F) (ash b -4)))
         (lum (wrap 8 (* (- 15 dark) 17))))
    (declare (type u8 b dark lum))
    (logior (ash lum 16) (ash lum 8) lum)))

(defun ppu-palette-rgb (pal idx)
  "Resolve palette PAL (0..15) and colour index IDX (0..15) to RGB888."
  (declare (type u8 pal idx))
  (if (ppu-color-mode-p)
      (let* ((ea (+ +iram+ #xFE00 (* pal 32) (* idx 2)))
             (w (logior (mem-read 8 ea) (ash (mem-read 8 (+ ea 1)) 8))))
        (declare (type u32 ea) (type u16 w))
        (ppu-rgb444-to-888 w))
      (let* ((p2 (+ (* (logand pal #x0F) 2) (ash (logand idx 3) -1)))
             (pb (aref *mono-pal* p2))
             (shade (logand (if (= (logand idx 1) 0) pb (ash pb -4)) 7)))
        (declare (type u8 p2 pb shade))
        (ppu-mono-shade-rgb shade))))

(defun ppu-tile-pixel (tile bank tx ty)
  "Decode one pixel (0..15) from TILE (0..511), BANK (0/1), local coords (TX, TY in 0..7)."
  (declare (type u16 tile) (type u8 bank tx ty))
  (cond
    ((ppu-packed-p)
     ;; 4bpp packed chunky: 32 bytes/tile, 4 bytes/row, high nibble = left pixel [MAME wswan_v.cpp]
     (let* ((base (if (= bank 0) #x4000 #x8000))
            (addr (+ +iram+ base (* tile 32) (* ty 4) (ash tx -1)))
            (b (mem-read 8 addr)))
       (declare (type u32 base addr) (type u8 b))
       (if (= (logand tx 1) 0) (ash b -4) (logand b #x0F))))
    ((ppu-4bpp-p)
     ;; 4bpp planar: 32 bytes/tile, 4 bitplane bytes/row, MSB = pixel 0
     (let* ((base (if (= bank 0) #x4000 #x8000))
            (addr (+ +iram+ base (* tile 32) (* ty 4)))
            (bit (- 7 tx))
            (p0 (bit-at (mem-read 8 addr) bit))
            (p1 (bit-at (mem-read 8 (+ addr 1)) bit))
            (p2 (bit-at (mem-read 8 (+ addr 2)) bit))
            (p3 (bit-at (mem-read 8 (+ addr 3)) bit)))
       (declare (type u32 base addr) (type u8 bit p0 p1 p2 p3))
       (logior p0 (ash p1 1) (ash p2 2) (ash p3 3))))
    (t
     ;; 2bpp planar: 16 bytes/tile, 2 bitplane bytes/row, MSB = pixel 0
     (let* ((base (if (and (ppu-color-mode-p) (= bank 1)) #x4000 #x2000))
            (addr (+ +iram+ base (* tile 16) (* ty 2)))
            (bit (- 7 tx))
            (p0 (bit-at (mem-read 8 addr) bit))
            (p1 (bit-at (mem-read 8 (+ addr 1)) bit)))
       (declare (type u32 base addr) (type u8 bit p0 p1))
       (logior p0 (ash p1 1))))))

(defun ppu-in-win-p (x y x0 y0 x1 y1)
  (declare (type u8 x y x0 y0 x1 y1))
  (and (>= x x0) (<= x x1) (>= y y0) (<= y y1)))

(defun ppu-pixel-opaque-p (pal ci)
  "true when colour index CI in palette PAL is opaque: in 2bpp, palettes 0..3 & 8..11 have opaque colour 0;
   palettes 4..7 & 12..15 (bit 2 set) and all 4bpp palettes treat colour 0 as transparent [MESEN]"
  (declare (type u8 pal ci))
  (or (/= ci 0) (and (not (ppu-4bpp-p)) (not (logbitp 2 pal)))))

;;; ---- Scanline Renderer (SCR1, SCR2 + Window, 128 Sprites / 32-per-line + Priority/Window) ------

(defun ppu-render-bg (y map-addr sx sy is-scr2)
  "Composite 32x32 tilemap layer (SCR1 or SCR2) onto *LINE-RGB* for scanline Y."
  (declare (type u8 y sx sy is-scr2) (type u32 map-addr))
  (let* ((py (wrap 8 (+ y sy)))
         (row (ash py -3))
         (ty-raw (logand py 7))
         (win-en (and (= is-scr2 1) (logbitp 4 *disp-ctrl*)))
         (win-out (logbitp 5 *disp-ctrl*))
         (color-p (ppu-color-mode-p)))
    (declare (type u8 py row ty-raw))
    (dotimes (x +ws-w+)
      (let ((draw-p t))
        (when win-en
          (let ((in (ppu-in-win-p x y *scr2-wx0* *scr2-wy0* *scr2-wx1* *scr2-wy1*)))
            (setq draw-p (if win-out (not in) in))))
        (when draw-p
          (let* ((px (wrap 8 (+ x sx)))
                 (col (ash px -3))
                 (tx-raw (logand px 7))
                 (ea (+ +iram+ (logand (+ map-addr (* (+ (* row 32) col) 2)) #xFFFF)))
                 (attr (logior (mem-read 8 ea) (ash (mem-read 8 (+ ea 1)) 8)))
                 (tile (logand attr #x01FF))
                 (pal (logand (ash attr -9) #x0F))
                 (bank (if color-p (logand (ash attr -13) 1) 0))
                 (tx (if (logbitp 14 attr) (- 7 tx-raw) tx-raw))
                 (ty (if (logbitp 15 attr) (- 7 ty-raw) ty-raw))
                 (ci (ppu-tile-pixel tile bank tx ty)))
            (declare (type u8 px col tx-raw pal bank tx ty ci) (type u32 ea) (type u16 attr tile))
            (when (ppu-pixel-opaque-p pal ci)
              (setf (aref *line-rgb* x) (ppu-palette-rgb pal ci))
              (when (= is-scr2 1) (setf (aref *line-scr2-opaque* x) 1))))))))
  nil)

(defun ppu-render-sprites (y)
  "Composite up to 32 hardware sprites on scanline Y (from up to 128 in OAM) with front-to-back priority,
   2bpp palette 8..11 opaque colour 0, and sprite window clipping [MESEN; MAME wswan_v.cpp]."
  (declare (type u8 y))
  (let* ((cnt (min 128 *spr-count*))
         (sbase (ash (logand *spr-base* (if (= (machine-model-value wswan :color) 1) #x3F #x1F)) 9))
         (swin-en (logbitp 3 *disp-ctrl*))
         (n-found 0)
         (spr-list (make-array 32 :element-type 'u8 :initial-element 0))
         (spr-hit (make-array 224 :element-type 'u8 :initial-element 0))
         (spr-front (make-array 224 :element-type 'u8 :initial-element 0))
         (spr-rgb (make-array 224 :element-type 'u32 :initial-element 0)))
    (declare (type u32 cnt sbase) (type u8 n-found))
    ;; Scan forward from *SPR-FIRST* and collect at most 32 sprites covering scanline Y [MESEN]
    (dotimes (k cnt)
      (let* ((idx (logand (+ *spr-first* k) #x7F))
             (ea (+ +iram+ (logand (+ sbase (* idx 4)) #xFFFF)))
             (sy (mem-read 8 (+ ea 2))))
        (declare (type u32 idx ea) (type u8 sy))
        (when (< (wrap 8 (- y sy)) 8)
          (setf (aref spr-list n-found) (logand idx #x7F))
          (setq n-found (+ n-found 1))
          (when (= n-found 32) (return)))))
    ;; Resolve front-to-back so the highest-priority sprite pixel decides both colour and SCR2 priority [MESEN]
    (dotimes (m n-found)
      (let* ((idx (aref spr-list m))
             (ea (+ +iram+ (logand (+ sbase (* (the u32 idx) 4)) #xFFFF)))
             (attr (logior (mem-read 8 ea) (ash (mem-read 8 (+ ea 1)) 8)))
             (sy (mem-read 8 (+ ea 2)))
             (sx (mem-read 8 (+ ea 3)))
             (dy (wrap 8 (- y sy)))
             (tile (logand attr #x01FF))
             (pal (logior 8 (logand (ash attr -9) 7)))
             (clip-out (logbitp 12 attr))
             (in-front (if (logbitp 13 attr) 1 0))
             (hflip (logbitp 14 attr))
             (vflip (logbitp 15 attr))
             (ty (if vflip (- 7 dy) dy)))
        (declare (type u8 idx sy sx dy pal in-front ty) (type u32 ea) (type u16 attr tile))
        (dotimes (dx 8)
          (let ((x (wrap 8 (+ sx dx))))
            (declare (type u8 x))
            (when (and (< x +ws-w+) (= (aref spr-hit x) 0))
              (let ((win-ok t))
                (when swin-en
                  (let ((in (ppu-in-win-p x y *spr-wx0* *spr-wy0* *spr-wx1* *spr-wy1*)))
                    (setq win-ok (if clip-out (not in) in))))
                (when win-ok
                  (let* ((tx (if hflip (- 7 dx) dx))
                         (ci (ppu-tile-pixel tile 0 tx ty)))
                    (declare (type u8 tx ci))
                    (when (ppu-pixel-opaque-p pal ci)
                      (setf (aref spr-hit x) 1
                            (aref spr-front x) in-front
                            (aref spr-rgb x) (ppu-palette-rgb pal ci)))))))))))
    (dotimes (x +ws-w+)
      (when (and (= (aref spr-hit x) 1)
                 (or (= (aref spr-front x) 1) (= (aref *line-scr2-opaque* x) 0)))
        (setf (aref *line-rgb* x) (aref spr-rgb x)))))
  nil)

(defun ppu-render-line (y)
  "Render visible scanline Y (0..143) into +screen+ (supporting horizontal & vertical orientation)."
  (declare (type u8 y))
  (let ((bg-rgb (if (logbitp 0 *lcd-ctrl*)
                    (if (ppu-color-mode-p)
                        (ppu-palette-rgb (ash *bg-color* -4) (logand *bg-color* #x0F))
                        (ppu-mono-shade-rgb (logand *bg-color* 7)))
                    #xE8E8D8)))
    (declare (type u32 bg-rgb))
    (dotimes (x +ws-w+)
      (setf (aref *line-rgb* x) bg-rgb
            (aref *line-scr2-opaque* x) 0))
    (when (logbitp 0 *lcd-ctrl*)
      (when (logbitp 0 *disp-ctrl*)
        (ppu-render-bg y (ash (logand *map-base* #x0F) 11) *scr1-x* *scr1-y* 0))
      (when (logbitp 1 *disp-ctrl*)
        (ppu-render-bg y (ash (logand (ash *map-base* -4) #x0F) 11) *scr2-x* *scr2-y* 1))
      (when (logbitp 2 *disp-ctrl*)
        (ppu-render-sprites y)))
    ;; Write scanline to framebuffer (rotate 90 deg CCW when *WS-VERTICAL* = 1)
    (if (= *ws-vertical* 0)
        (let ((row-off (* y +ws-w+)))
          (declare (type u32 row-off))
          (dotimes (x +ws-w+)
            (mem-write 32 (+ +screen+ (* 4 (+ row-off x))) (aref *line-rgb* x) :le)))
        (dotimes (x +ws-w+)
          (let ((dx y)
                (dy (- (- +ws-w+ 1) x)))
            (declare (type u32 dx dy))
            (mem-write 32 (+ +screen+ (* 4 (+ dx (* dy +ws-h+)))) (aref *line-rgb* x) :le)))))
  nil)
