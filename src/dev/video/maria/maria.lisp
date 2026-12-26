;;;; maria.lisp - Atari MARIA (GCC1702B) display-list GPU: DLL/DL, 160A/B & 320A/B/C/D, Kangaroo, Holey DMA, DLI, 256-colour palettes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware description from [A7800-SG] (Atari 7800 Software Guide), [MARIA-SPEC]
;;;; (GCC1702B MARIA-2 Specification), and [MAME] (src/mame/atari/maria.cpp).
;;;;
;;;; Register window (0020h..003Fh, 32 bytes):
;;;;   00h BACKGRND, 01h-03h P0C1-P0C3, 04h WSYNC, 05h-07h P1C1-P1C3,
;;;;   08h MSTAT (bit 7=VBlank), 09h-0Bh P2C1-P2C3, 0Ch DPPH, 0Dh-0Fh P3C1-P3C3,
;;;;   10h DPPL, 11h-13h P4C1-P4C3, 14h CHBASE, 15h-17h P5C1-P5C3,
;;;;   18h OFFSET, 19h-1Bh P6C1-P6C3, 1Ch CTRL, 1Dh-1Fh P7C1-P7C3.
;;;;
;;;; INPTCTRL (write-only at 0000h..001Fh until bit 0 locks it):
;;;;   Bit 0: Lock INPTCTRL (irreversible until reset)
;;;;   Bit 1: 1 = 7800 MARIA mode, 0 = 2600 TIA compat mode
;;;;   Bit 2: 0 = BIOS ROM mapped, 1 = Cartridge ROM mapped
;;;;   Bit 3: 1 = Enable TIA registers in 7800 mode

(in-package :dev.video.maria)

(defconstant +maria-w+ 320)
(defconstant +maria-h+ 240)

;;; ---- Host bus read hook (machine defines this) --------------------------------------------------

(declaim (notinline maria-bus-read8))
(defun maria-bus-read8 (addr)
  (declare (type u16 addr) (ignore addr))
  #xFF)

;;; ---- 256-colour NTSC and PAL MARIA palettes (16 hues x 16 luminances, 16.16 fixed-point) --------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +mp-one+ 65536)
  (defconstant +mp-2pi+ 411775)
  (defconstant +mp-qtr+ 102943)

  (defun mp-sin-raw (x)
    (declare (type u64 x))
    (let* ((x2 (ash (* x x) -16))
           (x3 (ash (* x x2) -16))
           (x5 (ash (* x3 x2) -16))
           (x7 (ash (* x5 x2) -16)))
      (- (+ x (- (floor x3 6) (floor x5 120))) (floor x7 5040))))

  (defun mp-cos-raw (x)
    (declare (type u64 x))
    (let* ((x2 (ash (* x x) -16))
           (x4 (ash (* x2 x2) -16))
           (x6 (ash (* x4 x2) -16)))
      (- (+ +mp-one+ (- (floor x2 2) (floor x4 24))) (floor x6 720))))

  (defun mp-sincos (a)
    (let ((x (mod a +mp-2pi+)))
      (cond ((< x +mp-qtr+) (cons (mp-sin-raw x) (mp-cos-raw x)))
            ((< x (* 2 +mp-qtr+))
             (let ((y (- x +mp-qtr+))) (cons (mp-cos-raw y) (- (mp-sin-raw y)))))
            ((< x (* 3 +mp-qtr+))
             (let ((y (- x (* 2 +mp-qtr+)))) (cons (- (mp-sin-raw y)) (- (mp-cos-raw y)))))
            (t
             (let ((y (- x (* 3 +mp-qtr+)))) (cons (- (mp-cos-raw y)) (mp-sin-raw y)))))))

  (defun mp-clip (n) (max 0 (min +mp-one+ n)))
  (defun mp-byte (n) (floor (+ (* n 255) 32768) +mp-one+))

  (defun mp-entry (h l pal-p)
    "MARIA 8-bit colour (HHHH LLLL) -> #x00RRGGBB [A7800-SG] [MAME maria.cpp *(unverified)*]"
    (let* ((y (floor (* +mp-one+ l) 15))
           ;; NTSC: hue 1..15 spaced by 25.7 deg from 180 deg; PAL phase-shifted 1 step
           (eh (if (and pal-p (/= h 0)) (+ 1 (mod (+ h 13) 15)) h))
           (sat (if (= eh 0) 0 (floor (* 2800 65536) 10000)))
           (ang (if (= eh 0) 0 (- (ash +mp-2pi+ -1) (* (- eh 1) (floor +mp-2pi+ 15)))))
           (sc (mp-sincos ang))
           (u (ash (* sat (cdr sc)) -16))
           (v (ash (* sat (car sc)) -16))
           (r (mp-byte (mp-clip (+ y (floor (* 1140 v) 1000)))))
           (g (mp-byte (mp-clip (- y (floor (* 3947 u) 10000) (floor (* 5808 v) 10000)))))
           (b (mp-byte (mp-clip (+ y (floor (* 2033 u) 1000))))))
      (logior (ash r 16) (ash g 8) b)))

  (defun mp-build (pal-p)
    (let ((tbl (make-array 256 :element-type 'u32 :initial-element 0)))
      (dotimes (h 16)
        (dotimes (l 16)
          (setf (aref tbl (logior (ash h 4) l)) (mp-entry h l pal-p))))
      tbl))

  (defparameter *maria-pal-ntsc* (mp-build nil))
  (defparameter *maria-pal-pal*  (mp-build t)))

(declaim (type (simple-array u32 (256)) *maria-pal-ntsc* *maria-pal-pal*))

;;; ---- MARIA register & DLL state -----------------------------------------------------------------

(declaim (type (simple-array u8 (32)) *maria-pal*)
         (type u8 *maria-backgrnd* *maria-ctrl* *maria-mstat* *maria-dpph* *maria-dppl*
                  *maria-chbase* *maria-offset* *maria-inptctrl* *maria-wsync*
                  *maria-dli-nmi* *maria-zone-off* *maria-zone-h8* *maria-zone-h16*
                  *maria-zone-dli* *maria-dll-active*)
         (type u16 *maria-dll-pc* *maria-dl-addr* *maria-dma-mcycles*)
         (type (simple-array u8 (320)) *maria-linebuf*)
         (type (simple-array u32 (76800)) *maria-fb*))

;; Palette storage: 8 palettes x 4 entries (index 0 = BACKGRND, 1..3 = PxC1..PxC3)
(defparameter *maria-pal*      (make-array 32 :element-type 'u8 :initial-element 0))
(defparameter *maria-backgrnd* 0)
(defparameter *maria-ctrl*     0)
(defparameter *maria-mstat*    #x80)
(defparameter *maria-dpph*     0)
(defparameter *maria-dppl*     0)
(defparameter *maria-chbase*   0)
(defparameter *maria-offset*   0)
(defparameter *maria-inptctrl* 0)
(defparameter *maria-wsync*    0)
(defparameter *maria-dli-nmi*  0)
(defparameter *maria-dma-mcycles* 0)

(defparameter *maria-dll-pc*     0)
(defparameter *maria-dl-addr*    0)
(defparameter *maria-zone-off*   0)
(defparameter *maria-zone-h8*    0)
(defparameter *maria-zone-h16*   0)
(defparameter *maria-zone-dli*   0)
(defparameter *maria-dll-active* 0)

(defparameter *maria-linebuf* (make-array 320   :element-type 'u8  :initial-element 0))
(defparameter *maria-fb*      (make-array 76800 :element-type 'u32 :initial-element 0))

;;; ---- Declarative MARIA register file (DEFDEVICE + Lisp macro for P0..P7) ------------------------

(defmacro def-maria-pal-regs ()
  "declare MARIA palette registers P0C1..P7C3 at offsets (4*p + 1 .. 4*p + 3)"
  `(progn
     ,@(loop for p from 0 below 8
             collect `(defdevreg maria-reg ,(intern (format nil "P~DC" p) :dev.video.maria)
                        (,(+ (* p 4) 1) :count 3)
                        :place (aref *maria-pal* (+ ,(* p 4) 1 i))))))

(defdevice maria-reg :size #x20 :width 8 :rest #x00)
(defdevreg maria-reg backgrnd #x00 :place *maria-backgrnd*)
(defdevreg maria-reg wsync    #x04 :access :wo :keep 0 :write ((setq *maria-wsync* 1)))
(defdevreg maria-reg mstat    #x08 :access :ro :moves t :read *maria-mstat*)
(defdevreg maria-reg dpph     #x0C :place *maria-dpph*)
(defdevreg maria-reg dppl     #x10 :place *maria-dppl*)
(defdevreg maria-reg chbase   #x14 :place *maria-chbase*)
(defdevreg maria-reg offset   #x18 :place *maria-offset*)
(defdevreg maria-reg ctrl     #x1C :place *maria-ctrl*)
(def-maria-pal-regs)
(define-device-access maria-reg :read maria-read :write maria-write)

;;; ---- INPTCTRL lock register & helpers -----------------------------------------------------------

(defun maria-locked-p ()
  "1 once INPTCTRL bit 0 has been written to lock mode/BIOS selection"
  (if (logbitp 0 *maria-inptctrl*) 1 0))

(defun maria-7800-mode-p ()
  "1 when INPTCTRL bit 1 selects Atari 7800 MARIA mode (0 = 2600 compat)"
  (if (logbitp 1 *maria-inptctrl*) 1 0))

(defun maria-bios-enabled-p ()
  "1 when INPTCTRL bit 2 = 0 (BIOS ROM mapped at F000h/C000h..FFFFh)"
  (if (not (logbitp 2 *maria-inptctrl*)) 1 0))

(defun maria-tia-enabled-p ()
  "1 when INPTCTRL bit 3 enables TIA registers"
  (if (logbitp 3 *maria-inptctrl*) 1 0))

(defun maria-inptctrl-write (v)
  "write INPTCTRL (0000h..001Fh) while unlocked (bit 0 = 0); once bit 0 is set, stays locked"
  (declare (type u8 v))
  (when (= (maria-locked-p) 0)
    (setq *maria-inptctrl* v))
  nil)

(defun maria-set-vblank (v)
  (declare (type u8 v))
  (setq *maria-mstat* (if (/= v 0) #x80 #x00))
  nil)

(defun maria-reset ()
  "reset MARIA registers, INPTCTRL lock, DLL state, and framebuffer"
  (dotimes (i 32) (setf (aref *maria-pal* i) 0))
  (setq *maria-backgrnd* 0 *maria-ctrl* 0 *maria-mstat* #x80
        *maria-dpph* 0 *maria-dppl* 0 *maria-chbase* 0 *maria-offset* 0
        *maria-inptctrl* 0 *maria-wsync* 0 *maria-dli-nmi* 0 *maria-dma-mcycles* 0
        *maria-dll-pc* 0 *maria-dl-addr* 0 *maria-zone-off* 0
        *maria-zone-h8* 0 *maria-zone-h16* 0 *maria-zone-dli* 0 *maria-dll-active* 0)
  (dotimes (i 320) (setf (aref *maria-linebuf* i) 0))
  (dotimes (i 76800) (setf (aref *maria-fb* i) 0))
  nil)

(defun maria-color-rgb (col pal-p)
  "convert MARIA 8-bit colour index COL to #x00RRGGBB, applying CTRL bit 7 Color Kill"
  (declare (type u8 col pal-p))
  (let ((c (if (logbitp 7 *maria-ctrl*) (logand col #x0F) col)))
    (declare (type u8 c))
    (if (/= pal-p 0) (aref *maria-pal-pal* c) (aref *maria-pal-ntsc* c))))

;;; ---- Holey DMA & pixel plot helpers -------------------------------------------------------------

(defun maria-holey-p (addr)
  "1 when ADDR hits an 8K or 16K DMA hole in the current DLL zone [A7800-SG] [MAME maria.cpp]"
  (declare (type u32 addr))
  (if (or (>= addr #x10000)
          (and (= *maria-zone-h8* 1) (= (logand addr #x9000) #x9000))
          (and (= *maria-zone-h16* 1) (= (logand addr #xA000) #xA000)))
      1 0))

(defun maria-read-gfx (addr)
  "fetch graphic byte at ADDR with Holey DMA check (returns 0 on hole)"
  (declare (type u32 addr))
  (if (= (maria-holey-p addr) 1)
      0
      (maria-bus-read8 (wrap 16 addr))))

(defun maria-pal-color (pal idx)
  "palette PAL (0..7) colour IDX (0..3): 0 = BACKGRND, 1..3 = P[pal]C[idx]"
  (declare (type u8 pal idx))
  (if (= idx 0)
      *maria-backgrnd*
      (aref *maria-pal* (+ (ash (logand pal 7) 2) (logand idx 3)))))

(defun maria-plot1 (x pal idx km)
  "plot 1 hires pixel at X (0..319); transparent if IDX=0 and Kangaroo Mode KM=0"
  (declare (type u32 x) (type u8 pal idx km))
  (when (< x +maria-w+)
    (when (or (/= idx 0) (= km 1))
      (setf (aref *maria-linebuf* x) (maria-pal-color pal idx))))
  nil)

(defun maria-plot2 (x pal idx km)
  "plot 1 lores (160-mode) pixel as 2 hires pixels at X, X+1"
  (declare (type u32 x) (type u8 pal idx km))
  (when (or (/= idx 0) (= km 1))
    (let ((c (maria-pal-color pal idx)))
      (declare (type u8 c))
      (when (< x +maria-w+) (setf (aref *maria-linebuf* x) c))
      (when (< (+ x 1) +maria-w+) (setf (aref *maria-linebuf* (+ x 1)) c))))
  nil)

(defun maria-draw-byte (x b pal rm wm km)
  "decode graphic byte B at hires position X according to RM (CTRL[1:0]), WM (5-byte bit 7), KM (Kangaroo)"
  (declare (type u32 x) (type u8 b pal rm wm km))
  (cond
    ;; 160A: RM=00, WM=0 -> 4 pixels x 2bpp (8 hires dots)
    ((and (= rm 0) (= wm 0))
     (maria-plot2 x       pal (logand (ash b -6) 3) km)
     (maria-plot2 (+ x 2) pal (logand (ash b -4) 3) km)
     (maria-plot2 (+ x 4) pal (logand (ash b -2) 3) km)
     (maria-plot2 (+ x 6) pal (logand b 3) km)
     8)
    ;; 160B: RM=00, WM=1 -> 2 pixels x 4bpp (4 hires dots)
    ((and (= rm 0) (= wm 1))
     (let ((p0 (logior (logand pal 4) (logand (ash b -2) 3)))
           (c0 (logand (ash b -6) 3))
           (p1 (logior (logand pal 4) (logand b 3)))
           (c1 (logand (ash b -4) 3)))
       (declare (type u8 p0 c0 p1 c1))
       (maria-plot2 x       p0 c0 km)
       (maria-plot2 (+ x 2) p1 c1 km))
     4)
    ;; 320A: RM=11, WM=0 -> 8 pixels x 1bpp using P[pal]C2 (8 hires dots)
    ((and (= rm 3) (= wm 0))
     (dotimes (k 8)
       (let ((lit (ldb (byte 1 (- 7 k)) b)))
         (declare (type u8 lit))
         (maria-plot1 (+ x k) pal (if (= lit 1) 2 0) km)))
     8)
    ;; 320B: RM=10, WM=1 -> 4 pixels x 2bpp split nibbles (4 hires dots; pair transparency rule when KM=0)
    ((and (= rm 2) (= wm 1))
     (let* ((c0 (logior (ash (ldb (byte 1 7) b) 1) (ldb (byte 1 3) b)))
            (c1 (logior (ash (ldb (byte 1 6) b) 1) (ldb (byte 1 2) b)))
            (c2 (logior (ash (ldb (byte 1 5) b) 1) (ldb (byte 1 1) b)))
            (c3 (logior (ash (ldb (byte 1 4) b) 1) (ldb (byte 1 0) b)))
            (k01 (if (or (= km 1) (/= c0 0) (/= c1 0)) 1 0))
            (k23 (if (or (= km 1) (/= c2 0) (/= c3 0)) 1 0)))
       (declare (type u8 c0 c1 c2 c3 k01 k23))
       (maria-plot1 x       pal c0 k01)
       (maria-plot1 (+ x 1) pal c1 k01)
       (maria-plot1 (+ x 2) pal c2 k23)
       (maria-plot1 (+ x 3) pal c3 k23))
     4)
    ;; 320C: RM=11, WM=1 -> 4 pixels x 1bpp + 2-px palette select using P[p]C2 (4 hires dots)
    ((and (= rm 3) (= wm 1))
     (let* ((p0 (logior (logand pal 4) (logand (ash b -2) 3)))
            (p1 (logior (logand pal 4) (logand b 3)))
            (b0 (ldb (byte 1 7) b)) (b1 (ldb (byte 1 6) b))
            (b2 (ldb (byte 1 5) b)) (b3 (ldb (byte 1 4) b))
            (k01 (if (or (= km 1) (/= b0 0) (/= b1 0)) 1 0))
            (k23 (if (or (= km 1) (/= b2 0) (/= b3 0)) 1 0)))
       (declare (type u8 p0 p1 b0 b1 b2 b3 k01 k23))
       (maria-plot1 x       p0 (if (= b0 1) 2 0) k01)
       (maria-plot1 (+ x 1) p0 (if (= b1 1) 2 0) k01)
       (maria-plot1 (+ x 2) p1 (if (= b2 1) 2 0) k23)
       (maria-plot1 (+ x 3) p1 (if (= b3 1) 2 0) k23))
     4)
    ;; 320D: RM=10, WM=0 -> 8 pixels x 1bpp combined with pal bits 1:0 in palette (pal & 4) (8 hires dots)
    ((and (= rm 2) (= wm 0))
     (let ((pbase (logand pal 4))
           (pe (logand (ash pal -1) 1))
           (po (logand pal 1)))
       (declare (type u8 pbase pe po))
       (dotimes (k 8)
         (let* ((bit (ldb (byte 1 (- 7 k)) b))
                (idx (logior (ash bit 1) (if (= (logand k 1) 0) pe po))))
           (declare (type u8 bit idx))
           (maria-plot1 (+ x k) pbase idx km))))
     8)
    (t 8)))

;;; ---- DLL + Display List execution & DMA cycle accounting ----------------------------------------

(defun maria-load-dll-entry ()
  "fetch 3-byte DLL entry at *MARIA-DLL-PC* and advance *MARIA-DLL-PC* by 3"
  (let ((b0 (maria-bus-read8 *maria-dll-pc*))
        (b1 (maria-bus-read8 (wrap 16 (+ *maria-dll-pc* 1))))
        (b2 (maria-bus-read8 (wrap 16 (+ *maria-dll-pc* 2)))))
    (declare (type u8 b0 b1 b2))
    (setq *maria-dll-pc* (wrap 16 (+ *maria-dll-pc* 3))
          *maria-zone-dli* (if (logbitp 7 b0) 1 0)
          *maria-zone-h16* (if (logbitp 6 b0) 1 0)
          *maria-zone-h8*  (if (logbitp 5 b0) 1 0)
          *maria-zone-off* (logand b0 #x0F)
          *maria-dl-addr*  (logior (ash b1 8) b2)))
  nil)

(defun maria-frame-start ()
  "initialize DLL pointer at the start of active display (end of VBlank)"
  (setq *maria-dll-pc* (logior (ash *maria-dpph* 8) *maria-dppl*)
        *maria-dli-nmi* 0
        *maria-dll-active* 0)
  (when (= (logand *maria-ctrl* #x60) #x40)
    (maria-load-dll-entry)
    (setq *maria-dll-active* 1))
  nil)

(defun maria-step-scanline (y pal-p)
  "render one visible MARIA scanline Y (0..239), return stolen 7.16 MHz MARIA DMA cycles,
   and set *MARIA-DLI-NMI* if the upcoming DLL zone has bit 7 (DLI) set [A7800-SG] [MAME]"
  (declare (type u32 y) (type u8 pal-p))
  (setq *maria-dli-nmi* 0 *maria-dma-mcycles* 0)
  (let* ((dma-on (if (= (logand *maria-ctrl* #x60) #x40) 1 0))
         (rm (logand *maria-ctrl* 3))
         (km (if (logbitp 2 *maria-ctrl*) 1 0))
         (cw (if (logbitp 4 *maria-ctrl*) 1 0))
         (bc (if (logbitp 3 *maria-ctrl*) 1 0))
         (bg (if (= dma-on 1) *maria-backgrnd* (if (= bc 1) *maria-backgrnd* 0))))
    (declare (type u8 dma-on rm km cw bc bg))
    (dotimes (x +maria-w+) (setf (aref *maria-linebuf* x) bg))
    (when (and (= dma-on 1) (= *maria-dll-active* 1))
      (let ((mcyc 18) ; DMA startup + shutdown overhead [MARIA-SPEC]
            (dl *maria-dl-addr*)
            (objs 0))
        (declare (type u16 mcyc dl) (type u8 objs))
        ;; Walk Display List headers until End-of-DL or DMA budget exhausted (~408 MARIA cycles)
        (loop while (and (< objs 64) (< mcyc 408)) do
          (setq objs (+ objs 1))
          (let ((b0 (maria-bus-read8 dl))
                (b1 (maria-bus-read8 (wrap 16 (+ dl 1)))))
            (declare (type u8 b0 b1))
            ;; End of Display List: bit 6 = 0 and bits 4:0 = 0
            (when (= (logand b1 #x5F) 0) (return))
            (let ((addr-lo b0) (addr-hi 0) (pal 0) (w 0) (hpos 0) (wm 0) (ind 0))
              (declare (type u8 addr-lo addr-hi pal w hpos wm ind))
              (if (/= (logand b1 #x1F) 0)
                  ;; 4-byte standard header
                  (progn
                    (setq pal (ash b1 -5)
                          w (- 32 (logand b1 #x1F))
                          addr-hi (maria-bus-read8 (wrap 16 (+ dl 2)))
                          hpos (maria-bus-read8 (wrap 16 (+ dl 3)))
                          dl (wrap 16 (+ dl 4))
                          mcyc (+ mcyc 8)))
                  ;; 5-byte extended header (bit 6 = 1, bits 4:0 = 0)
                  (let ((b2 (maria-bus-read8 (wrap 16 (+ dl 2))))
                        (b3 (maria-bus-read8 (wrap 16 (+ dl 3))))
                        (b4 (maria-bus-read8 (wrap 16 (+ dl 4)))))
                    (declare (type u8 b2 b3 b4))
                    (setq wm (if (logbitp 7 b1) 1 0)
                          ind (if (logbitp 5 b1) 1 0)
                          addr-hi b2
                          pal (ash b3 -5)
                          w (- 32 (logand b3 #x1F))
                          hpos b4
                          dl (wrap 16 (+ dl 5))
                          mcyc (+ mcyc 10))))
              ;; Render W bytes starting at hires X = hpos * 2 (wraps around 512 hires clocks)
              (let ((cur-x (ash (the u32 hpos) 1)))
                (declare (type u32 cur-x))
                (if (= ind 0)
                    ;; Direct bitmap mode
                    (let ((gbase (+ (ash (+ (the u32 addr-hi) *maria-zone-off*) 8) addr-lo)))
                      (declare (type u32 gbase))
                      (dotimes (i w)
                        (when (>= mcyc 408) (return))
                        (let* ((gbyte (maria-read-gfx (+ gbase i)))
                               (adv (maria-draw-byte (logand cur-x #x1FF) gbyte pal rm wm km)))
                          (declare (type u8 gbyte) (type u32 adv))
                          (setq cur-x (+ cur-x adv) mcyc (+ mcyc 3)))))
                    ;; Indirect (character) mode: fetch char code, then 1 (CW=1) or 2 (CW=0) glyph bytes
                    (let ((gpage (ash (+ (the u32 *maria-chbase*) *maria-zone-off*) 8))
                          (cbase (logior (ash (the u32 addr-hi) 8) addr-lo)))
                      (declare (type u32 gpage cbase))
                      (dotimes (i w)
                        (when (>= mcyc 408) (return))
                        (let ((ch (maria-bus-read8 (wrap 16 (+ cbase i)))))
                          (declare (type u8 ch))
                          (setq mcyc (+ mcyc 3))
                          (let* ((g0 (maria-read-gfx (+ gpage ch)))
                                 (adv0 (maria-draw-byte (logand cur-x #x1FF) g0 pal rm wm km)))
                            (declare (type u8 g0) (type u32 adv0))
                            (setq cur-x (+ cur-x adv0) mcyc (+ mcyc 3))
                            (when (and (= cw 0) (< mcyc 408))
                              (let* ((g1 (maria-read-gfx (+ gpage (wrap 8 (+ ch 1)))))
                                     (adv1 (maria-draw-byte (logand cur-x #x1FF) g1 pal rm wm km)))
                                (declare (type u8 g1) (type u32 adv1))
                                (setq cur-x (+ cur-x adv1) mcyc (+ mcyc 3)))))))))))))
        ;; Step zone line counter; at 0 advance to next DLL entry and fire DLI if its bit 7 is set
        (if (= *maria-zone-off* 0)
            (progn
              (maria-load-dll-entry)
              (setq mcyc (+ mcyc 12))
              (when (= *maria-zone-dli* 1)
                (setq *maria-dli-nmi* 1)))
            (setq *maria-zone-off* (- *maria-zone-off* 1)))
        (setq *maria-dma-mcycles* (min mcyc 408))))
    ;; Convert line buffer to RGB24 in *MARIA-FB*
    (when (< y +maria-h+)
      (let ((row-off (* y +maria-w+)))
        (declare (type u32 row-off))
        (dotimes (x +maria-w+)
          (setf (aref *maria-fb* (+ row-off x))
                (maria-color-rgb (aref *maria-linebuf* x) pal-p))))))
  *maria-dma-mcycles*)

(defun maria-pixel (x y)
  (declare (type u32 x y))
  (if (and (< x +maria-w+) (< y +maria-h+))
      (aref *maria-fb* (+ (* y +maria-w+) x))
      0))
