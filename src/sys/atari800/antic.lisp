;;;; antic.lisp - Atari 800 ANTIC (Modes 2-F, H/V scroll, DLI, WSYNC) & GTIA (PMG, priority, collisions, GTIA 9/10/11).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware description from [ATARI-HM] (Atari 400/800 Hardware Manual, ANTIC & GTIA sections)
;;;; and [MAME] (src/devices/video/antic.cpp, gtia.cpp).
;;;;
;;;; ANTIC Display List modes 2..F, fine horizontal (HSCROL) and vertical (VSCROL) scrolling,
;;;; per-scanline DLI NMI (bit 7 of IR on last scanline of mode line), VBI NMI (scanline 248),
;;;; WSYNC CPU halt, and Player-Missile Graphics (PMG) single/double-line DMA.
;;;; GTIA priority encoder (PRIOR bits 3:0, 5th player bit 4, multi-colour players bit 5,
;;;; GTIA 9/10/11 modes bits 7:6) and all 16 collision latches (M0PF..P3PL, cleared by HITCLR).

(in-package :sys.atari800)

;;; ---- GTIA & ANTIC register state ----------------------------------------------------------------

(declaim (type (simple-array u8 (4)) *gtia-colpm* *gtia-colpf* *gtia-hposp* *gtia-hposm*
               *gtia-sizep* *gtia-grafp* *gtia-trig* *gtia-trig-lat*
               *gtia-m-pf* *gtia-p-pf* *gtia-m-pl* *gtia-p-pl*)
         (type u8 *gtia-colbk* *gtia-prior* *gtia-gractl* *gtia-consol*
                  *gtia-sizem* *gtia-grafm* *gtia-vdelay* *gtia-consol-in*)
         (type u8 *antic-dmactl* *antic-chactl* *antic-hscrol* *antic-vscrol*
                  *antic-pmbase* *antic-chbase* *antic-nmien* *antic-nmist*
                  *antic-penh* *antic-penv*)
         (type u16 *antic-dlist* *dl-pc* *dl-msc*)
         (type u8 *dl-ir* *dl-row* *dl-end-row* *dl-vscrol-on* *dl-jvb* *dl-fetch-next* *antic-any-ext*)
         (type (simple-array u32 (61440)) *antic-fb*)
         (type (simple-array u8 (192)) *antic-line-ext*)
         (type (simple-array u8 (320)) *pf-code* *pf-color*))

(defparameter *gtia-colpm*    (make-array 4 :element-type 'u8 :initial-element 0))
(defparameter *gtia-colpf*    (make-array 4 :element-type 'u8 :initial-element 0))
(defparameter *gtia-hposp*    (make-array 4 :element-type 'u8 :initial-element 0))
(defparameter *gtia-hposm*    (make-array 4 :element-type 'u8 :initial-element 0))
(defparameter *gtia-sizep*    (make-array 4 :element-type 'u8 :initial-element 0))
(defparameter *gtia-grafp*    (make-array 4 :element-type 'u8 :initial-element 0))
(defparameter *gtia-trig*     (make-array 4 :element-type 'u8 :initial-element 1))
(defparameter *gtia-trig-lat* (make-array 4 :element-type 'u8 :initial-element 1))
(defparameter *gtia-m-pf*     (make-array 4 :element-type 'u8 :initial-element 0))
(defparameter *gtia-p-pf*     (make-array 4 :element-type 'u8 :initial-element 0))
(defparameter *gtia-m-pl*     (make-array 4 :element-type 'u8 :initial-element 0))
(defparameter *gtia-p-pl*     (make-array 4 :element-type 'u8 :initial-element 0))

(defparameter *gtia-colbk* 0)
(defparameter *gtia-prior* 0)
(defparameter *gtia-gractl* 0)
(defparameter *gtia-consol* #x07)
(defparameter *gtia-consol-in* #x07)
(defparameter *gtia-sizem* 0)
(defparameter *gtia-grafm* 0)
(defparameter *gtia-vdelay* 0)

(defparameter *antic-dmactl* #x22)
(defparameter *antic-chactl* 0)
(defparameter *antic-dlist* 0)
(defparameter *antic-hscrol* 0)
(defparameter *antic-vscrol* 0)
(defparameter *antic-pmbase* 0)
(defparameter *antic-chbase* #xE0)
(defparameter *antic-nmien* 0)
(defparameter *antic-nmist* #x1F)
(defparameter *antic-penh* 0)
(defparameter *antic-penv* 0)

;; Live Display List state stepped per scanline
(defparameter *dl-pc* 0)
(defparameter *dl-msc* 0)
(defparameter *dl-ir* 0)
(defparameter *dl-row* 0)
(defparameter *dl-end-row* 0)
(defparameter *dl-vscrol-on* 0)
(defparameter *dl-jvb* 0)
(defparameter *dl-fetch-next* 1)
(defparameter *antic-any-ext* 0)

;; Full-fidelity 320x192 RGB24 framebuffer for extended modes / PMG / GTIA 9-11 / DLI splits
(defparameter *antic-fb* (make-array 61440 :element-type 'u32 :initial-element 0))
(defparameter *antic-line-ext* (make-array 192 :element-type 'u8 :initial-element 0))
(defparameter *pf-code* (make-array 320 :element-type 'u8 :initial-element 0))
(defparameter *pf-color* (make-array 320 :element-type 'u8 :initial-element 0))
(define-run-variables *antic-fb* *antic-line-ext* *pf-code* *pf-color*)

;;; ---- GTIA 128-colour NTSC / PAL palette ---------------------------------------------------------

;; 16 Atari NTSC base hues (R, G, B weights scaled by luminance 0..7)
(declaim (type (simple-array u8 (16)) *hue-r* *hue-g* *hue-b* *pal-hue-map*))
(defparameter *hue-r* (make-array 16 :element-type 'u8 :initial-contents
  '(128 160 192 224 240 208 144  80  48  32  32  48  80 128 160 192)))
(defparameter *hue-g* (make-array 16 :element-type 'u8 :initial-contents
  '(128 144 128  96  64  48  48  64  96 144 176 192 192 176 160 144)))
(defparameter *hue-b* (make-array 16 :element-type 'u8 :initial-contents
  '(128  48  32  32  64 128 192 240 240 208 144  80  48  32  32  48)))
;; PAL GTIA hue remapping (phase-shifted by ~1 hue relative to NTSC [MAME] gtia.cpp *(unverified)*)
(defparameter *pal-hue-map* (make-array 16 :element-type 'u8 :initial-contents
  '(0 15 1 2 3 4 5 6 7 8 9 10 11 12 13 14)))

(defun gtia-color-rgb (col)
  "convert Atari GTIA 8-bit color (HHHH LLL0) to 24-bit RGB"
  (declare (type u8 col))
  (let* ((raw-hue (ash col -4))
         (hue (if (= (a8-pal-p) 1) (aref *pal-hue-map* raw-hue) raw-hue))
         (lum (logand (ash col -1) 7))
         (scale (+ (* (the u32 lum) 32) 24)))
    (declare (type u8 raw-hue hue lum) (type u32 scale))
    (if (and (= hue 0) (= lum 0))
        0
        (let* ((r (min 255 (ash (* (aref *hue-r* hue) scale) -7)))
               (g (min 255 (ash (* (aref *hue-g* hue) scale) -7)))
               (b (min 255 (ash (* (aref *hue-b* hue) scale) -7))))
          (declare (type u32 r g b))
          (logior (ash r 16) (ash g 8) b)))))

(defun gtia-color-rgb16 (col)
  "convert GTIA 8-bit color using all 4 luminance bits (for GTIA Mode 9 16-shade output)"
  (declare (type u8 col))
  (let* ((raw-hue (ash col -4))
         (hue (if (= (a8-pal-p) 1) (aref *pal-hue-map* raw-hue) raw-hue))
         (lum (logand col #x0F))
         (scale (+ (* (the u32 lum) 16) 16)))
    (declare (type u8 raw-hue hue lum) (type u32 scale))
    (if (and (= hue 0) (= lum 0))
        0
        (let* ((r (min 255 (ash (* (aref *hue-r* hue) scale) -7)))
               (g (min 255 (ash (* (aref *hue-g* hue) scale) -7)))
               (b (min 255 (ash (* (aref *hue-b* hue) scale) -7))))
          (declare (type u32 r g b))
          (logior (ash r 16) (ash g 8) b)))))

;;; ---- GTIA and ANTIC declarative register files (DEFDEVICE) --------------------------------------

(defun gtia-clear-collisions ()
  "HITCLR: clear all 16 GTIA collision registers"
  (dotimes (i 4)
    (setf (aref *gtia-m-pf* i) 0 (aref *gtia-p-pf* i) 0
          (aref *gtia-m-pl* i) 0 (aref *gtia-p-pl* i) 0))
  nil)

(defun gtia-set-trig (idx val)
  "set joystick trigger IDX (0..3) input pin (1=released, 0=pressed); latches low if GRACTL bit 2 set"
  (declare (type u8 idx val))
  (let ((i (logand idx 3))
        (v (if (/= val 0) 1 0)))
    (declare (type u8 i v))
    (setf (aref *gtia-trig* i) v)
    (when (and (logbitp 2 *gtia-gractl*) (= v 0))
      (setf (aref *gtia-trig-lat* i) 0)))
  nil)

(defun gtia-read-trig (i)
  (declare (type u8 i))
  (if (logbitp 2 *gtia-gractl*) (aref *gtia-trig-lat* i) (aref *gtia-trig* i)))

(defun gtia-write-gractl (v)
  (declare (type u8 v))
  (when (and (logbitp 2 *gtia-gractl*) (not (logbitp 2 v)))
    (dotimes (i 4) (setf (aref *gtia-trig-lat* i) (aref *gtia-trig* i))))
  (when (and (not (logbitp 2 *gtia-gractl*)) (logbitp 2 v))
    (dotimes (i 4) (setf (aref *gtia-trig-lat* i) (aref *gtia-trig* i))))
  (setq *gtia-gractl* v)
  nil)

(defdevice gtia-r :size #x20 :width 8 :rest #x0F)
;; Read registers (00h..1Fh)
(defdevreg gtia-r mpf   (#x00 :count 4) :access :ro :read (aref *gtia-m-pf* i))
(defdevreg gtia-r ppf   (#x04 :count 4) :access :ro :read (aref *gtia-p-pf* i))
(defdevreg gtia-r mpl   (#x08 :count 4) :access :ro :read (aref *gtia-m-pl* i))
(defdevreg gtia-r ppl   (#x0C :count 4) :access :ro :read (aref *gtia-p-pl* i))
(defdevreg gtia-r trig  (#x10 :count 4) :access :ro :read (gtia-read-trig i))
(defdevreg gtia-r pal   #x14 :access :ro :read (a8-pal-reg))
(defdevreg gtia-r conrd #x1F :access :ro :read (logand *gtia-consol-in* (logxor (logand *gtia-consol* 7) 7)))
(define-device-access gtia-r :read gtia-read)

(defdevice gtia-w :size #x20 :width 8)
;; Write registers (00h..1Fh)
(defdevreg gtia-w hposp  (#x00 :count 4) :access :wo :place (aref *gtia-hposp* i))
(defdevreg gtia-w hposm  (#x04 :count 4) :access :wo :place (aref *gtia-hposm* i))
(defdevreg gtia-w sizep  (#x08 :count 4) :access :wo :place (aref *gtia-sizep* i))
(defdevreg gtia-w sizem  #x0C :access :wo :place *gtia-sizem*)
(defdevreg gtia-w grafp  (#x0D :count 4) :access :wo :place (aref *gtia-grafp* i))
(defdevreg gtia-w grafm  #x11 :access :wo :place *gtia-grafm*)
(defdevreg gtia-w colpm  (#x12 :count 4) :access :wo :place (aref *gtia-colpm* i))
(defdevreg gtia-w colpf  (#x16 :count 4) :access :wo :place (aref *gtia-colpf* i))
(defdevreg gtia-w colbk  #x1A :access :wo :place *gtia-colbk*)
(defdevreg gtia-w prior  #x1B :access :wo :place *gtia-prior*)
(defdevreg gtia-w vdelay #x1C :access :wo :place *gtia-vdelay*)
(defdevreg gtia-w gractl #x1D :access :wo :keep 0 :write ((gtia-write-gractl v)))
(defdevreg gtia-w hitclr #x1E :access :wo :keep 0 :write ((gtia-clear-collisions)))
(defdevreg gtia-w consol #x1F :access :wo :place *gtia-consol*)
(define-device-access gtia-w :write gtia-write)

(defdevice antic-dev :size #x10 :width 8 :rest #xFF)
;; Read registers
(defdevreg antic-dev vcount #x0B :access :ro :moves t :read (logand (ash *scanline* -1) #xFF))
(defdevreg antic-dev penh   #x0C :access :ro :place *antic-penh*)
(defdevreg antic-dev penv   #x0D :access :ro :place *antic-penv*)
(defdevreg antic-dev nmist  #x0F :access :ro :read (logior (logand *antic-nmist* #xE0) #x1F))
;; Write registers
(defdevreg antic-dev dmactl #x00 :access :wo :place *antic-dmactl*)
(defdevreg antic-dev chactl #x01 :access :wo :place *antic-chactl*)
(defdevreg antic-dev dlistl #x02 :access :wo :keep 0
  :write ((setq *antic-dlist* (logior (logand *antic-dlist* #xFF00) v))))
(defdevreg antic-dev dlisth #x03 :access :wo :keep 0
  :write ((setq *antic-dlist* (logior (logand *antic-dlist* #x00FF) (ash v 8)))))
(defdevreg antic-dev hscrol #x04 :access :wo :keep #x0F :place *antic-hscrol*)
(defdevreg antic-dev vscrol #x05 :access :wo :keep #x0F :place *antic-vscrol*)
(defdevreg antic-dev pmbase #x07 :access :wo :place *antic-pmbase*)
(defdevreg antic-dev chbase #x09 :access :wo :place *antic-chbase*)
(defdevreg antic-dev wsync  #x0A :access :wo :keep 0
  :write ((setq *wsync* 1) (setf (m6502-rdy *cpu*) 0)))
(defdevreg antic-dev nmien  #x0E :access :wo :place *antic-nmien*)
(defdevreg antic-dev nmires #x0F :access :wo :keep 0
  :write ((setq *antic-nmist* #x1F)))
(define-device-access antic-dev :read antic-read :write antic-write)

;;; ---- ISA.ANTIC:PICTURE fast path (kept intact for atari800_graph & simple modes) ----------------

(declaim (type (simple-array u16 (8)) *antic-line-regs*))
(defparameter *antic-line-regs* (make-array 8 :element-type 'u16 :initial-element 0))
(define-run-variables *antic-line-regs*)

(define-layer-rows antic isa.antic:picture
  (ram i (mem-read 8 (+ +ram+ i)))
  (r i (aref *antic-line-regs* i))
  (colours i (gtia-color-rgb (logand (ash i 1) #xFF)) :still 0))

(defun antic-emit-line (y mode msc row)
  "record one scanline Y of simple ANTIC output onto ISA.ANTIC:PICTURE"
  (declare (type u32 y) (type u16 mode msc row))
  (when (< y +screen-h+)
    (setf (aref *antic-line-ext* y) 0
          (aref *antic-line-regs* 0) mode
          (aref *antic-line-regs* 1) msc
          (aref *antic-line-regs* 2) row
          (aref *antic-line-regs* 3) (ash (logand *antic-chbase* #xFC) 8)
          (aref *antic-line-regs* 4) (ash *gtia-colbk* -1)
          (aref *antic-line-regs* 5) (ash (aref *gtia-colpf* 0) -1)
          (aref *antic-line-regs* 6) (ash (aref *gtia-colpf* 1) -1)
          (aref *antic-line-regs* 7) (ash (aref *gtia-colpf* 2) -1))
    (antic-line y))
  nil)

;;; ---- ANTIC mode parameters & helper tables ------------------------------------------------------

(defun antic-mode-height (mode)
  "scanline height of ANTIC mode (2..F); 1 for unknown"
  (declare (type u8 mode))
  (case mode
    ((2 4 6 8) 8)
    (3 10)
    ((5 7) 16)
    ((9 #xA) 4)
    ((#xB #xD) 2)
    (t 1)))

(defun antic-mode-bytes (mode hscroll-p)
  "bytes fetched per mode line for normal/narrow/wide DMACTL width + HSCROL expansion"
  (declare (type u8 mode hscroll-p))
  (let* ((wmode (logand *antic-dmactl* 3))
         (eff (if (and (= hscroll-p 1) (< wmode 3) (> wmode 0)) (+ wmode 1) wmode))
         (base (case mode
                 ((8 9) 8)
                 ((6 7 #xA #xB #xC) 16)
                 (t 32))))
    (declare (type u8 wmode eff) (type u16 base))
    (case eff
      (0 0)
      (1 base)
      (2 (+ base (ash base -2)))
      (t (+ base (ash base -1))))))

(defun antic-ram-byte (addr)
  (declare (type u16 addr))
  (mem-read 8 (+ +ram+ addr)))

(defun antic-pmg-active-p ()
  "1 if any Player/Missile graphics are enabled or non-zero on this line"
  (if (or (/= (logand *antic-dmactl* #x0C) 0)
          (/= (logand *gtia-gractl* #x03) 0)
          (/= *gtia-grafm* 0)
          (/= (aref *gtia-grafp* 0) 0)
          (/= (aref *gtia-grafp* 1) 0)
          (/= (aref *gtia-grafp* 2) 0)
          (/= (aref *gtia-grafp* 3) 0))
      1 0))

;;; ---- PMG DMA fetch & pixel evaluation -----------------------------------------------------------

(defun antic-pmg-dma (y)
  "fetch Player-Missile Graphics DMA for visible line Y (hardware scanline Y+32)"
  (declare (type u32 y))
  (let* ((sl (+ y 32))
         (single (if (logbitp 4 *antic-dmactl*) 1 0))
         (odd (logand sl 1)))
    (declare (type u32 sl) (type u8 single odd))
    ;; Missile DMA (DMACTL bit 2 & GRACTL bit 0)
    (when (and (logbitp 2 *antic-dmactl*) (logbitp 0 *gtia-gractl*))
      (let* ((addr (if (= single 1)
                       (wrap 16 (+ (ash (logand *antic-pmbase* #xF8) 8) #x300 sl))
                       (wrap 16 (+ (ash (logand *antic-pmbase* #xFC) 8) #x180 (ash sl -1)))))
             (b (antic-ram-byte addr)))
        (declare (type u16 addr) (type u8 b))
        (if (or (= single 1) (= odd 1) (= (logand *gtia-vdelay* #x0F) 0))
            (setq *gtia-grafm* b)
            (let ((mask 0))
              (declare (type u8 mask))
              (dotimes (m 4)
                (when (not (logbitp m *gtia-vdelay*))
                  (setq mask (logior mask (ash 3 (* m 2))))))
              (setq *gtia-grafm* (logior (logand *gtia-grafm* (logxor #xFF mask)) (logand b mask)))))))
    ;; Player DMA (DMACTL bit 3 & GRACTL bit 1)
    (when (and (logbitp 3 *antic-dmactl*) (logbitp 1 *gtia-gractl*))
      (dotimes (p 4)
        (when (or (= single 1) (= odd 1) (not (logbitp (+ p 4) *gtia-vdelay*)))
          (let ((addr (if (= single 1)
                          (wrap 16 (+ (ash (logand *antic-pmbase* #xF8) 8) #x400 (ash p 8) sl))
                          (wrap 16 (+ (ash (logand *antic-pmbase* #xFC) 8) #x200 (ash p 7) (ash sl -1))))))
            (declare (type u16 addr))
            (setf (aref *gtia-grafp* p) (antic-ram-byte addr)))))))
  nil)

(defun gtia-size-scale (bits)
  "PM horizontal scale in colour clocks per bit: 00/10 -> 1, 01 -> 2, 11 -> 4"
  (declare (type u8 bits))
  (case (logand bits 3)
    (1 2)
    (3 4)
    (t 1)))

(defun gtia-player-hit (p cc)
  "1 if player P (0..3) has a lit pixel at colour clock CC"
  (declare (type u8 p) (type u32 cc))
  (let ((hp (aref *gtia-hposp* p))
        (gr (aref *gtia-grafp* p)))
    (declare (type u8 hp gr))
    (if (or (= gr 0) (< cc hp))
        0
        (let* ((sc (gtia-size-scale (aref *gtia-sizep* p)))
               (dx (- cc hp))
               (bit (floor dx sc)))
          (declare (type u8 sc) (type u32 dx bit))
          (if (< bit 8) (ldb (byte 1 (- 7 bit)) gr) 0)))))

(defun gtia-missile-hit (m cc)
  "1 if missile M (0..3) has a lit pixel at colour clock CC"
  (declare (type u8 m) (type u32 cc))
  (let ((hm (aref *gtia-hposm* m))
        (gr (logand (ash *gtia-grafm* (- (* m 2))) 3)))
    (declare (type u8 hm gr))
    (if (or (= gr 0) (< cc hm))
        0
        (let* ((sc (gtia-size-scale (logand (ash *gtia-sizem* (- (* m 2))) 3)))
               (dx (- cc hm))
               (bit (floor dx sc)))
          (declare (type u8 sc) (type u32 dx bit))
          (if (< bit 2) (ldb (byte 1 (- 1 bit)) gr) 0)))))

;;; ---- GTIA priority resolver, collision latches & GTIA 9/10/11 compositor ------------------------

(defun gtia-composite-line (y hires-p)
  "combine playfield (*PF-CODE* / *PF-COLOR*) with PMG, update all 16 collision registers,
   resolve PRIOR (bits 3:0 priority, bit 4 5th player, bit 5 multi-colour players,
   bits 7:6 GTIA modes 9/10/11), and write 320 RGB24 pixels to *ANTIC-FB* for line Y"
  (declare (type u32 y) (type u8 hires-p))
  (let* ((row-off (* y +screen-w+))
         (prior *gtia-prior*)
         (pmode (logand prior #x0F))
         (fifth (if (logbitp 4 prior) 1 0))
         (mcol  (if (logbitp 5 prior) 1 0))
         (gmode (ash prior -6))
         (pmg-on (antic-pmg-active-p)))
    (declare (type u32 row-off) (type u8 prior pmode fifth mcol gmode pmg-on))
    ;; GTIA Modes 9/10/11 override hires Mode F / Mode 2 playfield colour (4 hires bits per 2 colour clocks)
    (when (and (= hires-p 1) (/= gmode 0))
      (let ((x 0))
        (declare (type u32 x))
        (loop while (< x +screen-w+) do
          (let ((nib (logior (ash (if (= (aref *pf-code* x) 2) 1 0) 3)
                             (ash (if (= (aref *pf-code* (+ x 1)) 2) 1 0) 2)
                             (ash (if (= (aref *pf-code* (+ x 2)) 2) 1 0) 1)
                             (if (= (aref *pf-code* (+ x 3)) 2) 1 0)))
                (c 0)
                (code 0))
            (declare (type u8 nib c code))
            (cond
              ((= gmode 1) ; GTIA Mode 9: 16 luminances of COLBK hue
               (setq c (logior (logand *gtia-colbk* #xF0) nib) code 0))
              ((= gmode 2) ; GTIA Mode 10: 9 indexed palette registers
               (case nib
                 (0 (setq c (aref *gtia-colpm* 0) code 0))
                 (1 (setq c (aref *gtia-colpm* 1) code 0))
                 (2 (setq c (aref *gtia-colpm* 2) code 0))
                 (3 (setq c (aref *gtia-colpm* 3) code 0))
                 (4 (setq c (aref *gtia-colpf* 0) code 1))
                 (5 (setq c (aref *gtia-colpf* 1) code 2))
                 (6 (setq c (aref *gtia-colpf* 2) code 3))
                 (7 (setq c (aref *gtia-colpf* 3) code 4))
                 (t (setq c *gtia-colbk* code 0))))
              (t           ; GTIA Mode 11: 16 hues at COLBK luminance
               (setq c (if (= nib 0) 0 (logior (ash nib 4) (logand *gtia-colbk* #x0F))) code 0)))
            (dotimes (k 4)
              (setf (aref *pf-code* (+ x k)) code
                    (aref *pf-color* (+ x k)) c)))
          (setq x (+ x 4)))))
    ;; Composite each pixel across 320 hires pixels (colour clock = 48 + x/2)
    (dotimes (x +screen-w+)
      (let* ((cc (+ 48 (ash x -1)))
             (pfc (aref *pf-code* x))
             (pf-col (aref *pf-color* x))
             (p0 0) (p1 0) (p2 0) (p3 0)
             (m0 0) (m1 0) (m2 0) (m3 0))
        (declare (type u32 cc) (type u8 pfc pf-col p0 p1 p2 p3 m0 m1 m2 m3))
        (when (= pmg-on 1)
          (setq p0 (gtia-player-hit 0 cc) p1 (gtia-player-hit 1 cc)
                p2 (gtia-player-hit 2 cc) p3 (gtia-player-hit 3 cc)
                m0 (gtia-missile-hit 0 cc) m1 (gtia-missile-hit 1 cc)
                m2 (gtia-missile-hit 2 cc) m3 (gtia-missile-hit 3 cc))
          ;; Update all 16 collision latches (M0PF..M3PF, P0PF..P3PF, M0PL..M3PL, P0PL..P3PL)
          (let ((pf-bit (if (> pfc 0) (ash 1 (- pfc 1)) 0))
                (pl-mask (logior p0 (ash p1 1) (ash p2 2) (ash p3 3))))
            (declare (type u8 pf-bit pl-mask))
            (when (/= pf-bit 0)
              (when (= m0 1) (setf (aref *gtia-m-pf* 0) (logior (aref *gtia-m-pf* 0) pf-bit)))
              (when (= m1 1) (setf (aref *gtia-m-pf* 1) (logior (aref *gtia-m-pf* 1) pf-bit)))
              (when (= m2 1) (setf (aref *gtia-m-pf* 2) (logior (aref *gtia-m-pf* 2) pf-bit)))
              (when (= m3 1) (setf (aref *gtia-m-pf* 3) (logior (aref *gtia-m-pf* 3) pf-bit)))
              (when (= p0 1) (setf (aref *gtia-p-pf* 0) (logior (aref *gtia-p-pf* 0) pf-bit)))
              (when (= p1 1) (setf (aref *gtia-p-pf* 1) (logior (aref *gtia-p-pf* 1) pf-bit)))
              (when (= p2 1) (setf (aref *gtia-p-pf* 2) (logior (aref *gtia-p-pf* 2) pf-bit)))
              (when (= p3 1) (setf (aref *gtia-p-pf* 3) (logior (aref *gtia-p-pf* 3) pf-bit))))
            (when (/= pl-mask 0)
              (when (= m0 1) (setf (aref *gtia-m-pl* 0) (logior (aref *gtia-m-pl* 0) pl-mask)))
              (when (= m1 1) (setf (aref *gtia-m-pl* 1) (logior (aref *gtia-m-pl* 1) pl-mask)))
              (when (= m2 1) (setf (aref *gtia-m-pl* 2) (logior (aref *gtia-m-pl* 2) pl-mask)))
              (when (= m3 1) (setf (aref *gtia-m-pl* 3) (logior (aref *gtia-m-pl* 3) pl-mask)))
              (when (= p0 1) (setf (aref *gtia-p-pl* 0) (logior (aref *gtia-p-pl* 0) (logand pl-mask #x0E))))
              (when (= p1 1) (setf (aref *gtia-p-pl* 1) (logior (aref *gtia-p-pl* 1) (logand pl-mask #x0D))))
              (when (= p2 1) (setf (aref *gtia-p-pl* 2) (logior (aref *gtia-p-pl* 2) (logand pl-mask #x0B))))
              (when (= p3 1) (setf (aref *gtia-p-pl* 3) (logior (aref *gtia-p-pl* 3) (logand pl-mask #x07)))))))
        ;; Determine effective objects (5th player merges missiles into PF3)
        (let* ((m-any (if (or (= m0 1) (= m1 1) (= m2 1) (= m3 1)) 1 0))
               (pm0 (if (or (= p0 1) (and (= fifth 0) (= m0 1))) 1 0))
               (pm1 (if (or (= p1 1) (and (= fifth 0) (= m1 1))) 1 0))
               (pm2 (if (or (= p2 1) (and (= fifth 0) (= m2 1))) 1 0))
               (pm3 (if (or (= p3 1) (and (= fifth 0) (= m3 1))) 1 0))
               (pf3-hit (if (or (= pfc 4) (and (= fifth 1) (= m-any 1))) 1 0))
               (pf01 (if (or (= pfc 1) (= pfc 2)) 1 0))
               (pf23 (if (or (= pfc 3) (= pf3-hit 1)) 1 0))
               (pf-eff-col (if (and (= fifth 1) (= m-any 1)) (aref *gtia-colpf* 3) pf-col))
               (pm01-on (if (or (= pm0 1) (= pm1 1)) 1 0))
               (pm23-on (if (or (= pm2 1) (= pm3 1)) 1 0))
               (pm01-col (cond ((and (= mcol 1) (= pm0 1) (= pm1 1))
                                (logior (aref *gtia-colpm* 0) (aref *gtia-colpm* 1)))
                               ((= pm0 1) (aref *gtia-colpm* 0))
                               (t (aref *gtia-colpm* 1))))
               (pm23-col (cond ((and (= mcol 1) (= pm2 1) (= pm3 1))
                                (logior (aref *gtia-colpm* 2) (aref *gtia-colpm* 3)))
                               ((= pm2 1) (aref *gtia-colpm* 2))
                               (t (aref *gtia-colpm* 3))))
               (out-col *gtia-colbk*))
          (declare (type u8 m-any pm0 pm1 pm2 pm3 pf3-hit pf01 pf23 pf-eff-col
                         pm01-on pm23-on pm01-col pm23-col out-col))
          (cond
            ((or (= pmode 0) (= pmode 1)) ; PM0-1 > PM2-3 > PF0-3 > BK
             (cond ((= pm01-on 1) (setq out-col pm01-col))
                   ((= pm23-on 1) (setq out-col pm23-col))
                   ((or (= pf01 1) (= pf23 1)) (setq out-col pf-eff-col))
                   (t (setq out-col pf-eff-col))))
            ((= pmode 2)                  ; PM0-1 > PF0-3 > PM2-3 > BK
             (cond ((= pm01-on 1) (setq out-col pm01-col))
                   ((or (= pf01 1) (= pf23 1)) (setq out-col pf-eff-col))
                   ((= pm23-on 1) (setq out-col pm23-col))
                   (t (setq out-col pf-eff-col))))
            ((= pmode 4)                  ; PF0-3 > PM0-1 > PM2-3 > BK
             (cond ((or (= pf01 1) (= pf23 1)) (setq out-col pf-eff-col))
                   ((= pm01-on 1) (setq out-col pm01-col))
                   ((= pm23-on 1) (setq out-col pm23-col))
                   (t (setq out-col pf-eff-col))))
            ((= pmode 8)                  ; PF0-1 > PM0-1 > PM2-3 > PF2-3 > BK
             (cond ((= pf01 1) (setq out-col pf-eff-col))
                   ((= pm01-on 1) (setq out-col pm01-col))
                   ((= pm23-on 1) (setq out-col pm23-col))
                   ((= pf23 1) (setq out-col pf-eff-col))
                   (t (setq out-col pf-eff-col))))
            (t                            ; Conflicting PRIOR bits -> black on overlap [ATARI-HM]
             (setq out-col (if (and (or (= pm01-on 1) (= pm23-on 1)) (or (= pf01 1) (= pf23 1)))
                               0
                               (if (= pm01-on 1) pm01-col
                                   (if (= pm23-on 1) pm23-col pf-eff-col))))))
          (setf (aref *antic-fb* (+ row-off x))
                (if (and (= hires-p 1) (= gmode 1) (= pm01-on 0) (= pm23-on 0))
                    (gtia-color-rgb16 out-col)
                    (gtia-color-rgb out-col)))))))
  nil)

;;; ---- Full ANTIC playfield rasterizer (Modes 2..F + fine H scroll + CHACTL) ----------------------

(defun antic-fill-blank (y)
  (declare (type u32 y))
  (dotimes (x +screen-w+)
    (setf (aref *pf-code* x) 0 (aref *pf-color* x) *gtia-colbk*))
  (gtia-composite-line y 0)
  nil)

(defun antic-render-mode-line (y mode msc row hscroll-p)
  "render one scanline Y of ANTIC mode MODE (2..F) with fine horizontal scroll & CHACTL"
  (declare (type u32 y) (type u8 mode hscroll-p) (type u16 msc row))
  (let* ((wmode (logand *antic-dmactl* 3))
         (hshift (if (= hscroll-p 1) (ash (logand *antic-hscrol* #x0F) 1) 0))
         (chbase (ash (logand *antic-chbase* #xFC) 8))
         (chbase6 (ash (logand *antic-chbase* #xFE) 8))
         (colbk *gtia-colbk*)
         (pf0 (aref *gtia-colpf* 0))
         (pf1 (aref *gtia-colpf* 1))
         (pf2 (aref *gtia-colpf* 2))
         (pf3 (aref *gtia-colpf* 3))
         (hires 0))
    (declare (type u8 wmode colbk pf0 pf1 pf2 pf3 hires) (type u32 hshift) (type u16 chbase chbase6))
    (when (= wmode 0)
      (antic-fill-blank y)
      (return-from antic-render-mode-line nil))
    ;; Clear playfield line to COLBK
    (dotimes (x +screen-w+)
      (setf (aref *pf-code* x) 0 (aref *pf-color* x) colbk))
    (let ((left-pad (if (= wmode 1) 32 0))
          (vis-w (if (= wmode 1) 256 320)))
      (declare (type u32 left-pad vis-w))
      (case mode
        ((2 3) ; 40-char hi-res text (8 lines, or 10 lines with descenders in Mode 3)
         (setq hires 1)
         (let ((fg (logior (logand pf2 #xF0) (logand pf1 #x0E))))
           (declare (type u8 fg))
           (dotimes (sx vis-w)
             (let* ((px (+ sx hshift))
                    (ch (antic-ram-byte (wrap 16 (+ msc (ash px -3)))))
                    (cc (logand ch #x7F))
                    (inv (if (logbitp 7 ch) 1 0))
                    (r-eff (if (logbitp 2 *antic-chactl*) (- 7 (min row 7)) row))
                    (glyph (cond
                             ((= mode 2) (antic-ram-byte (wrap 16 (+ chbase (ash cc 3) r-eff))))
                             ;; Mode 3 descenders: chars 96..127 shift rows 0..1 to rows 8..9
                             ((>= cc 96)
                              (cond ((< row 2) 0)
                                    ((>= row 8) (antic-ram-byte (wrap 16 (+ chbase (ash cc 3) (- row 8)))))
                                    (t (antic-ram-byte (wrap 16 (+ chbase (ash cc 3) row))))))
                             (t (if (>= row 8) 0 (antic-ram-byte (wrap 16 (+ chbase (ash cc 3) row)))))))
                    (b (ldb (byte 1 (- 7 (logand px 7))) glyph))
                    (lit (cond
                           ((and (= inv 1) (logbitp 0 *antic-chactl*)) 0) ; CHACTL bit 0: blank inverse
                           ((and (= inv 1) (logbitp 1 *antic-chactl*)) (logxor b 1))
                           ((= inv 1) (logxor b 1))
                           (t b)))
                    (dx (+ left-pad sx)))
               (declare (type u32 px dx) (type u16 r-eff) (type u8 ch cc inv glyph b lit))
               (setf (aref *pf-code* dx) (if (= lit 1) 2 3)
                     (aref *pf-color* dx) (if (= lit 1) fg pf2))))))
        ((4 5) ; 40-char 5-colour 2-bpp text (160 colour clocks; Mode 5 = 2 lines/row)
         (let ((gr (if (= mode 5) (ash row -1) row)))
           (declare (type u16 gr))
           (when (logbitp 2 *antic-chactl*) (setq gr (- 7 (min gr 7))))
           (dotimes (sx vis-w)
             (let* ((px (+ sx hshift))
                    (ch (antic-ram-byte (wrap 16 (+ msc (ash px -3)))))
                    (cc (logand ch #x7F))
                    (alt (if (logbitp 7 ch) 1 0))
                    (glyph (antic-ram-byte (wrap 16 (+ chbase (ash cc 3) gr))))
                    (ci (logand (ash glyph (- (- 6 (logand px 6)))) 3))
                    (dx (+ left-pad sx)))
               (declare (type u32 px dx) (type u8 ch cc alt glyph ci))
               (case ci
                 (0 (setf (aref *pf-code* dx) 0 (aref *pf-color* dx) colbk))
                 (1 (setf (aref *pf-code* dx) 1 (aref *pf-color* dx) pf0))
                 (2 (setf (aref *pf-code* dx) 2 (aref *pf-color* dx) pf1))
                 (t (setf (aref *pf-code* dx) (if (= alt 1) 4 3)
                          (aref *pf-color* dx) (if (= alt 1) pf3 pf2))))))))
        ((6 7) ; 20-char 4-colour text (Mode 7 = 2 lines/row; 16 hires px per char)
         (let ((gr (if (= mode 7) (ash row -1) row)))
           (declare (type u16 gr))
           (when (logbitp 2 *antic-chactl*) (setq gr (- 7 (min gr 7))))
           (dotimes (sx vis-w)
             (let* ((px (+ sx hshift))
                    (ch (antic-ram-byte (wrap 16 (+ msc (ash px -4)))))
                    (cc (logand ch #x3F))
                    (csel (ash ch -6))
                    (glyph (antic-ram-byte (wrap 16 (+ chbase6 (ash cc 3) gr))))
                    (b (ldb (byte 1 (- 7 (logand (ash px -1) 7))) glyph))
                    (dx (+ left-pad sx)))
               (declare (type u32 px dx) (type u8 ch cc csel glyph b))
               (when (= b 1)
                 (setf (aref *pf-code* dx) (+ csel 1)
                       (aref *pf-color* dx) (aref *gtia-colpf* csel)))))))
        ((8 #xA #xD #xE) ; 2-bpp bitmap modes: 8 (8px/dot), A (4px/dot), D/E (2px/dot)
         (let ((sh (case mode (8 3) (#xA 2) (t 1))))
           (declare (type u8 sh))
           (dotimes (sx vis-w)
             (let* ((px (ash (+ sx hshift) (- sh)))
                    (b (antic-ram-byte (wrap 16 (+ msc (ash px -2)))))
                    (ci (logand (ash b (- (* (- 3 (logand px 3)) 2))) 3))
                    (dx (+ left-pad sx)))
               (declare (type u32 px dx) (type u8 b ci))
               (case ci
                 (0 (setf (aref *pf-code* dx) 0 (aref *pf-color* dx) colbk))
                 (1 (setf (aref *pf-code* dx) 1 (aref *pf-color* dx) pf0))
                 (2 (setf (aref *pf-code* dx) 2 (aref *pf-color* dx) pf1))
                 (t (setf (aref *pf-code* dx) 3 (aref *pf-color* dx) pf2)))))))
        ((9 #xB #xC) ; 1-bpp bitmap modes: 9 (4px/dot), B/C (2px/dot)
         (let ((sh (if (= mode 9) 2 1)))
           (declare (type u8 sh))
           (dotimes (sx vis-w)
             (let* ((px (ash (+ sx hshift) (- sh)))
                    (b (antic-ram-byte (wrap 16 (+ msc (ash px -3)))))
                    (lit (ldb (byte 1 (- 7 (logand px 7))) b))
                    (dx (+ left-pad sx)))
               (declare (type u32 px dx) (type u8 b lit))
               (when (= lit 1)
                 (setf (aref *pf-code* dx) 1 (aref *pf-color* dx) pf0))))))
        (#xF ; 320-pixel 1-bpp hires bitmap (supports GTIA 9/10/11)
         (setq hires 1)
         (let ((fg (logior (logand pf2 #xF0) (logand pf1 #x0E))))
           (declare (type u8 fg))
           (dotimes (sx vis-w)
             (let* ((px (+ sx hshift))
                    (b (antic-ram-byte (wrap 16 (+ msc (ash px -3)))))
                    (lit (ldb (byte 1 (- 7 (logand px 7))) b))
                    (dx (+ left-pad sx)))
               (declare (type u32 px dx) (type u8 b lit))
               (setf (aref *pf-code* dx) (if (= lit 1) 2 3)
                     (aref *pf-color* dx) (if (= lit 1) fg pf2))))))))
    (gtia-composite-line y hires))
  nil)

;;; ---- Live per-scanline Display List engine (VSCROL, HSCROL, DLI NMI, PMG DMA) -------------------

(defun antic-frame-start ()
  "initialize ANTIC Display List state at the start of visible display"
  (setq *dl-pc* *antic-dlist*
        *dl-msc* 0
        *dl-ir* 0
        *dl-row* 0
        *dl-end-row* 0
        *dl-vscrol-on* 0
        *dl-jvb* 0
        *dl-fetch-next* 1
        *antic-any-ext* 0)
  nil)

(defun antic-line-simple-p (mode hscroll-p)
  "1 when scanline MODE can use the fast ISA.ANTIC:PICTURE path identically"
  (declare (type u8 mode hscroll-p))
  (if (and (= (antic-pmg-active-p) 0)
           (= hscroll-p 0)
           (= (logand *gtia-prior* #xC0) 0)
           (= *antic-chactl* 0)
           (= (logand *antic-dmactl* 3) 2)
           (or (= mode 0) (= mode 2) (= mode #xD) (= mode #xE) (= mode #xF)))
      1 0))

(defun antic-step-scanline (y fire-dli)
  "execute one active scanline Y (0..239) of the ANTIC Display List; when FIRE-DLI=1,
   assert DLI NMI on the last scanline of any DL instruction with bit 7 set"
  (declare (type u32 y) (type u8 fire-dli))
  (when (= (logand *antic-dmactl* #x20) 0)
    (when (< y +screen-h+)
      (if (= (antic-pmg-active-p) 0)
          (antic-emit-line y 0 0 0)
          (progn
            (antic-pmg-dma y)
            (setf (aref *antic-line-ext* y) 1)
            (setq *antic-any-ext* 1)
            (antic-fill-blank y))))
    (return-from antic-step-scanline nil))
  ;; Fetch next DL instruction if previous mode line finished
  (when (and (= *dl-jvb* 0) (= *dl-fetch-next* 1))
    (setq *dl-fetch-next* 0)
    (let ((hops 0))
      (declare (type u8 hops))
      (loop while (< hops 8) do
        (setq hops (+ hops 1))
        (let* ((ir (antic-ram-byte *dl-pc*))
               (mode (logand ir #x0F)))
          (declare (type u8 ir mode))
          (setq *dl-pc* (wrap 16 (+ *dl-pc* 1)))
          (cond
            ((= mode 1) ; JMP (01h) or JVB (41h)
             (let ((lo (antic-ram-byte *dl-pc*))
                   (hi (antic-ram-byte (wrap 16 (+ *dl-pc* 1)))))
               (declare (type u8 lo hi))
               (setq *dl-pc* (logior lo (ash hi 8))
                     *dl-ir* ir)
               (when (logbitp 6 ir)
                 (setq *dl-jvb* 1)
                 (return))))
            ((= mode 0) ; Blank 1..8 lines
             (let ((cnt (+ (logand (ash ir -4) 7) 1)))
               (declare (type u8 cnt))
               (setq *dl-ir* ir
                     *dl-row* 0
                     *dl-end-row* (- cnt 1)
                     *dl-vscrol-on* 0)
               (return)))
            (t ; Graphics / character mode 2..F
             (when (logbitp 6 ir) ; LMS
               (let ((lo (antic-ram-byte *dl-pc*))
                     (hi (antic-ram-byte (wrap 16 (+ *dl-pc* 1)))))
                 (declare (type u8 lo hi))
                 (setq *dl-msc* (logior lo (ash hi 8))
                       *dl-pc* (wrap 16 (+ *dl-pc* 2)))))
             (let* ((h (antic-mode-height mode))
                    (vs (if (logbitp 5 ir) 1 0))
                    (vval (min (logand *antic-vscrol* #x0F) (- h 1)))
                    (start-r (if (and (= *dl-vscrol-on* 0) (= vs 1)) vval 0))
                    (end-r (if (and (= *dl-vscrol-on* 1) (= vs 0)) vval (- h 1))))
               (declare (type u8 h vs vval start-r end-r))
               (setq *dl-ir* ir
                     *dl-row* start-r
                     *dl-end-row* (max start-r end-r)
                     *dl-vscrol-on* vs)
               (return))))))))
  ;; Render current scanline if inside 320x192 display window
  (if (= *dl-jvb* 1)
      (when (< y +screen-h+)
        (if (= (antic-pmg-active-p) 0)
            (antic-emit-line y 0 0 0)
            (progn
              (antic-pmg-dma y)
              (setf (aref *antic-line-ext* y) 1)
              (setq *antic-any-ext* 1)
              (antic-fill-blank y))))
      (let* ((ir *dl-ir*)
             (mode (logand ir #x0F))
             (hscroll-p (if (logbitp 4 ir) 1 0))
             (row *dl-row*)
             (last-p (if (>= row *dl-end-row*) 1 0)))
        (declare (type u8 ir mode hscroll-p row last-p))
        (when (< y +screen-h+)
          (when (= (antic-line-simple-p mode hscroll-p) 1)
            (case mode
              (0 (antic-emit-line y 0 0 0))
              (2 (antic-emit-line y 1 *dl-msc* row))
              ((#xD #xE) (antic-emit-line y 2 *dl-msc* 0))
              (#xF (antic-emit-line y 3 *dl-msc* 0))
              (t (antic-emit-line y 0 0 0))))
          (when (= (antic-line-simple-p mode hscroll-p) 0)
            (antic-pmg-dma y)
            (setf (aref *antic-line-ext* y) 1)
            (setq *antic-any-ext* 1)
            (if (= mode 0)
                (antic-fill-blank y)
                (antic-render-mode-line y mode *dl-msc* row hscroll-p))))
        ;; Fire DLI NMI on the last scanline of a mode line with IR bit 7 set [ATARI-HM]
        (when (and (= fire-dli 1) (= last-p 1) (logbitp 7 ir))
          (setq *antic-nmist* (logior (logand *antic-nmist* #x3F) #x80))
          (when (logbitp 7 *antic-nmien*)
            (setf (m6502-nmi *cpu*) 1)
            (setq *nmi-pulse* 1)))
        ;; Advance row or finish mode line & advance memory scan counter
        (if (= last-p 1)
            (progn
              (when (>= mode 2)
                (setq *dl-msc* (wrap 16 (+ *dl-msc* (antic-mode-bytes mode hscroll-p)))))
              (setq *dl-row* 0 *dl-end-row* 0 *dl-fetch-next* 1))
            (setq *dl-row* (+ row 1)))))
  nil)

(defun antic-reset ()
  (dotimes (i 4)
    (setf (aref *gtia-colpm* i) 0 (aref *gtia-colpf* i) 0
          (aref *gtia-hposp* i) 0 (aref *gtia-hposm* i) 0
          (aref *gtia-sizep* i) 0 (aref *gtia-grafp* i) 0
          (aref *gtia-trig* i) 1 (aref *gtia-trig-lat* i) 1))
  (gtia-clear-collisions)
  (setq *gtia-colbk* 0 *gtia-prior* 0 *gtia-gractl* 0 *gtia-consol* #x07 *gtia-consol-in* #x07
        *gtia-sizem* 0 *gtia-grafm* 0 *gtia-vdelay* 0
        *antic-dmactl* #x22 *antic-chactl* 0 *antic-dlist* 0
        *antic-hscrol* 0 *antic-vscrol* 0 *antic-pmbase* 0
        *antic-chbase* #xE0 *antic-nmien* 0 *antic-nmist* #x1F
        *antic-penh* 0 *antic-penv* 0)
  (antic-frame-start)
  (dotimes (y +screen-h+) (antic-emit-line y 0 0 0))
  nil)

(defun antic-render-frame ()
  "execute full ANTIC Display List from *antic-dlist* into the 320x192 picture (no DLI NMIs)"
  (antic-frame-start)
  (dotimes (y +screen-h+)
    (antic-step-scanline y 0))
  nil)

(defun a8-pixel (x y)
  (declare (type u32 x y))
  (if (and (< x +screen-w+) (< y +screen-h+))
      (if (= (aref *antic-line-ext* y) 0)
          (antic-pixel x y)
          (aref *antic-fb* (+ (* y +screen-w+) x)))
      0))
