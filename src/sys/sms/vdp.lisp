;;;; vdp.lisp - Sega 315-5124 VDP Mode 4 (256x192, 64-colour CRAM, scrolling tiles, 64 sprites).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.sms)

(declaim (type (simple-array u8 (16384)) *vdp-vram*)
         (type (simple-array u8 (32)) *vdp-cram*)
         (type (simple-array u16 (32)) *vdp-gg-cram*)
         (type (simple-array u8 (16)) *vdp-regs*)
         (type (simple-array u8 (64)) *vdp-vram-marks*)
         (type (simple-array u8 (1)) *vdp-cram-marks*)
         (type u16 *vdp-addr*)
         (type u8 *vdp-code* *vdp-latch* *vdp-second* *vdp-buf* *vdp-cram-latch*
               *vdp-status* *vdp-line-irq* *vdp-line-cnt* *vdp-h-latch* *vdp-h-latched*))

(defparameter *vdp-vram* (make-array 16384 :element-type 'u8 :initial-element 0))
(defparameter *vdp-cram* (make-array 32 :element-type 'u8 :initial-element 0))
(defparameter *vdp-gg-cram* (make-array 32 :element-type 'u16 :initial-element 0))
(defparameter *vdp-regs* (make-array 16 :element-type 'u8 :initial-element 0))
(defparameter *vdp-vram-marks* (make-array 64 :element-type 'u8 :initial-element 1) "1: these 256 bytes were written since a line saw them")
(defparameter *vdp-cram-marks* (make-array 1 :element-type 'u8 :initial-element 1))
(define-run-variables *vdp-vram-marks* *vdp-cram-marks*)

(defparameter *vdp-addr* 0)
(defparameter *vdp-code* 0)
(defparameter *vdp-latch* 0)
(defparameter *vdp-second* 0)
(defparameter *vdp-buf* 0)
(defparameter *vdp-cram-latch* 0)
(defparameter *vdp-status* 0)
(defparameter *vdp-line-irq* 0)
(defparameter *vdp-line-cnt* #xFF)
(defparameter *vdp-h-latch* 0)
(defparameter *vdp-h-latched* 0)

;; the registers that the control port's second byte writes (code 2)
(defdevice vdp-regs :size 16 :width 8)
(defdevreg vdp-regs mode-1        0 :place (aref *vdp-regs* 0) :reset #x04) ; mode 4
(defdevreg vdp-regs mode-2        1 :place (aref *vdp-regs* 1))
(defdevreg vdp-regs name-table    2 :place (aref *vdp-regs* 2) :reset #x0E) ; 3800h
(defdevreg vdp-regs reg-3         3 :place (aref *vdp-regs* 3))
(defdevreg vdp-regs reg-4         4 :place (aref *vdp-regs* 4))
(defdevreg vdp-regs sprite-table  5 :place (aref *vdp-regs* 5) :reset #x7E) ; 3F00h
(defdevreg vdp-regs sprite-tiles  6 :place (aref *vdp-regs* 6))
(defdevreg vdp-regs backdrop      7 :place (aref *vdp-regs* 7))
(defdevreg vdp-regs hscroll       8 :place (aref *vdp-regs* 8))
(defdevreg vdp-regs vscroll       9 :place (aref *vdp-regs* 9))
(defdevreg vdp-regs line-count   10 :place (aref *vdp-regs* 10) :reset #xFF)
(defdevreg vdp-regs reg-11       11 :place (aref *vdp-regs* 11))
(defdevreg vdp-regs reg-12       12 :place (aref *vdp-regs* 12))
(defdevreg vdp-regs reg-13       13 :place (aref *vdp-regs* 13))
(defdevreg vdp-regs reg-14       14 :place (aref *vdp-regs* 14))
(defdevreg vdp-regs reg-15       15 :place (aref *vdp-regs* 15))
(define-device-access vdp-regs)

(defun vdp-reset ()
  "the VDP's VRAM, CRAM, registers and interrupts as at power-on"
  (dotimes (i 16384) (setf (aref *vdp-vram* i) 0))
  (dotimes (i 32) (setf (aref *vdp-cram* i) 0 (aref *vdp-gg-cram* i) 0))
  (dotimes (i 16) (setf (aref *vdp-regs* i) 0))
  (dotimes (i 64) (setf (aref *vdp-vram-marks* i) 1))
  (setf (aref *vdp-cram-marks* 0) 1)
  (vdp-regs-registers-reset)
  (setq *vdp-addr* 0 *vdp-code* 0 *vdp-latch* 0 *vdp-second* 0 *vdp-cram-latch* 0
        *vdp-buf* 0 *vdp-status* 0 *vdp-line-irq* 0 *vdp-line-cnt* #xFF
        *vdp-h-latch* 0 *vdp-h-latched* 0)
  nil)

(defun vdp-cram-rgb (idx)
  "convert CRAM entry IDX to 24-bit 0xRRGGBB: 12-bit BGR444 on Game Gear, 6-bit BBGGRR on SMS/Mark III
   [MAME src/devices/video/315_5124.cpp]"
  (declare (type u8 idx))
  (if (machine-model-has sms :game-gear)
      (let* ((c (aref *vdp-gg-cram* (logand idx #x1F)))
             (r (* (logand c #x0F) 17))
             (g (* (logand (ash c -4) #x0F) 17))
             (b (* (logand (ash c -8) #x0F) 17)))
        (declare (type u16 c) (type u8 r g b))
        (logior (ash (the u32 r) 16) (ash (the u32 g) 8) b))
      (let* ((c (aref *vdp-cram* (logand idx #x1F)))
             (r (* (logand c 3) 85))
             (g (* (logand (ash c -2) 3) 85))
             (b (* (logand (ash c -4) 3) 85)))
        (declare (type u8 c r g b))
        (logior (ash (the u32 r) 16) (ash (the u32 g) 8) b))))

(defun vdp-mode-height ()
  "active display height (192, 224 or 240) from R0 bit 1 (M2) and R1 bits 4/3 (M1/M3) on 315-5246/5378 [MESEN]"
  (if (or (machine-model-has sms :vdp-5246) (machine-model-has sms :vdp-5378))
      (let ((r0 (aref *vdp-regs* 0))
            (r1 (aref *vdp-regs* 1)))
        (declare (type u8 r0 r1))
        (if (and (logbitp 2 r0) (logbitp 1 r0))
            (cond ((and (logbitp 4 r1) (not (logbitp 3 r1))) 224)
                  ((and (not (logbitp 4 r1)) (logbitp 3 r1)) 240)
                  (t 192))
            192))
      192))

(defun vdp-vcounter ()
  "VDP V-counter with hardware jump-back [MESEN; MAME src/devices/video/315_5124.cpp]:
   NTSC 192: 00h-DAh then D5h-FFh; NTSC 224: 00h-EAh then E5h-FFh;
   PAL 192: 00h-F2h then BAh-FFh; PAL 224: 00h-FFh,00h-02h then CAh-FFh; PAL 240: 00h-FFh,00h-0Ah then D2h-FFh"
  (let ((y *scanline*)
        (h (vdp-mode-height)))
    (declare (type u16 y h))
    (logand #xFF
            (if (= (machine-model-value sms :pal) 1)
                (let ((jump (case h (224 #x102) (240 #x10A) (t #xF2))))
                  (declare (type u16 jump))
                  (if (> y jump) (- y 57) y))
                (let ((jump (if (= h 224) #xEA #xDA)))
                  (declare (type u16 jump))
                  (if (> y jump) (- y 6) y))))))

(defun vdp-latch-hcounter ()
  "latch live H-counter on port 3Fh TH low->high transition [MAME src/devices/video/315_5124.cpp]"
  (setq *vdp-h-latch* (logand (ash *line-cycles* -1) #xFF)
        *vdp-h-latched* 1)
  nil)

(defun vdp-hcounter ()
  "read H-counter: latched value once TH has latched, else live position"
  (if (= *vdp-h-latched* 1) *vdp-h-latch* (logand (ash *line-cycles* -1) #xFF)))

(defun vdp-write-ctrl (v)
  "write byte V to VDP control port (BFh); first byte updates address low 8 bits immediately [MESEN]"
  (declare (type u8 v))
  (if (= *vdp-second* 0)
      (setq *vdp-latch* v
            *vdp-addr* (logior (logand *vdp-addr* #x3F00) v)
            *vdp-second* 1)
      (let ((code (logand (ash v -6) 3))
            (addr (logior *vdp-latch* (ash (logand v #x3F) 8))))
        (declare (type u8 code) (type u16 addr))
        (setq *vdp-second* 0 *vdp-code* code *vdp-addr* addr)
        (cond
          ((= code 0)
           (setq *vdp-buf* (aref *vdp-vram* (logand addr #x3FFF))
                 *vdp-addr* (logand (+ addr 1) #x3FFF)))
          ((= code 2)
           (let ((reg (logand v #x0F)))
             (declare (type u8 reg))
             (vdp-regs-write reg *vdp-latch*))))))
  nil)

(defun vdp-write-data (v)
  "write byte V to VDP data port (BEh): VRAM (codes 0..2) or CRAM (code 3: 32x6b SMS, 32x12b latch on GG)"
  (declare (type u8 v))
  (setq *vdp-second* 0 *vdp-buf* v)
  (if (= *vdp-code* 3)
      (if (machine-model-has sms :game-gear)
          (if (= (logand *vdp-addr* 1) 0)
              (setq *vdp-cram-latch* v)
              (let ((idx (logand (ash *vdp-addr* -1) #x1F)))
                (declare (type u8 idx))
                (setf (aref *vdp-gg-cram* idx) (logior *vdp-cram-latch* (ash (logand v #x0F) 8)))
                (mark-picture-page *vdp-cram-marks* 32 0)))
          (progn (setf (aref *vdp-cram* (logand *vdp-addr* #x1F)) (logand v #x3F))
                 (mark-picture-page *vdp-cram-marks* 32 0)))
      (let ((at (logand *vdp-addr* #x3FFF)))
        (setf (aref *vdp-vram* at) v)
        (mark-picture-page *vdp-vram-marks* 256 at)))
  (setq *vdp-addr* (logand (+ *vdp-addr* 1) #x3FFF))
  nil)

(defun vdp-read-data ()
  "read buffered VRAM byte from VDP data port (BEh) and prefetch next"
  (setq *vdp-second* 0)
  (let ((out *vdp-buf*))
    (declare (type u8 out))
    (setq *vdp-buf* (aref *vdp-vram* (logand *vdp-addr* #x3FFF))
          *vdp-addr* (logand (+ *vdp-addr* 1) #x3FFF))
    out))

(defun vdp-read-status ()
  "read VDP status register (BFh) and clear pending VBlank/Line IRQ flags"
  (let ((s *vdp-status*))
    (declare (type u8 s))
    (setq *vdp-second* 0 *vdp-status* 0 *vdp-line-irq* 0)
    s))

(defun vdp-irq-p ()
  "1 when an enabled VBlank or Line Counter interrupt is pending"
  (if (or (and (logbitp 7 *vdp-status*) (logbitp 5 (aref *vdp-regs* 1)))
          (and (= *vdp-line-irq* 1) (logbitp 4 (aref *vdp-regs* 0))))
      1
      0))

;; the picture is ISA.SEGAVDP:MODE4 (src/isa/segavdp); a line is what the registers and the memories have as it begins
(define-layer-rows vdp isa.segavdp:mode4
  (vram i (aref *vdp-vram* i) :page 256 :marks *vdp-vram-marks*)
  (r i (aref *vdp-regs* i))
  (colours i (vdp-cram-rgb i) :page 32 :marks *vdp-cram-marks*)
  (overflow n (setq *vdp-status* (logior *vdp-status* #x40))))

(defun vdp-check-sprite-collision (y)
  "set status bit 5 (#x20) when two opaque sprite pixels overlap on active scanline Y [MAME 315_5124.cpp]"
  (declare (type u16 y))
  (when (and (logbitp 6 (aref *vdp-regs* 1)) (not (logbitp 5 *vdp-status*)))
    (let* ((sat (ash (logand (aref *vdp-regs* 5) #x7E) 7))
           (tall (if (logbitp 1 (aref *vdp-regs* 1)) 16 8))
           (tbase (if (logbitp 2 (aref *vdp-regs* 6)) #x2000 0))
           (xshift (if (logbitp 3 (aref *vdp-regs* 0)) 8 0))
           (seen 0)
           (occ (make-array 256 :element-type 'u8 :initial-element 0)))
      (declare (type u16 sat tbase) (type u8 tall xshift seen))
      (dotimes (i 64)
        (let ((sy (aref *vdp-vram* (+ sat i))))
          (declare (type u8 sy))
          (when (= sy #xD0) (return))
          ;; Top-edge sprite Y wrap (>= D1h -> sy - 255) matching src/isa/segavdp/mode4.lisp [MESEN]
          (let* ((top (if (>= sy #xD1) (- (the s32 sy) 255) (+ (the s32 sy) 1)))
                 (row (- (the s32 y) top)))
            (declare (type s32 top row))
            (when (and (>= row 0) (< row tall))
              (when (>= seen 8) (return))
              (setq seen (+ seen 1))
              (let* ((row-u (logand row #x1F))
                     (sx (- (the s32 (aref *vdp-vram* (+ sat 128 (* i 2)))) xshift))
                     (tn (aref *vdp-vram* (+ sat 129 (* i 2))))
                     (tile (if (= tall 16) (logand tn #xFE) tn))
                     (addr (logand (+ tbase (* (the u16 tile) 32) (* (the u16 row-u) 4)) #x3FFF))
                     (p0 (aref *vdp-vram* addr))
                     (p1 (aref *vdp-vram* (logand (+ addr 1) #x3FFF)))
                     (p2 (aref *vdp-vram* (logand (+ addr 2) #x3FFF)))
                     (p3 (aref *vdp-vram* (logand (+ addr 3) #x3FFF)))
                     (mask (logior p0 p1 p2 p3)))
                (declare (type u16 row-u addr) (type s32 sx) (type u8 tn tile p0 p1 p2 p3 mask))
                (when (/= mask 0)
                  (dotimes (dx 8)
                    (let ((px (+ sx dx)))
                      (declare (type s32 px))
                      (when (and (>= px 0) (< px 256) (logbitp (- 7 dx) mask))
                        (if (= (aref occ px) 1)
                            (progn (setq *vdp-status* (logior *vdp-status* #x20))
                                   (return-from vdp-check-sprite-collision nil))
                            (setf (aref occ px) 1)))))))))))))
  nil)
