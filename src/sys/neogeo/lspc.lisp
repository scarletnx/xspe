;;;; lspc.lisp - LSPC2 video processor: 68 KiB VRAM, dual-bank palette RAM, IRQs, fix and sprite rendering.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Neo Geo LSPC2 (320x224 visible over 264 scanlines):
;;;; - VRAM: 64 KiB fast (0000h-7FFFh: SCB1 sprites 0000h-6FFFh, 40x32 fix map
;;;;   7000h-74FFh) + 3 KiB slow (8000h-85FFh: SCB2 shrink, SCB3 Y/height, SCB4 X).
;;;; - Palette RAM: two 8 KiB banks (4096 entries each); entry FFFh is backdrop.
;;;;   16-bit format: D R0 G0 B0 R4..R1 G4..G1 B4..B1.
;;;; - IRQs: level 1 VBlank (ack bit 2), level 2 raster timer (ack bit 1),
;;;;   level 3 cold boot (ack bit 0).

(in-package :sys.neogeo)

(declaim (type u16 *vram-addr* *vram-mod* *vram-buf* *lspc-mode*)
         (type u32 *timer-reload* *timer-count*)
         (type u8 *pal-bank* *shadow-mode* *irq-pending* *auto-anim* *auto-anim-cnt*
               *watchdog-frames* *use-brd-fix*))

(defparameter *vram-addr* 0)
(defparameter *vram-mod* 0)
(defparameter *vram-buf* 0)
(defparameter *lspc-mode* 0)
(defparameter *timer-reload* 0)
(defparameter *timer-count* 0)
(declaim (type (simple-array u8 (68)) *vram-marks*) (type (simple-array u8 (64)) *pal-marks*))
(defparameter *vram-marks* (make-array 68 :element-type 'u8 :initial-element 1) "1: these 512 words were written since a line saw them")
(defparameter *pal-marks* (make-array 64 :element-type 'u8 :initial-element 1) "the same of 256 colours")
(defparameter *pal-bank* 0)
(defparameter *shadow-mode* 0)
(defparameter *irq-pending* 0)          ; bit 0 cold, bit 1 timer, bit 2 vblank
(defparameter *auto-anim* 0)
(defparameter *auto-anim-cnt* 0)
(defparameter *watchdog-frames* 0)
(defparameter *use-brd-fix* 0)

(defun vram-phys-idx (a)
  "map 16-bit LSPC2 VRAM word address A to word index 0..87FFh"
  (declare (type u16 a))
  (if (< a #x8000) a (logior #x8000 (logand a #x7FF))))

(defun vram-read16 (a)
  (declare (type u16 a))
  (mem-read 16 (+ +vram+ (* 2 (vram-phys-idx a)))))

(defun vram-write16 (a v)
  (declare (type u16 a v))
  (mem-write 16 (+ +vram+ (* 2 (vram-phys-idx a))) v)
  (mark-picture-page *vram-marks* 512 (vram-phys-idx a))
  nil)

(defun pal-read16 (idx)
  (declare (type u16 idx))
  (mem-read 16 (+ +palram+ (* *pal-bank* #x2000) (* 2 (logand idx #xFFF)))))

(defun pal-write16 (idx v)
  (declare (type u16 idx v))
  (mem-write 16 (+ +palram+ (* *pal-bank* #x2000) (* 2 (logand idx #xFFF))) v)
  (let ((at (+ (* *pal-bank* #x1000) (logand idx #xFFF))))
    (declare (type u32 at))
    (mark-picture-page *pal-marks* 256 at)
    (mark-picture-page *pal-marks* 256 (+ at #x2000)))   ; its dimmed colour
  nil)

(defun neo-chan8 (c5 dark shadow)
  (declare (type u8 c5 dark shadow))
  (let* ((c6 (if (= c5 0) 0 (logior (ash c5 1) (logxor dark 1))))
         (s6 (if (= shadow 1) (ash c6 -1) c6)))
    (declare (type u8 c6 s6))
    (floor (* s6 255) 63)))

(defun neo-rgb (c shadow)
  "16-bit Neo Geo palette word C (D R0 G0 B0 R4..1 G4..1 B4..1) -> #x00RRGGBB, dimmed when SHADOW is 1"
  (declare (type u16 c) (type u8 shadow))
  (let ((dark (ldb (byte 1 15) c))
        (r5 (logior (ash (ldb (byte 4 8) c) 1) (ldb (byte 1 14) c)))
        (g5 (logior (ash (ldb (byte 4 4) c) 1) (ldb (byte 1 13) c)))
        (b5 (logior (ash (ldb (byte 4 0) c) 1) (ldb (byte 1 12) c))))
    (declare (type u8 dark r5 g5 b5))
    (logior (ash (neo-chan8 r5 dark shadow) 16)
            (ash (neo-chan8 g5 dark shadow) 8)
            (neo-chan8 b5 dark shadow))))

(defun neo-colour-rgb (c)
  "NEO-RGB of the palette word C as the shadow register says it now"
  (declare (type u16 c))
  (neo-rgb c *shadow-mode*))

(defun lspc-update-irq ()
  "drive the 68000 IPL lines from *IRQ-PENDING* (cold=3, timer=2, vblank=1)"
  (setf (m68k-irq *cpu*)
        (cond ((logbitp 0 *irq-pending*) 3)
              ((logbitp 1 *irq-pending*) 2)
              ((logbitp 2 *irq-pending*) 1)
              (t 0)))
  nil)

(defun lspc-schedule-timer ()
  (if (and (logbitp 4 *lspc-mode*) (= (logand *lspc-mode* #x80) 0) (> *timer-count* 0))
      ;; timer decrements at 6 MHz pixel clock = 4 master clocks per tick
      (sched-in +ev-timer+ (* (the u64 *timer-count*) 4))
      (sched-cancel +ev-timer+))
  nil)

(defun lspc-timer-event ()
  (setq *irq-pending* (logior *irq-pending* 2))
  (lspc-update-irq)
  (if (logbitp 6 *lspc-mode*)
      (progn (setq *timer-count* *timer-reload*) (lspc-schedule-timer))
      (sched-cancel +ev-timer+))
  nil)

;;; ---- LSPC2 scanline renderer (320x224) -------------------------------------------------------

;; a line is made as the program changes VRAM and the palettes: the pages that were written are copied again (:MARKS).
;; The colour table has both banks, lit and dimmed, so that a switch of either copies nothing: R says which is read.
(define-layer-rows lspc isa.neolspc:lspc2
  (vram i (mem-read 16 (+ +vram+ (* 2 i))) :page 512 :marks *vram-marks*)
  (srom i (mem-read 8 (+ +srom+ i)) :still *rom-number*)
  (crom i (mem-read 8 (+ +crom+ i)) :still *rom-number*)
  (r i (logior *pal-bank* (ash *shadow-mode* 1)))
  (sizes i (if (= i 0) *srom-size* *crom-size*))
  (colours i (neo-rgb (mem-read 16 (+ +palram+ (* 2 (logand i #x1FFF)))) (ash i -13)) :page 256 :marks *pal-marks*))

(defun lspc-render-line (y)
  "visible scanline Y (0..223) of the picture (src/isa/neolspc/lspc2.lisp)"
  (declare (type u32 y))
  (lspc-line y)
  nil)

(declaim (notinline z80-catch-up))
(defun z80-catch-up () nil)

(defun lspc-line-event ()
  "advance one scanline: render active lines, raise VBlank IRQ at line 224, catch up Z80"
  (let ((line *vline*))
    (declare (type u16 line))
    (when (< line +screen-h+)
      (lspc-render-line line))
    (z80-catch-up)
    (setq line (+ line 1))
    (when (= line +screen-h+)
      ;; VBlank begins: raise level 1 IRQ, tick auto-animation and complete frame
      (setq *irq-pending* (logior *irq-pending* 4)
            *frames* (+ *frames* 1)
            *frame-done* 1)
      (when (= (logand *lspc-mode* 8) 0)
        (let ((speed (ash *lspc-mode* -8)))
          (declare (type u8 speed))
          (if (>= *auto-anim-cnt* speed)
              (setq *auto-anim-cnt* 0 *auto-anim* (logand (+ *auto-anim* 1) 7))
              (setq *auto-anim-cnt* (+ *auto-anim-cnt* 1)))))
      (when (logbitp 6 *lspc-mode*)
        (setq *timer-count* *timer-reload*)
        (lspc-schedule-timer))
      (lspc-update-irq)
      (neogeo-frame))
    (when (>= line +lines-per-frame+)
      (setq line 0))
    (setq *vline* line)
    (sched-in +ev-line+ +line-clocks+))
  nil)

(defun lspc-read16 (off)
  "read 16-bit LSPC2 register at offset OFF (0..Eh)"
  (declare (type u32 off))
  (case (logand off #xE)
    ((#x0 #x2) *vram-buf*)
    (#x4 *vram-mod*)
    (#x6 (logior (ash (logand (+ *vline* #x100) #x1FF) 7) *auto-anim*))
    (t 0)))

(defun lspc-write16 (off v)
  "write 16-bit LSPC2 register at offset OFF (0..Eh)"
  (declare (type u32 off) (type u16 v))
  (case (logand off #xE)
    (#x0
     (setq *vram-addr* v
           *vram-buf* (vram-read16 v)))
    (#x2
     (vram-write16 *vram-addr* v)
     (let ((next (wrap 16 (+ *vram-addr* *vram-mod*))))
       (declare (type u16 next))
       ;; preserve bit 15 when crossing within fast/slow VRAM banks
       (setq *vram-addr* (logior (logand *vram-addr* #x8000) (logand next #x7FFF))
             *vram-buf* (vram-read16 *vram-addr*))))
    (#x4 (setq *vram-mod* v))
    (#x6
     (setq *lspc-mode* v)
     (lspc-schedule-timer))
    (#x8 (setq *timer-reload* (logior (ash v 16) (logand *timer-reload* #xFFFF))))
    (#xA
     (setq *timer-reload* (logior (logand *timer-reload* #xFFFF0000) v))
     (when (logbitp 5 *lspc-mode*)
       (setq *timer-count* *timer-reload*)
       (lspc-schedule-timer)))
    (#xC
     (setq *irq-pending* (logandc2 *irq-pending* (logand v 7)))
     (lspc-update-irq))
    (#xE nil))
  nil)

(defun lspc-power-on ()
  (setq *vram-addr* 0 *vram-mod* 1 *vram-buf* 0 *lspc-mode* 0
        *timer-reload* 0 *timer-count* 0 *pal-bank* 0 *shadow-mode* 0
        *irq-pending* 0 *auto-anim* 0 *auto-anim-cnt* 0
        *watchdog-frames* 0 *watchdog-kicks* 0 *use-brd-fix* 0 *vline* 0)
  (dotimes (i #x8800) (mem-write 16 (+ +vram+ (* 2 i)) 0))
  (dotimes (i 68) (setf (aref *vram-marks* i) 1))
  (dotimes (i 64) (setf (aref *pal-marks* i) 1))
  (dotimes (i #x2000) (mem-write 16 (+ +palram+ (* 2 i)) 0))
  (sched-in +ev-line+ +line-clocks+)
  nil)
