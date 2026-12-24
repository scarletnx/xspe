;;;; mem.lisp - CPS-1 68000 24-bit memory map, CPS-A/B registers, JAMMA inputs & bus hooks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; 68000 24-bit address space (big-endian):
;;;;   000000h-3FFFFFh  Program ROM (up to 4 MiB)
;;;;   800000h-8000FFh  JAMMA inputs (P1/P2/Coins/Start/DIPs, active-low)
;;;;   800100h-80013Fh  CPS-A custom PPU registers (32 words)
;;;;   800140h-80017Fh  CPS-B custom PPU registers + 16x16 hardware multiplier (32 words)
;;;;   800180h / 800188h Sound command & fade latches to Z80
;;;;   900000h-92FFFFh  192 KiB GFX RAM
;;;;   FF0000h-FFFFFFh  64 KiB 68000 Work RAM

(in-package :sys.cps1)

(declaim (type u16 *jamma-p1p2* *jamma-sys* *dip-a* *dip-b* *dip-c*))
(defparameter *jamma-p1p2* #xFFFF)      ; high byte = P2, low byte = P1 (active-low)
(defparameter *jamma-sys* #xFFFF)       ; coins, start1/2, service (active-low)
(defparameter *dip-a* #xFFFF)
(defparameter *dip-b* #xFFFF)
(defparameter *dip-c* #xFFFF)
;; Work RAM: FF0000h, and FFFF0000h by a short absolute address; its lines are the recompiler's, in no state
(define-code-watch :base #xFF0000 :bytes #x10000 :views (0 #xFF000000))
(define-run-variables *code-lines* *code-dirty* *code-ndirty* *code-overflow*)

(defun cps-mem-power-on ()
  (setq *jamma-p1p2* #xFFFF *jamma-sys* #xFFFF
        *dip-a* #xFFFF *dip-b* #xFFFF *dip-c* #xFFFF)
  (dotimes (i #x10000) (mem-write 8 (+ +ram+ i) 0))
  nil)

(defun cps-pad-set (player mask)
  "map generic host pad MASK to active-low CPS-1 JAMMA P1/P2 & Start/Coin inputs"
  (declare (type u8 player) (type u16 mask))
  (let ((b #xFF))
    (declare (type u8 b))
    (when (logbitp 7 mask) (setq b (logand b #xFE))) ; Right
    (when (logbitp 6 mask) (setq b (logand b #xFD))) ; Left
    (when (logbitp 5 mask) (setq b (logand b #xFB))) ; Down
    (when (logbitp 4 mask) (setq b (logand b #xF7))) ; Up
    (when (logbitp 0 mask) (setq b (logand b #xEF))) ; B1
    (when (logbitp 1 mask) (setq b (logand b #xDF))) ; B2
    (when (logbitp 2 mask) (setq b (logand b #xBF))) ; B3
    (if (= (logand player 1) 0)
        (setq *jamma-p1p2* (logior (logand *jamma-p1p2* #xFF00) b))
        (setq *jamma-p1p2* (logior (logand *jamma-p1p2* #x00FF) (ash b 8)))))
  nil)

;;; BY HAND (#1259): the CPS-A/B and input window as 16-bit registers by their offset. Wanted: the declared
;;; registers (DEFDEVICE) with their byte strobes.
(defun cps-io-read16 (off)
  (declare (type u16 off))
  (cond
    ((= off #x000) *jamma-p1p2*)
    ((= off #x018) *jamma-sys*)
    ((= off #x01A) *dip-a*)
    ((= off #x01C) *dip-b*)
    ((= off #x01E) *dip-c*)
    ((and (>= off #x100) (< off #x140))
     (aref *cps-a* (ash (- off #x100) -1)))
    ((and (>= off #x140) (< off #x180))
     (let ((r (ash (- off #x140) -1)))
       (declare (type u8 r))
       (cond
         ((= r #x17) ; 80016Eh: hardware 16x16 multiplier product high word
          (let ((p (* (aref *cps-b* #x15) (aref *cps-b* #x16))))
            (declare (type u32 p))
            (logand (ash p -16) #xFFFF)))
         ((= r #x18) ; 800170h: hardware 16x16 multiplier product low word
          (let ((p (* (aref *cps-b* #x15) (aref *cps-b* #x16))))
            (declare (type u32 p))
            (logand p #xFFFF)))
         (t (aref *cps-b* r)))))
    (t #xFFFF)))

(defun cps-io-write16 (off v)
  (declare (type u16 off v))
  (cond
    ((and (>= off #x100) (< off #x140))
     (setf (aref *cps-a* (ash (- off #x100) -1)) v))
    ((and (>= off #x140) (< off #x180))
     (setf (aref *cps-b* (ash (- off #x140) -1)) v))
    ((= off #x180)
     (z80-catch-up)
     (setq *sound-cmd* (logand v #xFF)))
    ((= off #x188)
     (z80-catch-up)
     (setq *sound-fade* (logand v #xFF)))
    (t nil))
  nil)

;; a register of the window through the 68000's byte strobes: the even address is the high byte
(defun cps-io-load (off bytes)
  (declare (type u32 off bytes))
  (ash (cps-io-read16 (logand off #x1FE)) (- (* 8 (- 2 bytes (logand off 1))))))

(defun cps-io-store (off bytes v)
  (declare (type u32 off bytes) (type u16 v))
  (let* ((reg (logand off #x1FE))
         (shift (* 8 (- 2 bytes (logand off 1))))
         (mask (ash (- (ash 1 (* 8 bytes)) 1) shift)))
    (declare (type u32 reg shift mask))
    (cps-io-write16 reg (logior (logand (cps-io-read16 reg) (logxor mask #xFFFF)) (ash v shift))))
  nil)

;; the sound latches take what is written, at either byte; the rest of the window keeps the byte not written
(defbusmap cps-map (:bits 24 :sizes (8 16) :order :be :open #xFF)
  (prom       #x000000 #x400000 :rom +prom+ :wraps *prom-size* :width 8 :when (> *prom-size* 0))
  (sound-cmd  #x800180 2 :write (cps-io-write16 #x180 v))
  (sound-fade #x800188 2 :write (cps-io-write16 #x188 v))
  (io         #x800000 #x200 :read cps-io-load :write cps-io-store)
  (gfxram     #x900000 #x30000 :ram +gfxram+)
  (ram        #xFF0000 #x10000 :ram +ram+ :after-write (code-line-check a)))

(defun cps-read8 (a)
  (declare (type u32 a))
  (cps-map-read8 a))

(defun cps-write8 (a v)
  (declare (type u32 a) (type u8 v))
  (cps-map-write8 a v))

;;; BY HAND (#1259): a word drops A0. Wanted: a DEFBUSMAP word for a bus that drops the low address bits of a wide
;;; access.
(defun cps-read16 (a)
  (declare (type u32 a))
  (cps-map-read16 (logand a #xFFFFFE)))

(defun cps-write16 (a v)
  (declare (type u32 a) (type u16 v))
  (cps-map-write16 (logand a #xFFFFFE) v))

(defun cps-peek16 (a)
  (declare (type u32 a))
  (cps-read16 a))

;;; ---- 68000 bus callbacks (redefining src/isa/m68k/bus.lisp) ----------------------------------

(defun isa.m68k::m68k-bus-read8 (a)
  (declare (type u32 a))
  (let ((v (cps-read8 a)))
    (declare (type u8 v))
    (cps-cycles +bus-clocks+)
    v))

(defun isa.m68k::m68k-bus-read16 (a)
  (declare (type u32 a))
  (let ((v (cps-read16 a)))
    (declare (type u16 v))
    (cps-cycles +bus-clocks+)
    v))

(defun isa.m68k::m68k-bus-read32 (a)
  (declare (type u32 a))
  (let ((hi (isa.m68k::m68k-bus-read16 a))
        (lo (isa.m68k::m68k-bus-read16 (wrap 32 (+ a 2)))))
    (declare (type u16 hi lo))
    (logior (ash hi 16) lo)))

(defun isa.m68k::m68k-bus-write8 (a v)
  (declare (type u32 a) (type u8 v))
  (cps-write8 a v)
  (cps-cycles +bus-clocks+)
  nil)

(defun isa.m68k::m68k-bus-write16 (a v)
  (declare (type u32 a) (type u16 v))
  (cps-write16 a v)
  (cps-cycles +bus-clocks+)
  nil)

(defun isa.m68k::m68k-bus-write32 (a v)
  (declare (type u32 a v))
  (isa.m68k::m68k-bus-write16 a (ash v -16))
  (isa.m68k::m68k-bus-write16 (wrap 32 (+ a 2)) (logand v #xFFFF))
  nil)

(defun isa.m68k::m68k-bus-peek16 (a)
  (declare (type u32 a))
  (cps-peek16 a))

(defun isa.m68k::m68k-bus-iack (level ivec)
  (declare (type u8 level) (type u16 ivec) (ignore ivec))
  (when (= level 2)
    (setf (m68k-irq *cpu*) 0))
  +ivec-autovector+)
