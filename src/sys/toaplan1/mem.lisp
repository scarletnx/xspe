;;;; mem.lisp - Toaplan 1 68000 24-bit memory map, video/sound/JAMMA wiring.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; 68000 memory map:
;;;;   000000h-07FFFFh  512 KiB Program ROM
;;;;   080000h-08FFFFh   64 KiB Work RAM
;;;;   0C0000h-0C07FFh    2 KiB RGB555 Palette RAM (1024 entries)
;;;;   100000h-10FFFFh   64 KiB 4-layer Tilemap RAM
;;;;   140000h-1407FFh    2 KiB Sprite RAM (128 sprites)
;;;;   180000h-18001Fh   32 B   Scroll & Video Control Registers
;;;;   1C0000h-1C07FFh    2 KiB Shared 68000/Z80 Sound RAM
;;;;   1E0000h-1E000Fh   16 B   JAMMA Inputs & DIP switches

(in-package :sys.toaplan1)

(declaim (type u16 *jamma-p1* *jamma-p2* *jamma-sys* *jamma-dip*))
(defparameter *jamma-p1* #xFFFF)
(defparameter *jamma-p2* #xFFFF)
(defparameter *jamma-sys* #xFFFF)
(defparameter *jamma-dip* #xFFFF)
;; Work RAM; its lines are the recompiler's, in no state
(define-code-watch :base #x080000 :bytes #x10000 :views (0))
(define-run-variables *code-lines* *code-dirty* *code-ndirty* *code-overflow*)

(defun tp1-mem-power-on ()
  (setq *jamma-p1* #xFFFF *jamma-p2* #xFFFF *jamma-sys* #xFFFF *jamma-dip* #xFFFF)
  (dotimes (i #x10000) (mem-write 8 (+ +ram+ i) 0))
  nil)

;; The shared RAM is read and written after the Z80 has caught up with the 68000
(defun tp1-shram-read (off)
  (declare (type u32 off))
  (z80-catch-up)
  (mem-read 8 (+ +shram+ off)))

(defun tp1-shram-write (off v)
  (declare (type u32 off) (type u8 v))
  (z80-catch-up)
  (mem-write 8 (+ +shram+ off) v)
  nil)

;; the video registers and the inputs are words, their high byte at the even address
(defbusmap tp1 (:bits 24 :sizes (8) :open #xFF)
  (prom    #x000000 #x80000 :rom +prom+ :wraps *prom-size* :when (> *prom-size* 0))
  (no-prom #x000000 #x80000 :read 0)
  (ram     #x080000 #x10000 :ram +ram+ :after-write (code-line-check a))
  (palram  #x0C0000 #x00800 :ram +palram+)
  (tmap    #x100000 #x10000 :ram +tmap+)
  (sprram  #x140000 #x00800 :ram +sprram+)
  (vid-hi  (:decode #xFFFFE1 #x180000) :value (ldb (byte 8 8) (aref *vid-regs* (ash off -1))))
  (vid-lo  (:decode #xFFFFE1 #x180001) :value (ldb (byte 8 0) (aref *vid-regs* (ash off -1))))
  (shram   #x1C0000 #x00800 :read (tp1-shram-read off) :write (tp1-shram-write off v))
  (p1-hi   #x1E0000 1 :value (ldb (byte 8 8) *jamma-p1*) :access :ro)
  (p1-lo   #x1E0001 1 :value (ldb (byte 8 0) *jamma-p1*) :access :ro)
  (p2-hi   #x1E0002 1 :value (ldb (byte 8 8) *jamma-p2*) :access :ro)
  (p2-lo   #x1E0003 1 :value (ldb (byte 8 0) *jamma-p2*) :access :ro)
  (sys-hi  #x1E0004 1 :value (ldb (byte 8 8) *jamma-sys*) :access :ro)
  (sys-lo  #x1E0005 1 :value (ldb (byte 8 0) *jamma-sys*) :access :ro)
  (dip-hi  (:decode #xFFFFF1 #x1E0000) :value (ldb (byte 8 8) *jamma-dip*) :access :ro)
  (dip-lo  (:decode #xFFFFF1 #x1E0001) :value (ldb (byte 8 0) *jamma-dip*) :access :ro))

;;; BY HAND (#1259): a word drops A0 and is its two bytes, the even one first. Wanted: a DEFBUSMAP word for a bus
;;; that drops the low address bits of a wide access.
(defun tp1-read16 (a)
  (declare (type u32 a))
  (let ((addr (logand a #xFFFFFE)))
    (declare (type u32 addr))
    (logior (ash (tp1-read8 addr) 8) (tp1-read8 (+ addr 1)))))

(defun tp1-write16 (a v)
  (declare (type u32 a) (type u16 v))
  (let ((addr (logand a #xFFFFFE)))
    (declare (type u32 addr))
    (tp1-write8 addr (ash v -8))
    (tp1-write8 (+ addr 1) (logand v #xFF)))
  nil)

(defun tp1-peek16 (a)
  (declare (type u32 a))
  (tp1-read16 a))

;;; ---- 68000 Bus Callbacks (redefining src/isa/m68k/bus.lisp) ------------------------------------

(defun isa.m68k::m68k-bus-read8 (a)
  (declare (type u32 a))
  (let ((v (tp1-read8 a))) (tp1-cycles +bus-clocks+) v))

(defun isa.m68k::m68k-bus-read16 (a)
  (declare (type u32 a))
  (let ((v (tp1-read16 a))) (tp1-cycles +bus-clocks+) v))

(defun isa.m68k::m68k-bus-read32 (a)
  (declare (type u32 a))
  (let ((hi (isa.m68k::m68k-bus-read16 a))
        (lo (isa.m68k::m68k-bus-read16 (wrap 32 (+ a 2)))))
    (declare (type u16 hi lo))
    (logior (ash hi 16) lo)))

(defun isa.m68k::m68k-bus-write8 (a v)
  (declare (type u32 a) (type u8 v))
  (tp1-write8 a v) (tp1-cycles +bus-clocks+) nil)

(defun isa.m68k::m68k-bus-write16 (a v)
  (declare (type u32 a) (type u16 v))
  (tp1-write16 a v) (tp1-cycles +bus-clocks+) nil)

(defun isa.m68k::m68k-bus-write32 (a v)
  (declare (type u32 a v))
  (isa.m68k::m68k-bus-write16 a (ash v -16))
  (isa.m68k::m68k-bus-write16 (wrap 32 (+ a 2)) (logand v #xFFFF))
  nil)

(defun isa.m68k::m68k-bus-peek16 (a)
  (declare (type u32 a))
  (tp1-peek16 a))

(defun isa.m68k::m68k-bus-iack (level ivec)
  (declare (type u8 level) (type u16 ivec) (ignore ivec))
  (when (= level 4)
    (setf (m68k-irq *cpu*) 0))
  +ivec-autovector+)
