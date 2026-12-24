;;;; mem.lisp - CAVE 68000 24-bit memory map, YM2413/MSM6295 audio & JAMMA inputs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; 68000 memory map:
;;;;   000000h-0FFFFFh   1 MiB Program ROM
;;;;   100000h-10FFFFh  64 KiB Work RAM
;;;;   200000h-207FFFh  32 KiB RGB555 Palette RAM (16384 entries)
;;;;   300000h-30BFFFh  48 KiB 3-layer Tilemap RAM
;;;;   380000h-38001Fh  32 B   Scroll & Video Control Registers
;;;;   400000h-400FFFh   4 KiB Sprite RAM (256 sprites x 16 B)
;;;;   500001h          W      Yamaha YM2413 OPLL Address
;;;;   500003h          W      Yamaha YM2413 OPLL Data
;;;;   500005h          R/W    OKI MSM6295 ADPCM Status / Command
;;;;   600000h-60000Fh  16 B   JAMMA Inputs & DIP switches

(in-package :sys.cave)

(declaim (type u16 *jamma-p1* *jamma-p2* *jamma-sys* *jamma-dip*))
(defparameter *jamma-p1* #xFFFF)
(defparameter *jamma-p2* #xFFFF)
(defparameter *jamma-sys* #xFFFF)
(defparameter *jamma-dip* #xFFFF)
;; Work RAM; its lines are the recompiler's, in no state
(define-code-watch :base #x100000 :bytes #x10000 :views (0))
(define-run-variables *code-lines* *code-dirty* *code-ndirty* *code-overflow*)

(defun cave-mem-power-on ()
  (setq *jamma-p1* #xFFFF *jamma-p2* #xFFFF *jamma-sys* #xFFFF *jamma-dip* #xFFFF)
  (dotimes (i #x10000) (mem-write 8 (+ +ram+ i) 0))
  nil)

;; the video registers and the inputs are words, their high byte at the even address
(defbusmap cave (:bits 24 :sizes (8) :open #xFF)
  (prom    #x000000 #x100000 :rom +prom+ :wraps *prom-size* :when (> *prom-size* 0))
  (no-prom #x000000 #x100000 :read 0)
  (ram     #x100000 #x10000 :ram +ram+ :after-write (code-line-check a))
  (palram  #x200000 #x08000 :ram +palram+)
  (tmap    #x300000 #x0C000 :ram +tmap+)
  (vid-hi  (:decode #xFFFFE1 #x380000) :value (ldb (byte 8 8) (aref *vid-regs* (ash off -1))))
  (vid-lo  (:decode #xFFFFE1 #x380001) :value (ldb (byte 8 0) (aref *vid-regs* (ash off -1))))
  (sprram  #x400000 #x01000 :ram +sprram+)
  (opll-a  #x500001 1 :write (ym2413-write-addr v))
  (opll-d  #x500003 1 :write (ym2413-write-data v))
  (msm     #x500005 1 :read (msm-read-status) :write (msm-write v))
  (p1-hi   #x600000 1 :value (ldb (byte 8 8) *jamma-p1*) :access :ro)
  (p1-lo   #x600001 1 :value (ldb (byte 8 0) *jamma-p1*) :access :ro)
  (p2-hi   #x600002 1 :value (ldb (byte 8 8) *jamma-p2*) :access :ro)
  (p2-lo   #x600003 1 :value (ldb (byte 8 0) *jamma-p2*) :access :ro)
  (sys-hi  #x600004 1 :value (ldb (byte 8 8) *jamma-sys*) :access :ro)
  (sys-lo  #x600005 1 :value (ldb (byte 8 0) *jamma-sys*) :access :ro)
  (dip-hi  (:decode #xFFFFF1 #x600000) :value (ldb (byte 8 8) *jamma-dip*) :access :ro)
  (dip-lo  (:decode #xFFFFF1 #x600001) :value (ldb (byte 8 0) *jamma-dip*) :access :ro))

;;; BY HAND (#1259): a word drops A0 and is its two bytes, the even one first. Wanted: a DEFBUSMAP word for a bus
;;; that drops the low address bits of a wide access.
(defun cave-read16 (a)
  (declare (type u32 a))
  (let ((addr (logand a #xFFFFFE)))
    (declare (type u32 addr))
    (logior (ash (cave-read8 addr) 8) (cave-read8 (+ addr 1)))))

(defun cave-write16 (a v)
  (declare (type u32 a) (type u16 v))
  (let ((addr (logand a #xFFFFFE)))
    (declare (type u32 addr))
    (cave-write8 addr (ash v -8))
    (cave-write8 (+ addr 1) (logand v #xFF)))
  nil)

(defun cave-peek16 (a)
  (declare (type u32 a))
  (cave-read16 a))

;;; ---- 68000 Bus Callbacks (redefining src/isa/m68k/bus.lisp) ------------------------------------

(defun isa.m68k::m68k-bus-read8 (a)
  (declare (type u32 a))
  (let ((v (cave-read8 a))) (cave-cycles +bus-clocks+) v))

(defun isa.m68k::m68k-bus-read16 (a)
  (declare (type u32 a))
  (let ((v (cave-read16 a))) (cave-cycles +bus-clocks+) v))

(defun isa.m68k::m68k-bus-read32 (a)
  (declare (type u32 a))
  (let ((hi (isa.m68k::m68k-bus-read16 a))
        (lo (isa.m68k::m68k-bus-read16 (wrap 32 (+ a 2)))))
    (declare (type u16 hi lo))
    (logior (ash hi 16) lo)))

(defun isa.m68k::m68k-bus-write8 (a v)
  (declare (type u32 a) (type u8 v))
  (cave-write8 a v) (cave-cycles +bus-clocks+) nil)

(defun isa.m68k::m68k-bus-write16 (a v)
  (declare (type u32 a) (type u16 v))
  (cave-write16 a v) (cave-cycles +bus-clocks+) nil)

(defun isa.m68k::m68k-bus-write32 (a v)
  (declare (type u32 a v))
  (isa.m68k::m68k-bus-write16 a (ash v -16))
  (isa.m68k::m68k-bus-write16 (wrap 32 (+ a 2)) (logand v #xFFFF))
  nil)

(defun isa.m68k::m68k-bus-peek16 (a)
  (declare (type u32 a))
  (cave-peek16 a))

(defun isa.m68k::m68k-bus-iack (level ivec)
  (declare (type u8 level) (type u16 ivec) (ignore ivec))
  (when (= level 1)
    (setf (m68k-irq *cpu*) 0))
  +ivec-autovector+)
