;;;; mem.lisp - Taito F2 68000 24-bit memory map, TC0100SCN/TC0200OBJ/TC0140SYT & JAMMA I/O.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.taitof2)

(declaim (type u16 *jamma-p1* *jamma-p2* *jamma-sys* *jamma-dip*))
(defparameter *jamma-p1* #xFFFF)
(defparameter *jamma-p2* #xFFFF)
(defparameter *jamma-sys* #xFFFF)
(defparameter *jamma-dip* #xFFFF)
;; Work RAM; its lines are the recompiler's, in no state
(define-code-watch :base #x100000 :bytes #x10000 :views (0))
(define-run-variables *code-lines* *code-dirty* *code-ndirty* *code-overflow*)

(defun tf2-mem-power-on ()
  (setq *jamma-p1* #xFFFF *jamma-p2* #xFFFF *jamma-sys* #xFFFF *jamma-dip* #xFFFF)
  (dotimes (i #x10000) (mem-write 8 (+ +ram+ i) 0))
  nil)

;; a write of either sound register goes to the command latch, after the Z80 has caught up with the 68000
(defun tf2-sound-write (v)
  (declare (type u8 v))
  (z80-catch-up)
  (setq *sound-cmd* v)
  nil)

;; the tilemap registers and the inputs are words, their high byte at the even address
(defbusmap tf2 (:bits 24 :sizes (8) :open #xFF)
  (prom     #x000000 #x100000 :rom +prom+ :wraps *prom-size* :when (> *prom-size* 0))
  (no-prom  #x000000 #x100000 :read 0)
  (ram      #x100000 #x10000 :ram +ram+ :after-write (code-line-check a))
  (palram   #x200000 #x02000 :ram +palram+)
  (scnram   #x300000 #x10000 :ram +scnram+)
  (scn-hi   (:decode #xFFFFF1 #x320000) :value (ldb (byte 8 8) (aref *scn-ctrl* (ash off -1))))
  (scn-lo   (:decode #xFFFFF1 #x320001) :value (ldb (byte 8 0) (aref *scn-ctrl* (ash off -1))))
  (objram   #x400000 #x04000 :ram +objram+)
  (snd-cmd  #x500001 1 :value *sound-cmd* :write (tf2-sound-write v))
  (snd-stat #x500003 1 :value *sound-stat* :write (tf2-sound-write v))
  (p1-hi    #x600000 1 :value (ldb (byte 8 8) *jamma-p1*) :access :ro)
  (p1-lo    #x600001 1 :value (ldb (byte 8 0) *jamma-p1*) :access :ro)
  (p2-hi    #x600002 1 :value (ldb (byte 8 8) *jamma-p2*) :access :ro)
  (p2-lo    #x600003 1 :value (ldb (byte 8 0) *jamma-p2*) :access :ro)
  (sys-hi   #x600004 1 :value (ldb (byte 8 8) *jamma-sys*) :access :ro)
  (sys-lo   #x600005 1 :value (ldb (byte 8 0) *jamma-sys*) :access :ro)
  (dip-hi   (:decode #xFFFFF1 #x600000) :value (ldb (byte 8 8) *jamma-dip*) :access :ro)
  (dip-lo   (:decode #xFFFFF1 #x600001) :value (ldb (byte 8 0) *jamma-dip*) :access :ro))

;;; BY HAND (#1259): a word drops A0 and is its two bytes, the even one first. Wanted: a DEFBUSMAP word for a bus
;;; that drops the low address bits of a wide access.
(defun tf2-read16 (a)
  (declare (type u32 a))
  (let ((addr (logand a #xFFFFFE)))
    (declare (type u32 addr))
    (logior (ash (tf2-read8 addr) 8) (tf2-read8 (+ addr 1)))))

(defun tf2-write16 (a v)
  (declare (type u32 a) (type u16 v))
  (let ((addr (logand a #xFFFFFE)))
    (declare (type u32 addr))
    (tf2-write8 addr (ash v -8))
    (tf2-write8 (+ addr 1) (logand v #xFF)))
  nil)

(defun tf2-peek16 (a)
  (declare (type u32 a))
  (tf2-read16 a))

;;; ---- 68000 Bus Callbacks (redefining src/isa/m68k/bus.lisp) ------------------------------------

(defun isa.m68k::m68k-bus-read8 (a)
  (declare (type u32 a))
  (let ((v (tf2-read8 a))) (tf2-cycles +bus-clocks+) v))

(defun isa.m68k::m68k-bus-read16 (a)
  (declare (type u32 a))
  (let ((v (tf2-read16 a))) (tf2-cycles +bus-clocks+) v))

(defun isa.m68k::m68k-bus-read32 (a)
  (declare (type u32 a))
  (let ((hi (isa.m68k::m68k-bus-read16 a))
        (lo (isa.m68k::m68k-bus-read16 (wrap 32 (+ a 2)))))
    (declare (type u16 hi lo))
    (logior (ash hi 16) lo)))

(defun isa.m68k::m68k-bus-write8 (a v)
  (declare (type u32 a) (type u8 v))
  (tf2-write8 a v) (tf2-cycles +bus-clocks+) nil)

(defun isa.m68k::m68k-bus-write16 (a v)
  (declare (type u32 a) (type u16 v))
  (tf2-write16 a v) (tf2-cycles +bus-clocks+) nil)

(defun isa.m68k::m68k-bus-write32 (a v)
  (declare (type u32 a v))
  (isa.m68k::m68k-bus-write16 a (ash v -16))
  (isa.m68k::m68k-bus-write16 (wrap 32 (+ a 2)) (logand v #xFFFF))
  nil)

(defun isa.m68k::m68k-bus-peek16 (a)
  (declare (type u32 a))
  (tf2-peek16 a))

(defun isa.m68k::m68k-bus-iack (level ivec)
  (declare (type u8 level) (type u16 ivec) (ignore ivec))
  (when (= level 4)
    (setf (m68k-irq *cpu*) 0))
  +ivec-autovector+)
